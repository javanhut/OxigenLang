//! Execution tracing (`VM::set_trace`): one step before each statement of the
//! entry script, with the active frame's id, depth and a frozen copy of its
//! visible variables.

use std::cell::RefCell;
use std::rc::Rc;

use oxigen_core::compiler::Compiler;
use oxigen_core::lexer::Lexer;
use oxigen_core::output;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;
use oxigen_core::vm::trace::{TraceEvent, TraceOptions, TraceStep, TraceValue};

const LINKED_LIST: &str = "\
struct Node {
    val <int>
    next <Node> || <None>
}

fun relink(a, b) {
    a.next = b
    b.val = b.val * 10
    a
}

x := Node(val=1, next=None)
y := Node(val=2, next=None)
head := relink(x, y)
y.next = head
println(head.val)
";

const TREE: &str = "\
struct Tree {
    val <int>
    left <Tree> || <None>
    right <Tree> || <None>
}

fun total(t) {
    option {
        t == None -> {
            0
        }
        {
            left := total(t.left)
            right := total(t.right)
            t.val + left + right
        }
    }
}

root := Tree(val=1, left=Tree(val=2, left=None, right=None), right=Tree(val=3, left=None, right=None))
println(total(root))
";

struct Run {
    result: Result<String, String>,
    stdout: String,
    events: Vec<TraceEvent>,
}

fn run(vm: &mut VM, source: &str, trace: Option<TraceOptions>) -> Run {
    let mut parser = Parser::new(Lexer::new(source), source);
    let program = parser.parse_program();
    assert!(parser.errors().is_empty(), "{}", parser.format_errors());
    let function = Compiler::new().compile(&program).expect("compiles");

    let events = Rc::new(RefCell::new(Vec::new()));
    if let Some(options) = trace {
        let into = Rc::clone(&events);
        vm.set_trace(options, move |e| into.borrow_mut().push(e));
    }
    let stdout = Rc::new(RefCell::new(String::new()));
    let into = Rc::clone(&stdout);
    output::set_sink(Some(Box::new(move |text| into.borrow_mut().push_str(text))));
    let result = vm
        .run(function)
        .map(|v| v.to_string())
        .map_err(|e| e.message);
    output::set_sink(None);
    Run {
        result,
        stdout: stdout.take(),
        events: events.take(),
    }
}

fn traced(source: &str) -> Run {
    run(
        &mut VM::new_interpreter(),
        source,
        Some(TraceOptions::default()),
    )
}

fn steps(events: &[TraceEvent]) -> Vec<&TraceStep> {
    events
        .iter()
        .map(|e| match e {
            TraceEvent::Step(s) => s,
            other => panic!("unexpected {other:?}"),
        })
        .collect()
}

fn local<'a>(step: &'a TraceStep, name: &str) -> &'a TraceValue {
    &step
        .locals
        .iter()
        .find(|(n, _)| n == name)
        .unwrap_or_else(|| panic!("no `{name}` in {step:?}"))
        .1
}

/// `field` of a struct value.
fn field<'a>(value: &'a TraceValue, name: &str) -> &'a TraceValue {
    match value {
        TraceValue::Struct { fields, .. } => &fields.iter().find(|(n, _)| n == name).unwrap().1,
        other => panic!("not a struct: {other:?}"),
    }
}

fn id(value: &TraceValue) -> usize {
    match value {
        TraceValue::Struct { id, .. } => *id,
        other => panic!("not a struct: {other:?}"),
    }
}

#[test]
fn steps_come_in_execution_order_with_source_locations() {
    let run = traced(LINKED_LIST);
    let got: Vec<_> = steps(&run.events)
        .iter()
        .map(|s| (s.line, s.column, s.function.as_deref(), s.depth))
        .collect();
    assert_eq!(
        got,
        [
            (1, 1, None, 0),           // struct Node
            (6, 5, None, 0),           // fun relink
            (12, 1, None, 0),          // x := ...
            (13, 1, None, 0),          // y := ...
            (14, 1, None, 0),          // head := relink(x, y)
            (7, 5, Some("relink"), 1), // a.next = b
            (8, 5, Some("relink"), 1), // b.val = b.val * 10
            (9, 5, Some("relink"), 1), // a
            (15, 1, None, 0),          // y.next = head
            (16, 1, None, 0),          // println(head.val)
        ]
    );
    // Before `x := ...` runs, `x` does not exist yet.
    assert!(steps(&run.events)[2].locals.is_empty());
}

#[test]
fn locals_show_the_state_before_each_statement_and_stay_frozen() {
    let run = traced(LINKED_LIST);
    let s = steps(&run.events);
    let (before, after) = (s[6], s[7]); // line 8, line 9 in relink

    // Before line 8: `a.next = b` has run, `b.val *= 10` has not.
    assert_eq!(before.line, 8);
    assert_eq!(field(local(before, "b"), "val"), &TraceValue::Int(2));
    assert_eq!(
        id(field(local(before, "a"), "next")),
        id(local(before, "b"))
    );
    // Before line 9: the mutation is visible, through both names.
    assert_eq!(after.line, 9);
    assert_eq!(field(local(after, "b"), "val"), &TraceValue::Int(20));
    assert_eq!(
        field(field(local(after, "a"), "next"), "val"),
        &TraceValue::Int(20)
    );

    // Line 15 later makes y.next point back at x: a cycle, captured as a Ref.
    let last = s[9];
    assert_eq!(last.line, 16);
    let x = local(last, "x");
    assert_eq!(field(field(x, "next"), "next"), &TraceValue::Ref(id(x)));
    // ...while earlier snapshots still show y.next as None.
    assert_eq!(field(local(after, "b"), "next"), &TraceValue::None);
    assert_eq!(field(local(s[8], "y"), "next"), &TraceValue::None);
}

#[test]
fn each_recursive_call_gets_its_own_frame() {
    let run = traced(TREE);
    assert_eq!(run.stdout, "6\n");
    let got: Vec<_> = steps(&run.events)
        .iter()
        .filter(|s| s.function.as_deref() == Some("total"))
        .map(|s| {
            let t = match local(s, "t") {
                TraceValue::None => 0,
                t => match field(t, "val") {
                    TraceValue::Int(n) => *n,
                    other => panic!("{other:?}"),
                },
            };
            (s.line, s.frame_id, s.depth, t)
        })
        .collect();
    // (line, frame id, depth, t.val or 0 for None)
    assert_eq!(
        got,
        [
            (8, 2, 1, 1),
            (13, 2, 1, 1),
            (8, 3, 2, 2),
            (13, 3, 2, 2),
            (8, 4, 3, 0),
            (10, 4, 3, 0),
            (14, 3, 2, 2), // back in frame 3 after its left call returned
            (8, 5, 3, 0),
            (10, 5, 3, 0),
            (15, 3, 2, 2),
            (14, 2, 1, 1),
            (8, 6, 2, 3), // a sibling at depth 2: a new frame, not frame 3 again
            (13, 6, 2, 3),
            (8, 7, 3, 0),
            (10, 7, 3, 0),
            (14, 6, 2, 3),
            (8, 8, 3, 0),
            (10, 8, 3, 0),
            (15, 6, 2, 3),
            (15, 2, 1, 1),
        ]
    );
    // The root frame's own locals, after both subtrees returned.
    let last = *steps(&run.events).last().unwrap();
    assert_eq!(local(last, "left"), &TraceValue::Int(2));
    assert_eq!(local(last, "right"), &TraceValue::Int(3));
}

#[test]
fn the_event_limit_truncates_once_and_the_program_finishes() {
    let options = TraceOptions {
        max_events: 3,
        ..TraceOptions::default()
    };
    let run = run(&mut VM::new_interpreter(), TREE, Some(options));
    assert_eq!(run.events.len(), 4);
    assert!(
        run.events[..3]
            .iter()
            .all(|e| matches!(e, TraceEvent::Step(_)))
    );
    assert_eq!(run.events[3], TraceEvent::Truncated { max_events: 3 });
    assert_eq!(run.stdout, "6\n");
    assert_eq!(run.result, Ok("None".to_string()));
}

#[test]
fn compound_values_are_bounded() {
    let source = "\
struct Node {
    val <int>
    next <Node> || <None>
}

head := None
each i in range(10) {
    head = Node(val=i, next=head)
}
nums := []
each i in range(100) {
    push(nums, i)
}
println(len(nums))
";
    let options = TraceOptions {
        max_depth: 3,
        max_values: 50,
        ..TraceOptions::default()
    };
    let run = run(&mut VM::new_interpreter(), source, Some(options));
    let last = *steps(&run.events).last().unwrap();
    // Three nodes deep, then elided.
    let third = field(field(local(last, "head"), "next"), "next");
    assert!(
        matches!(field(third, "next"), TraceValue::Elided { .. }),
        "{third:?}"
    );
    // The array reports its real length but only what the budget allowed.
    match local(last, "nums") {
        TraceValue::List { items, len, .. } => {
            assert_eq!(*len, 100);
            assert!(items.len() < 50, "{}", items.len());
        }
        other => panic!("{other:?}"),
    }
}

#[test]
fn tracing_leaves_results_output_and_errors_unchanged() {
    let failing = "x := [1, 2]\nprintln(\"before\")\nprintln(x[5])\n";
    for source in [LINKED_LIST, TREE, failing] {
        let plain = run(&mut VM::new_interpreter(), source, None);
        let jit = run(&mut VM::new_eager_jit(), source, None);
        let traced = traced(source);
        assert!(plain.events.is_empty());
        assert!(!traced.events.is_empty());
        for other in [&jit, &traced] {
            assert_eq!(other.result, plain.result);
            assert_eq!(other.stdout, plain.stdout);
        }
    }
}

#[test]
fn calls_from_the_host_at_the_same_depth_get_new_frames() {
    let source = "fun step(n) {\n    m := n + 1\n    m\n}\n";
    let mut vm = VM::new_interpreter();
    let defined = run(&mut vm, source, Some(TraceOptions::default()));
    let events = Rc::new(RefCell::new(defined.events));
    let into = Rc::clone(&events);
    vm.set_trace(TraceOptions::default(), move |e| into.borrow_mut().push(e));
    let step = vm.get_global("step").unwrap();
    for n in [1, 2] {
        vm.call_with_args(
            step.clone(),
            vec![oxigen_core::vm::value::Value::Integer(n)],
        )
        .unwrap();
    }
    let events = events.borrow();
    let got: Vec<_> = steps(&events)
        .iter()
        .filter(|s| s.function.is_some())
        .map(|s| (s.line, s.frame_id, s.depth))
        .collect();
    assert_eq!(got, [(2, 1, 0), (3, 1, 0), (2, 2, 0), (3, 2, 0)]);
}

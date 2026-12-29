# Oxigen in one page

Oxigen looks like Python or Rust in places but is neither. Write the left column.

| Write | Not |
|---|---|
| `x := 1`, then `x = 2` | `let x = 1`, `var x = 1` |
| `x <int> := 1` (typed), `lock x = 1` (constant) | `x: int = 1`, `const x = 1` |
| `fun add(a <int>, b <int>) <int> { a + b }` | `def add(a: int) -> int`, `return a + b` |
| `give x when x > 0` (early return only) | `return x` |
| `option { a > b -> x, y }` | `if a > b { x } else { y }` |
| `each x in xs { }`, `each k, v in m { }` | `for x in xs { }` |
| `repeat when n > 0 { }` | `while n > 0 { }` |
| `stop`, `skip` | `break`, `continue` |
| `True`, `False`, `None` | `true`, `false`, `null` |
| `and`, `or`, `not` | `&&`, `\|\|` |
| `"{name} is {age + 1}"` | `f"{name}"`, `"${name}"` |
| `introduce strings`, `introduce {split} from strings` | `import strings` |
| `introduce .helpers` (a file beside this one) | `import "./helpers"` |
| `` `a` `` (a char), `"a"` (a string) | `'a'` for a char |
| `<fail>("message")` | `throw`, `raise` |
| `risky() guard err -> fallback` | `try { } catch { }` |

## A whole program

```oxi
introduce strings

struct Task {
    title <str>
    done <bool>
}

Task includes {
    fun label() <str> {
        mark := option { done -> "x", " " }
        "[{mark}] {title}"
    }
}

enum Level { Low High }

pattern is_long(s) when len(s) > 8

fun level_of(title <str>) <Level> {
    option {
        strings.contains(title, "!") -> Level.High,
        Level.Low
    }
}

fun parse_age(text <str>) <int> {
    age <int> := text
    <fail>("age cannot be negative") when age < 0
    age
}

main {
    tasks := [Task("write docs", False), Task("ship!", True)]
    each i, task in tasks {
        println(i, task.label(), level_of(task.title).name)
    }

    choose tasks[0].title {
        is_long -> println("long"),
        else -> println("short")
    }

    counts := {"a": 1}
    counts["b"] = 2
    each key, value in counts { println("{key}={value}") }

    n := 3
    repeat when n > 0 { n -= 1 }

    println(parse_age("41") + 1)
    println(parse_age("-5") guard err -> 0)
}
```

## Contracts

`requires` states what a function needs, `ensures` what its `result` promises.
Both are checked on every call. In an `ensures`, `old(x)` is what `x` was when
the function was called.

```oxi
fun withdraw(balance <int>, amount <int>) <int>
    requires amount <= balance
    ensures result >= 0
{
    balance - amount
}

println(withdraw(10, 3))
```

## Tests

In a file named `*_test.oxi`; run them with `oxigen test`.

```oxi
fun double(n) { n * 2 }

<test>("doubles") {
    expect(double(4)).eq(8)
}
```

## Good to know

- The last expression of a function is its value. There is no `return`.
- A typed variable, parameter or field keeps its type. Arguments and return
  values are never converted: pass `2.0`, not `2`, to a `<float>` parameter.
- Arms of `option` and `choose` are separated by commas; the last `option` arm
  without `->` is the default.
- `x := value` inside a function makes a local unless `x` already exists.
- `m["key"]` is `None` when the key is missing; `m.key` is an error.

## Checking your work

| Command | What it does |
|---|---|
| `oxigen check file.oxi` | names, types, calls and members, without running |
| `oxigen check --fix file.oxi` | apply the fixes that are certain |
| `oxigen test [-k text] [--json]` | run the tests, or those whose name has `text` |
| `oxigen fmt file.oxi` | format in place |
| `oxigen explain E0040` | what an error code means |
| `oxigen doc strings.split` | one function; `oxigen doc strings` for the module |
| `oxigen guide <topic>` | more on one topic |

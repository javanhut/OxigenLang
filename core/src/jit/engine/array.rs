use super::{
    Block, FunctionBuilder, emit_early_exit_on_err, emit_inline_push_integer, emit_load_stack_len,
    emit_load_stack_ptr, vm_stack_view_len_offset,
};
use crate::vm::value::{
    ArrayStore, RC_VALUE_OFFSET, REF_CELL_VALUE_OFFSET, VALUE_INT_PAYLOAD_OFFSET, VALUE_SIZE,
    VALUE_TAG_ARRAY, VALUE_TAG_INTEGER,
};
use cranelift_codegen::ir::{FuncRef, InstBuilder, MemFlagsData, Value, condcodes::IntCC, types};

fn guard(builder: &mut FunctionBuilder<'_>, condition: Value, slow: Block) {
    let next = builder.create_block();
    builder.ins().brif(condition, next, &[], slow, &[]);
    builder.switch_to_block(next);
}

fn guard_tag(builder: &mut FunctionBuilder<'_>, slot: Value, tag: u8, slow: Block) {
    let found = builder
        .ins()
        .load(types::I8, MemFlagsData::trusted(), slot, 0);
    let matches = builder
        .ins()
        .icmp_imm_u(IntCC::Equal, found, u64::from(tag) as i64);
    guard(builder, matches, slow);
}

/// Returns the header of a compact array. The RefCell borrow and Rc
/// layouts are pinned by the runtime layout tests. The returned pointer
/// is valid only until the next call or operation that can mutate the array.
fn compact_array(
    builder: &mut FunctionBuilder<'_>,
    slot: Value,
    slow: Block,
    write: bool,
    discard_reference: bool,
) -> (Value, Value) {
    let flags = MemFlagsData::trusted();
    guard_tag(builder, slot, VALUE_TAG_ARRAY, slow);
    let rc = builder
        .ins()
        .load(types::I64, flags, slot, VALUE_INT_PAYLOAD_OFFSET as i32);
    let borrowed = builder
        .ins()
        .load(types::I64, flags, rc, RC_VALUE_OFFSET as i32);
    let available = builder.ins().icmp_imm_s(IntCC::Equal, borrowed, 0);
    guard(builder, available, slow);

    let header = builder
        .ins()
        .iadd_imm_s(rc, (RC_VALUE_OFFSET + REF_CELL_VALUE_OFFSET) as i64);
    let kind = builder
        .ins()
        .load(types::I8, flags, header, ArrayStore::TAG_OFFSET);
    let mut ready = builder
        .ins()
        .icmp_imm_u(IntCC::Equal, kind, ArrayStore::INT_TAG);
    if write {
        let lock = builder
            .ins()
            .load(types::I8, flags, header, ArrayStore::LOCK_OFFSET);
        let unlocked = builder.ins().icmp_imm_u(IntCC::Equal, lock, 0);
        ready = builder.ins().band(ready, unlocked);
    }
    if discard_reference {
        let strong = builder.ins().load(types::I64, flags, rc, 0);
        let shared = builder
            .ins()
            .icmp_imm_u(IntCC::UnsignedGreaterThan, strong, 1);
        ready = builder.ins().band(ready, shared);
    }
    guard(builder, ready, slow);
    (header, rc)
}

fn element_ptr(builder: &mut FunctionBuilder<'_>, header: Value, index: Value) -> Value {
    let data = builder.ins().load(
        types::I64,
        MemFlagsData::trusted(),
        header,
        ArrayStore::INT_PTR_OFFSET,
    );
    let offset = builder.ins().ishl_imm_s(index, 3);
    builder.ins().iadd(data, offset)
}

fn stack_slot(builder: &mut FunctionBuilder<'_>, vm: Value, index: Value) -> Value {
    let base = emit_load_stack_ptr(builder, vm);
    let offset = builder.ins().imul_imm_s(index, VALUE_SIZE as i64);
    builder.ins().iadd(base, offset)
}

/// Index and assignment consume their array reference. Arrays with only one
/// owner go to the runtime so their storage is released through normal Drop.
pub(super) fn emit_index(
    builder: &mut FunctionBuilder<'_>,
    vm: Value,
    helper: FuncRef,
    exit: Block,
    write: bool,
) {
    let flags = MemFlagsData::trusted();
    let slow = builder.create_block();
    builder.set_cold_block(slow);
    let done = builder.create_block();
    let top = emit_load_stack_len(builder, vm);
    let base = builder.ins().iadd_imm_s(top, if write { -3 } else { -2 });
    let collection = stack_slot(builder, vm, base);
    let index_slot = builder.ins().iadd_imm_s(collection, VALUE_SIZE as i64);
    guard_tag(builder, index_slot, VALUE_TAG_INTEGER, slow);
    let (header, rc) = compact_array(builder, collection, slow, write, true);
    let index = builder.ins().load(
        types::I64,
        flags,
        index_slot,
        VALUE_INT_PAYLOAD_OFFSET as i32,
    );
    let len = builder
        .ins()
        .load(types::I64, flags, header, ArrayStore::INT_LEN_OFFSET);
    let negative = builder.ins().icmp_imm_s(IntCC::SignedLessThan, index, 0);
    let wrapped = builder.ins().iadd(index, len);
    let index = builder.ins().select(negative, wrapped, index);
    let in_bounds = builder.ins().icmp(IntCC::UnsignedLessThan, index, len);
    guard(builder, in_bounds, slow);

    let ptr = element_ptr(builder, header, index);
    let new_top = if write {
        let value_slot = builder.ins().iadd_imm_s(index_slot, VALUE_SIZE as i64);
        guard_tag(builder, value_slot, VALUE_TAG_INTEGER, slow);
        let value = builder.ins().load(
            types::I64,
            flags,
            value_slot,
            VALUE_INT_PAYLOAD_OFFSET as i32,
        );
        builder.ins().store(flags, value, ptr, 0);
        base
    } else {
        let value = builder.ins().load(types::I64, flags, ptr, 0);
        let int_tag = builder
            .ins()
            .iconst(types::I8, i64::from(VALUE_TAG_INTEGER));
        builder.ins().store(flags, int_tag, collection, 0);
        builder
            .ins()
            .store(flags, value, collection, VALUE_INT_PAYLOAD_OFFSET as i32);
        builder.ins().iadd_imm_s(base, 1)
    };
    let strong = builder.ins().load(types::I64, flags, rc, 0);
    let remaining = builder.ins().iadd_imm_s(strong, -1);
    builder.ins().store(flags, remaining, rc, 0);
    builder
        .ins()
        .store(flags, new_top, vm, vm_stack_view_len_offset());
    builder.ins().jump(done, &[]);

    builder.switch_to_block(slow);
    let call = builder.ins().call(helper, &[vm]);
    let status = builder.inst_results(call)[0];
    emit_early_exit_on_err(builder, exit, status);
    builder.ins().jump(done, &[]);
    builder.switch_to_block(done);
}

#[allow(clippy::too_many_arguments)]
pub(super) fn emit_each(
    builder: &mut FunctionBuilder<'_>,
    vm: Value,
    frame_base: Value,
    iter_slot: u16,
    index_slot: u16,
    index: Option<Value>,
    entry: bool,
    slow: Block,
    body: Block,
    exit: Block,
) {
    let flags = MemFlagsData::trusted();
    let iter = builder.ins().iadd_imm_s(frame_base, i64::from(iter_slot));
    let iterable = stack_slot(builder, vm, iter);
    let (header, _) = compact_array(builder, iterable, slow, false, false);
    let index = index.unwrap_or_else(|| {
        let slot = builder.ins().iadd_imm_s(frame_base, i64::from(index_slot));
        let ptr = stack_slot(builder, vm, slot);
        guard_tag(builder, ptr, VALUE_TAG_INTEGER, slow);
        builder
            .ins()
            .load(types::I64, flags, ptr, VALUE_INT_PAYLOAD_OFFSET as i32)
    });
    let nonnegative = builder
        .ins()
        .icmp_imm_s(IntCC::SignedGreaterThanOrEqual, index, 0);
    guard(builder, nonnegative, slow);
    let len = builder
        .ins()
        .load(types::I64, flags, header, ArrayStore::INT_LEN_OFFSET);
    let in_bounds = builder.ins().icmp(IntCC::UnsignedLessThan, index, len);
    let load = builder.create_block();
    let exhausted = builder.create_block();
    builder.ins().brif(in_bounds, load, &[], exhausted, &[]);

    builder.switch_to_block(exhausted);
    // The existing exit block expects the false condition on the stack.
    let top = emit_load_stack_len(builder, vm);
    let slot = stack_slot(builder, vm, top);
    let bool_tag = builder.ins().iconst(types::I8, 3);
    let false_value = builder.ins().iconst(types::I8, 0);
    builder.ins().store(flags, bool_tag, slot, 0);
    builder.ins().store(flags, false_value, slot, 1);
    let top = builder.ins().iadd_imm_s(top, 1);
    builder
        .ins()
        .store(flags, top, vm, vm_stack_view_len_offset());
    builder.ins().jump(exit, &[]);

    builder.switch_to_block(load);
    let ptr = element_ptr(builder, header, index);
    let value = builder.ins().load(types::I64, flags, ptr, 0);
    if entry {
        emit_inline_push_integer(builder, vm, index);
    }
    emit_inline_push_integer(builder, vm, value);
    builder.ins().jump(body, &[]);
}

/// Appends an integer when there is already space, moving the array argument
/// into the result slot. Growth, promotion and errors use the normal builtin.
pub(super) fn emit_push(
    builder: &mut FunctionBuilder<'_>,
    vm: Value,
    callee: Value,
    callee_slot: Value,
    slow: Block,
    done: Block,
) {
    use crate::vm::value::{BuiltinFn, VALUE_TAG_BUILTIN};
    let flags = MemFlagsData::trusted();
    guard_tag(builder, callee, VALUE_TAG_BUILTIN, slow);
    let func = builder
        .ins()
        .load(types::I64, flags, callee, VALUE_INT_PAYLOAD_OFFSET as i32);
    let expected = crate::vm::builtins::builtin_push as BuiltinFn as usize as i64;
    let push = builder.ins().icmp_imm_s(IntCC::Equal, func, expected);
    guard(builder, push, slow);
    let array_slot = builder.ins().iadd_imm_s(callee, VALUE_SIZE as i64);
    let value_slot = builder.ins().iadd_imm_s(array_slot, VALUE_SIZE as i64);
    guard_tag(builder, value_slot, VALUE_TAG_INTEGER, slow);
    let (header, rc) = compact_array(builder, array_slot, slow, true, false);
    let len = builder
        .ins()
        .load(types::I64, flags, header, ArrayStore::INT_LEN_OFFSET);
    let cap = builder
        .ins()
        .load(types::I64, flags, header, ArrayStore::INT_CAP_OFFSET);
    let has_space = builder.ins().icmp(IntCC::UnsignedLessThan, len, cap);
    guard(builder, has_space, slow);

    let value = builder.ins().load(
        types::I64,
        flags,
        value_slot,
        VALUE_INT_PAYLOAD_OFFSET as i32,
    );
    let dst = element_ptr(builder, header, len);
    builder.ins().store(flags, value, dst, 0);
    let len = builder.ins().iadd_imm_s(len, 1);
    builder
        .ins()
        .store(flags, len, header, ArrayStore::INT_LEN_OFFSET);
    let tag = builder.ins().iconst(types::I8, i64::from(VALUE_TAG_ARRAY));
    builder.ins().store(flags, tag, callee, 0);
    builder
        .ins()
        .store(flags, rc, callee, VALUE_INT_PAYLOAD_OFFSET as i32);
    let top = builder.ins().iadd_imm_s(callee_slot, 1);
    builder
        .ins()
        .store(flags, top, vm, vm_stack_view_len_offset());
    builder.ins().jump(done, &[]);
}

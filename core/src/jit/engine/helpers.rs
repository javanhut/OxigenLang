//! Cranelift helper-function tables: `HelperIds` (per-module FuncIds),
//! `HelperRefs` (per-function FuncRefs), and the bootstrap routines
//! that register and declare them.

#![cfg(feature = "jit")]

use cranelift_codegen::ir::{AbiParam, FuncRef, Signature, types};
use cranelift_frontend::FunctionBuilder;
use cranelift_jit::{JITBuilder, JITModule};
use cranelift_module::{FuncId, Linkage, Module};

use super::super::runtime;

/// Per-`JITModule` table of FuncIds for every runtime helper the
/// translator might call. Created once at engine init via
/// `declare_helpers`; converted to a per-function `HelperRefs` table
/// inside each `compile_function` invocation via `declare_helper_refs`.
pub(super) struct HelperIds {
    pub push_constant: FuncId,
    pub push_integer_inline: FuncId,
    pub push_float_inline: FuncId,
    pub pop: FuncId,
    pub dup: FuncId,

    pub build_array: FuncId,
    pub index_fast_array_int: FuncId,
    pub iter_len: FuncId,
    pub iter_prep: FuncId,
    pub iter_get: FuncId,
    pub iter_entry: FuncId,
    pub index_assign: FuncId,
    pub index_existing: FuncId,
    pub lock: FuncId,
    pub type_wrap: FuncId,
    pub range_limit: FuncId,
    pub check_return: FuncId,
    pub check_contract: FuncId,
    pub local_add_array_mod_index: FuncId,
    pub iter_next: FuncId,
    pub struct_field_add_const: FuncId,
    pub struct_field_add_local: FuncId,

    pub get_local: FuncId,
    pub set_local: FuncId,
    pub set_local_checked: FuncId,
    pub check_recursion_depth: FuncId,
    pub check_param_types: FuncId,
    pub loop_stop: FuncId,

    pub str_int: FuncId,
    pub concat_strings: FuncId,
    pub add: FuncId,
    pub sub: FuncId,
    pub mul: FuncId,
    pub div: FuncId,
    pub modu: FuncId,

    pub eq: FuncId,
    pub ne: FuncId,
    pub lt: FuncId,
    pub le: FuncId,
    pub gt: FuncId,
    pub ge: FuncId,

    pub not: FuncId,
    pub negate: FuncId,

    pub op_band: FuncId,
    pub op_bor: FuncId,
    pub op_bxor: FuncId,
    pub op_bnot: FuncId,
    pub op_shl: FuncId,
    pub op_shr: FuncId,

    pub op_log: FuncId,

    pub dbg_check_spec_call: FuncId,

    pub peek_truthy: FuncId,
    pub pop_truthy: FuncId,

    pub op_return: FuncId,

    pub op_call: FuncId,
    pub op_call_hit: FuncId,
    pub op_call_miss: FuncId,

    pub get_global: FuncId,
    pub set_global: FuncId,
    pub define_global: FuncId,
    pub define_global_typed: FuncId,

    pub get_upvalue: FuncId,
    pub set_upvalue: FuncId,
    pub close_upvalue: FuncId,

    pub op_closure: FuncId,

    pub op_struct_def: FuncId,
    pub op_struct_literal: FuncId,
    pub op_get_field_ic_miss: FuncId,
    pub op_set_field_ic_miss: FuncId,
    pub op_define_method: FuncId,
    pub op_method_call: FuncId,
    pub op_method_call_ic: FuncId,

    pub stack_as_mut_ptr: FuncId,
    pub stack_len: FuncId,
    pub stack_pop_one: FuncId,
    pub stack_pop_n: FuncId,
    pub stack_commit_len: FuncId,
    pub stack_truncate: FuncId,
    pub replace_top2_with_bool: FuncId,
    pub current_slot_offset: FuncId,
}

/// FuncRefs for the current function's context — the in-function
/// "import table" of declared helpers.
pub(super) struct HelperRefs {
    pub push_constant: FuncRef,
    #[allow(dead_code)]
    pub push_integer_inline: FuncRef,
    #[allow(dead_code)]
    pub push_float_inline: FuncRef,
    pub pop: FuncRef,
    pub dup: FuncRef,
    pub build_array: FuncRef,
    pub index_fast_array_int: FuncRef,
    pub iter_len: FuncRef,
    pub iter_prep: FuncRef,
    pub iter_get: FuncRef,
    pub iter_entry: FuncRef,
    pub index_assign: FuncRef,
    pub index_existing: FuncRef,
    pub lock: FuncRef,
    pub type_wrap: FuncRef,
    pub range_limit: FuncRef,
    pub check_return: FuncRef,
    pub check_contract: FuncRef,
    pub local_add_array_mod_index: FuncRef,
    pub iter_next: FuncRef,
    pub struct_field_add_const: FuncRef,
    pub struct_field_add_local: FuncRef,
    pub get_local: FuncRef,
    pub set_local: FuncRef,
    pub set_local_checked: FuncRef,
    pub check_recursion_depth: FuncRef,
    pub check_param_types: FuncRef,
    pub loop_stop: FuncRef,
    pub str_int: FuncRef,
    pub concat_strings: FuncRef,
    pub add: FuncRef,
    pub sub: FuncRef,
    pub mul: FuncRef,
    pub div: FuncRef,
    pub modu: FuncRef,
    pub eq: FuncRef,
    pub ne: FuncRef,
    pub lt: FuncRef,
    pub le: FuncRef,
    pub gt: FuncRef,
    pub ge: FuncRef,
    pub not: FuncRef,
    pub negate: FuncRef,
    pub op_band: FuncRef,
    pub op_bor: FuncRef,
    pub op_bxor: FuncRef,
    pub op_bnot: FuncRef,
    pub op_shl: FuncRef,
    pub op_shr: FuncRef,
    pub op_log: FuncRef,
    #[allow(dead_code)]
    pub dbg_check_spec_call: FuncRef,
    pub peek_truthy: FuncRef,
    pub pop_truthy: FuncRef,
    pub op_return: FuncRef,
    #[allow(dead_code)]
    pub op_call: FuncRef,
    #[allow(dead_code)]
    pub op_call_hit: FuncRef,
    pub op_call_miss: FuncRef,
    #[allow(dead_code)]
    pub get_global: FuncRef,
    pub set_global: FuncRef,
    pub define_global: FuncRef,
    pub define_global_typed: FuncRef,
    pub get_upvalue: FuncRef,
    pub set_upvalue: FuncRef,
    pub close_upvalue: FuncRef,
    pub op_closure: FuncRef,
    pub op_struct_def: FuncRef,
    pub op_struct_literal: FuncRef,
    pub op_get_field_ic_miss: FuncRef,
    pub op_set_field_ic_miss: FuncRef,
    pub op_define_method: FuncRef,
    #[allow(dead_code)]
    pub op_method_call: FuncRef,
    pub op_method_call_ic: FuncRef,
    #[allow(dead_code)]
    pub stack_as_mut_ptr: FuncRef,
    #[allow(dead_code)]
    pub stack_len: FuncRef,
    #[allow(dead_code)]
    pub stack_pop_one: FuncRef,
    pub stack_pop_n: FuncRef,
    pub stack_commit_len: FuncRef,
    pub stack_truncate: FuncRef,
    #[allow(dead_code)]
    pub replace_top2_with_bool: FuncRef,
    #[allow(dead_code)]
    pub current_slot_offset: FuncRef,
}

pub(super) fn register_helpers(builder: &mut JITBuilder) {
    macro_rules! reg {
        ($name:literal, $fn:path) => {
            builder.symbol($name, $fn as *const u8);
        };
    }

    reg!(
        "oxigen_lean_overflow",
        crate::jit::runtime::jit_lean_overflow
    );

    reg!("jit_run_via_interpreter", runtime::jit_run_via_interpreter);
    reg!("jit_push_constant", runtime::jit_push_constant);
    reg!("jit_push_integer_inline", runtime::jit_push_integer_inline);
    reg!("jit_push_float_inline", runtime::jit_push_float_inline);
    reg!("jit_pop", runtime::jit_pop);
    reg!("jit_dup", runtime::jit_dup);
    reg!("jit_build_array", runtime::jit_build_array);
    reg!(
        "jit_op_index_fast_array_int",
        runtime::jit_op_index_fast_array_int
    );
    reg!("jit_op_iter_len", runtime::jit_op_iter_len);
    reg!("jit_op_iter_prep", runtime::jit_op_iter_prep);
    reg!("jit_op_iter_get", runtime::jit_op_iter_get);
    reg!("jit_op_iter_entry", runtime::jit_op_iter_entry);
    reg!("jit_op_index_assign", runtime::jit_op_index_assign);
    reg!("jit_op_index_existing", runtime::jit_op_index_existing);
    reg!("jit_op_lock", runtime::jit_op_lock);
    reg!("jit_type_wrap", runtime::jit_type_wrap);
    reg!("jit_range_limit", runtime::jit_range_limit);
    reg!("jit_check_return", runtime::jit_check_return);
    reg!("jit_check_contract", runtime::jit_check_contract);
    reg!(
        "jit_local_add_array_mod_index",
        runtime::jit_local_add_array_mod_index
    );
    reg!("jit_iter_next", runtime::jit_iter_next);
    reg!(
        "jit_struct_field_add_const",
        runtime::jit_struct_field_add_const
    );
    reg!(
        "jit_struct_field_add_local",
        runtime::jit_struct_field_add_local
    );
    reg!("jit_get_local", runtime::jit_get_local);
    reg!("jit_set_local", runtime::jit_set_local);
    reg!("jit_set_local_checked", runtime::jit_set_local_checked);
    reg!(
        "jit_check_recursion_depth",
        runtime::jit_check_recursion_depth
    );
    reg!("jit_check_param_types", runtime::jit_check_param_types);
    reg!("jit_loop_stop", runtime::jit_loop_stop);
    reg!("jit_str_int", runtime::jit_str_int);
    reg!("jit_concat_strings", runtime::jit_concat_strings);
    reg!("jit_op_add", runtime::jit_op_add);
    reg!("jit_op_sub", runtime::jit_op_sub);
    reg!("jit_op_mul", runtime::jit_op_mul);
    reg!("jit_op_div", runtime::jit_op_div);
    reg!("jit_op_mod", runtime::jit_op_mod);
    reg!("jit_op_eq", runtime::jit_op_eq);
    reg!("jit_op_ne", runtime::jit_op_ne);
    reg!("jit_op_lt", runtime::jit_op_lt);
    reg!("jit_op_le", runtime::jit_op_le);
    reg!("jit_op_gt", runtime::jit_op_gt);
    reg!("jit_op_ge", runtime::jit_op_ge);
    reg!("jit_op_not", runtime::jit_op_not);
    reg!("jit_op_negate", runtime::jit_op_negate);
    reg!("jit_op_band", runtime::jit_op_band);
    reg!("jit_op_bor", runtime::jit_op_bor);
    reg!("jit_op_bxor", runtime::jit_op_bxor);
    reg!("jit_op_bnot", runtime::jit_op_bnot);
    reg!("jit_op_shl", runtime::jit_op_shl);
    reg!("jit_op_shr", runtime::jit_op_shr);
    reg!("jit_op_log", runtime::jit_op_log);
    reg!("jit_dbg_check_spec_call", runtime::jit_dbg_check_spec_call);
    reg!("jit_peek_truthy", runtime::jit_peek_truthy);
    reg!("jit_pop_truthy", runtime::jit_pop_truthy);
    reg!("jit_op_return", runtime::jit_op_return);
    reg!("jit_op_call", runtime::jit_op_call);
    reg!("jit_op_call_hit", runtime::jit_op_call_hit);
    reg!("jit_op_call_miss", runtime::jit_op_call_miss);
    reg!("jit_get_global", runtime::jit_get_global);
    reg!("jit_set_global", runtime::jit_set_global);
    reg!("jit_define_global", runtime::jit_define_global);
    reg!("jit_define_global_typed", runtime::jit_define_global_typed);
    reg!("jit_get_upvalue", runtime::jit_get_upvalue);
    reg!("jit_set_upvalue", runtime::jit_set_upvalue);
    reg!("jit_close_upvalue", runtime::jit_close_upvalue);
    reg!("jit_op_closure", runtime::jit_op_closure);
    reg!("jit_op_struct_def", runtime::jit_op_struct_def);
    reg!("jit_op_struct_literal", runtime::jit_op_struct_literal);
    reg!("jit_op_get_field", runtime::jit_op_get_field);
    reg!("jit_op_set_field", runtime::jit_op_set_field);
    reg!(
        "jit_op_get_field_ic_miss",
        runtime::jit_op_get_field_ic_miss
    );
    reg!(
        "jit_op_set_field_ic_miss",
        runtime::jit_op_set_field_ic_miss
    );
    reg!("jit_op_define_method", runtime::jit_op_define_method);
    reg!("jit_op_method_call", runtime::jit_op_method_call);
    reg!("jit_op_method_call_ic", runtime::jit_op_method_call_ic);
    reg!("jit_stack_as_mut_ptr", runtime::jit_stack_as_mut_ptr);
    reg!("jit_stack_len", runtime::jit_stack_len);
    reg!("jit_stack_pop_one", runtime::jit_stack_pop_one);
    reg!("jit_stack_pop_n", runtime::jit_stack_pop_n);
    reg!("jit_stack_commit_len", runtime::jit_stack_commit_len);
    reg!("jit_stack_truncate", runtime::jit_stack_truncate);
    reg!(
        "jit_replace_top2_with_bool",
        runtime::jit_replace_top2_with_bool
    );
    reg!("jit_current_slot_offset", runtime::jit_current_slot_offset);
}

pub(super) fn declare_helpers(module: &mut JITModule) -> HelperIds {
    let ptr_ty = module.target_config().pointer_type();

    let mut sig_vm_only = module.make_signature();
    sig_vm_only.params.push(AbiParam::new(ptr_ty));

    let mut sig_vm_u32 = module.make_signature();
    sig_vm_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_u32.params.push(AbiParam::new(types::I32));

    let mut sig_slot_slot = module.make_signature();
    sig_slot_slot
        .params
        .extend([AbiParam::new(ptr_ty), AbiParam::new(ptr_ty)]);

    let mut sig_vm_i64 = module.make_signature();
    sig_vm_i64.params.push(AbiParam::new(ptr_ty));
    sig_vm_i64.params.push(AbiParam::new(types::I64));

    let mut sig_vm_to_u32 = module.make_signature();
    sig_vm_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_to_u32.returns.push(AbiParam::new(types::I32));

    let mut sig_vm_u32_to_u32 = module.make_signature();
    sig_vm_u32_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_u32_to_u32.params.push(AbiParam::new(types::I32));
    sig_vm_u32_to_u32.returns.push(AbiParam::new(types::I32));

    let mut sig_dbg_spec_call = module.make_signature();
    sig_dbg_spec_call.params.push(AbiParam::new(ptr_ty));
    sig_dbg_spec_call.params.push(AbiParam::new(ptr_ty));
    sig_dbg_spec_call.params.push(AbiParam::new(ptr_ty));
    sig_dbg_spec_call.params.push(AbiParam::new(types::I32));
    sig_dbg_spec_call.params.push(AbiParam::new(types::I64));
    sig_dbg_spec_call.params.push(AbiParam::new(types::I64));
    sig_dbg_spec_call.params.push(AbiParam::new(types::I32));
    sig_dbg_spec_call.returns.push(AbiParam::new(types::I32));

    let mut sig_vm_u32_u32_to_u32 = module.make_signature();
    sig_vm_u32_u32_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_u32_u32_to_u32.params.push(AbiParam::new(types::I32));
    sig_vm_u32_u32_to_u32.params.push(AbiParam::new(types::I32));
    sig_vm_u32_u32_to_u32
        .returns
        .push(AbiParam::new(types::I32));

    let mut sig_vm_3u32_to_u32 = module.make_signature();
    sig_vm_3u32_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_3u32_to_u32.params.push(AbiParam::new(types::I32));
    sig_vm_3u32_to_u32.params.push(AbiParam::new(types::I32));
    sig_vm_3u32_to_u32.params.push(AbiParam::new(types::I32));
    sig_vm_3u32_to_u32.returns.push(AbiParam::new(types::I32));

    let mut sig_vm_u32_u32_i64_ptr_to_u32 = module.make_signature();
    sig_vm_u32_u32_i64_ptr_to_u32
        .params
        .push(AbiParam::new(ptr_ty));
    sig_vm_u32_u32_i64_ptr_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_u32_u32_i64_ptr_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_u32_u32_i64_ptr_to_u32
        .params
        .push(AbiParam::new(types::I64));
    sig_vm_u32_u32_i64_ptr_to_u32
        .params
        .push(AbiParam::new(ptr_ty));
    sig_vm_u32_u32_i64_ptr_to_u32
        .returns
        .push(AbiParam::new(types::I32));

    let mut sig_vm_3u32_ptr_to_u32 = module.make_signature();
    sig_vm_3u32_ptr_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_3u32_ptr_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_3u32_ptr_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_3u32_ptr_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_3u32_ptr_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_3u32_ptr_to_u32
        .returns
        .push(AbiParam::new(types::I32));

    let mut sig_vm_u32_u32_ptr_to_u32 = module.make_signature();
    sig_vm_u32_u32_ptr_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_u32_u32_ptr_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_u32_u32_ptr_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_u32_u32_ptr_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_u32_u32_ptr_to_u32
        .returns
        .push(AbiParam::new(types::I32));

    let mut sig_vm_2u32_i64_u32_to_u32 = module.make_signature();
    sig_vm_2u32_i64_u32_to_u32.params.extend([
        AbiParam::new(ptr_ty),
        AbiParam::new(types::I32),
        AbiParam::new(types::I32),
        AbiParam::new(types::I64),
        AbiParam::new(types::I32),
    ]);
    sig_vm_2u32_i64_u32_to_u32
        .returns
        .push(AbiParam::new(types::I32));

    let mut sig_vm_3u32_i64_u32_to_u32 = module.make_signature();
    sig_vm_3u32_i64_u32_to_u32
        .params
        .push(AbiParam::new(ptr_ty));
    sig_vm_3u32_i64_u32_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_3u32_i64_u32_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_3u32_i64_u32_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_3u32_i64_u32_to_u32
        .params
        .push(AbiParam::new(types::I64));
    sig_vm_3u32_i64_u32_to_u32
        .params
        .push(AbiParam::new(types::I32));
    sig_vm_3u32_i64_u32_to_u32
        .returns
        .push(AbiParam::new(types::I32));

    let sig_vm_u32_fallible = &sig_vm_u32_to_u32;

    let mut sig_vm_to_ptr = module.make_signature();
    sig_vm_to_ptr.params.push(AbiParam::new(ptr_ty));
    sig_vm_to_ptr.returns.push(AbiParam::new(ptr_ty));

    let mut sig_vm_to_i64 = module.make_signature();
    sig_vm_to_i64.params.push(AbiParam::new(ptr_ty));
    sig_vm_to_i64.returns.push(AbiParam::new(types::I64));

    let mut sig_vm_ptr_to_u32 = module.make_signature();
    sig_vm_ptr_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_ptr_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_ptr_to_u32.returns.push(AbiParam::new(types::I32));

    let mut sig_vm_u32_ptr_to_u32 = module.make_signature();
    sig_vm_u32_ptr_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_u32_ptr_to_u32.params.push(AbiParam::new(types::I32));
    sig_vm_u32_ptr_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_u32_ptr_to_u32
        .returns
        .push(AbiParam::new(types::I32));

    let mut sig_vm_ptr_u32_to_u32 = module.make_signature();
    sig_vm_ptr_u32_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_ptr_u32_to_u32.params.push(AbiParam::new(ptr_ty));
    sig_vm_ptr_u32_to_u32.params.push(AbiParam::new(types::I32));
    sig_vm_ptr_u32_to_u32
        .returns
        .push(AbiParam::new(types::I32));

    fn decl(module: &mut JITModule, name: &str, sig: &Signature) -> FuncId {
        module
            .declare_function(name, Linkage::Import, sig)
            .expect("helper declaration should succeed")
    }

    HelperIds {
        push_constant: decl(module, "jit_push_constant", &sig_vm_u32),
        push_integer_inline: decl(module, "jit_push_integer_inline", &sig_vm_i64),
        push_float_inline: decl(module, "jit_push_float_inline", &sig_vm_i64),
        pop: decl(module, "jit_pop", &sig_vm_only),
        dup: decl(module, "jit_dup", &sig_vm_only),
        build_array: decl(module, "jit_build_array", &sig_vm_u32),
        index_fast_array_int: decl(module, "jit_op_index_fast_array_int", &sig_vm_to_u32),
        iter_len: decl(module, "jit_op_iter_len", &sig_vm_to_u32),
        iter_prep: decl(module, "jit_op_iter_prep", &sig_vm_to_u32),
        iter_get: decl(module, "jit_op_iter_get", &sig_vm_to_u32),
        iter_entry: decl(module, "jit_op_iter_entry", &sig_vm_to_u32),
        index_assign: decl(module, "jit_op_index_assign", &sig_vm_to_u32),
        index_existing: decl(module, "jit_op_index_existing", &sig_vm_to_u32),
        lock: decl(module, "jit_op_lock", &sig_vm_to_u32),
        type_wrap: decl(module, "jit_type_wrap", sig_vm_u32_fallible),
        range_limit: decl(module, "jit_range_limit", sig_vm_u32_fallible),
        check_return: decl(module, "jit_check_return", sig_vm_u32_fallible),
        check_contract: decl(module, "jit_check_contract", sig_vm_u32_fallible),
        local_add_array_mod_index: decl(
            module,
            "jit_local_add_array_mod_index",
            &sig_vm_3u32_i64_u32_to_u32,
        ),
        iter_next: decl(module, "jit_iter_next", &sig_vm_2u32_i64_u32_to_u32),
        struct_field_add_const: decl(
            module,
            "jit_struct_field_add_const",
            &sig_vm_u32_u32_i64_ptr_to_u32,
        ),
        struct_field_add_local: decl(
            module,
            "jit_struct_field_add_local",
            &sig_vm_3u32_ptr_to_u32,
        ),
        get_local: decl(module, "jit_get_local", &sig_vm_u32),
        set_local: decl(module, "jit_set_local", &sig_vm_u32),
        set_local_checked: decl(module, "jit_set_local_checked", &sig_vm_u32_to_u32),
        check_recursion_depth: decl(module, "jit_check_recursion_depth", &sig_vm_to_u32),
        check_param_types: decl(module, "jit_check_param_types", &sig_vm_to_u32),
        loop_stop: decl(module, "jit_loop_stop", &sig_vm_to_u32),
        str_int: decl(module, "jit_str_int", &sig_vm_i64),
        concat_strings: decl(module, "jit_concat_strings", &sig_slot_slot),
        add: decl(module, "jit_op_add", &sig_vm_to_u32),
        sub: decl(module, "jit_op_sub", &sig_vm_to_u32),
        mul: decl(module, "jit_op_mul", &sig_vm_to_u32),
        div: decl(module, "jit_op_div", &sig_vm_to_u32),
        modu: decl(module, "jit_op_mod", &sig_vm_to_u32),
        eq: decl(module, "jit_op_eq", &sig_vm_only),
        ne: decl(module, "jit_op_ne", &sig_vm_only),
        lt: decl(module, "jit_op_lt", &sig_vm_to_u32),
        le: decl(module, "jit_op_le", &sig_vm_to_u32),
        gt: decl(module, "jit_op_gt", &sig_vm_to_u32),
        ge: decl(module, "jit_op_ge", &sig_vm_to_u32),
        not: decl(module, "jit_op_not", &sig_vm_only),
        negate: decl(module, "jit_op_negate", &sig_vm_to_u32),
        op_band: decl(module, "jit_op_band", &sig_vm_to_u32),
        op_bor: decl(module, "jit_op_bor", &sig_vm_to_u32),
        op_bxor: decl(module, "jit_op_bxor", &sig_vm_to_u32),
        op_bnot: decl(module, "jit_op_bnot", &sig_vm_to_u32),
        op_shl: decl(module, "jit_op_shl", &sig_vm_to_u32),
        op_shr: decl(module, "jit_op_shr", &sig_vm_to_u32),
        op_log: decl(module, "jit_op_log", &sig_vm_u32_to_u32),
        dbg_check_spec_call: decl(module, "jit_dbg_check_spec_call", &sig_dbg_spec_call),
        peek_truthy: decl(module, "jit_peek_truthy", &sig_vm_to_u32),
        pop_truthy: decl(module, "jit_pop_truthy", &sig_vm_to_u32),
        op_return: decl(module, "jit_op_return", &sig_vm_only),
        op_call: decl(module, "jit_op_call", &sig_vm_u32_to_u32),
        op_call_hit: decl(module, "jit_op_call_hit", &sig_vm_ptr_to_u32),
        op_call_miss: decl(module, "jit_op_call_miss", &sig_vm_u32_ptr_to_u32),
        get_global: decl(module, "jit_get_global", sig_vm_u32_fallible),
        set_global: decl(module, "jit_set_global", sig_vm_u32_fallible),
        define_global: decl(module, "jit_define_global", sig_vm_u32_fallible),
        define_global_typed: decl(module, "jit_define_global_typed", &sig_vm_3u32_to_u32),
        get_upvalue: decl(module, "jit_get_upvalue", &sig_vm_u32),
        set_upvalue: decl(module, "jit_set_upvalue", &sig_vm_u32),
        close_upvalue: decl(module, "jit_close_upvalue", &sig_vm_only),
        op_closure: decl(module, "jit_op_closure", &sig_vm_u32_u32_to_u32),
        op_struct_def: decl(module, "jit_op_struct_def", &sig_vm_u32),
        op_struct_literal: decl(module, "jit_op_struct_literal", &sig_vm_u32_u32_to_u32),
        op_get_field_ic_miss: decl(module, "jit_op_get_field_ic_miss", &sig_vm_u32_ptr_to_u32),
        op_set_field_ic_miss: decl(module, "jit_op_set_field_ic_miss", &sig_vm_u32_ptr_to_u32),
        op_define_method: decl(module, "jit_op_define_method", &sig_vm_u32_u32_to_u32),
        op_method_call: decl(module, "jit_op_method_call", &sig_vm_u32_u32_to_u32),
        op_method_call_ic: decl(module, "jit_op_method_call_ic", &sig_vm_u32_u32_ptr_to_u32),
        stack_as_mut_ptr: decl(module, "jit_stack_as_mut_ptr", &sig_vm_to_ptr),
        stack_len: decl(module, "jit_stack_len", &sig_vm_to_i64),
        stack_pop_one: decl(module, "jit_stack_pop_one", &sig_vm_only),
        stack_pop_n: decl(module, "jit_stack_pop_n", &sig_vm_u32),
        stack_commit_len: decl(module, "jit_stack_commit_len", &sig_vm_i64),
        stack_truncate: decl(module, "jit_stack_truncate", &sig_vm_i64),
        replace_top2_with_bool: decl(module, "jit_replace_top2_with_bool", &sig_vm_u32),
        current_slot_offset: decl(module, "jit_current_slot_offset", &sig_vm_to_i64),
    }
}

pub(super) fn declare_helper_refs(
    ids: &HelperIds,
    module: &mut JITModule,
    builder: &mut FunctionBuilder<'_>,
) -> HelperRefs {
    let mut r = |id| module.declare_func_in_func(id, builder.func);
    HelperRefs {
        push_constant: r(ids.push_constant),
        push_integer_inline: r(ids.push_integer_inline),
        push_float_inline: r(ids.push_float_inline),
        pop: r(ids.pop),
        dup: r(ids.dup),
        build_array: r(ids.build_array),
        index_fast_array_int: r(ids.index_fast_array_int),
        iter_len: r(ids.iter_len),
        iter_prep: r(ids.iter_prep),
        iter_get: r(ids.iter_get),
        iter_entry: r(ids.iter_entry),
        index_assign: r(ids.index_assign),
        index_existing: r(ids.index_existing),
        lock: r(ids.lock),
        type_wrap: r(ids.type_wrap),
        range_limit: r(ids.range_limit),
        check_return: r(ids.check_return),
        check_contract: r(ids.check_contract),
        local_add_array_mod_index: r(ids.local_add_array_mod_index),
        iter_next: r(ids.iter_next),
        struct_field_add_const: r(ids.struct_field_add_const),
        struct_field_add_local: r(ids.struct_field_add_local),
        get_local: r(ids.get_local),
        set_local: r(ids.set_local),
        set_local_checked: r(ids.set_local_checked),
        check_recursion_depth: r(ids.check_recursion_depth),
        check_param_types: r(ids.check_param_types),
        loop_stop: r(ids.loop_stop),
        str_int: r(ids.str_int),
        concat_strings: r(ids.concat_strings),
        add: r(ids.add),
        sub: r(ids.sub),
        mul: r(ids.mul),
        div: r(ids.div),
        modu: r(ids.modu),
        eq: r(ids.eq),
        ne: r(ids.ne),
        lt: r(ids.lt),
        le: r(ids.le),
        gt: r(ids.gt),
        ge: r(ids.ge),
        not: r(ids.not),
        negate: r(ids.negate),
        op_band: r(ids.op_band),
        op_bor: r(ids.op_bor),
        op_bxor: r(ids.op_bxor),
        op_bnot: r(ids.op_bnot),
        op_shl: r(ids.op_shl),
        op_shr: r(ids.op_shr),
        op_log: r(ids.op_log),
        dbg_check_spec_call: r(ids.dbg_check_spec_call),
        peek_truthy: r(ids.peek_truthy),
        pop_truthy: r(ids.pop_truthy),
        op_return: r(ids.op_return),
        op_call: r(ids.op_call),
        op_call_hit: r(ids.op_call_hit),
        op_call_miss: r(ids.op_call_miss),
        get_global: r(ids.get_global),
        set_global: r(ids.set_global),
        define_global: r(ids.define_global),
        define_global_typed: r(ids.define_global_typed),
        get_upvalue: r(ids.get_upvalue),
        set_upvalue: r(ids.set_upvalue),
        close_upvalue: r(ids.close_upvalue),
        op_closure: r(ids.op_closure),
        op_struct_def: r(ids.op_struct_def),
        op_struct_literal: r(ids.op_struct_literal),
        op_get_field_ic_miss: r(ids.op_get_field_ic_miss),
        op_set_field_ic_miss: r(ids.op_set_field_ic_miss),
        op_define_method: r(ids.op_define_method),
        op_method_call: r(ids.op_method_call),
        op_method_call_ic: r(ids.op_method_call_ic),
        stack_as_mut_ptr: r(ids.stack_as_mut_ptr),
        stack_len: r(ids.stack_len),
        stack_pop_one: r(ids.stack_pop_one),
        stack_pop_n: r(ids.stack_pop_n),
        stack_commit_len: r(ids.stack_commit_len),
        stack_truncate: r(ids.stack_truncate),
        replace_top2_with_bool: r(ids.replace_top2_with_bool),
        current_slot_offset: r(ids.current_slot_offset),
    }
}

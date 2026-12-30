//! # Intermediate tree compilation pass
//!
//! This module contains all required operations to compile any intermediate tree into a
//! [`ExtendedBytecodeUnit`].

use crate::{
    builtins::{
        traits::{BuiltinTrait, iterable::ITERATOR_FIELD},
        types::{
            TYPE_TAGS_FIELD, TypeImplementation, list, namespace, obj, pattern,
            stream::{lazy_comprehension, selector_list},
            tuple, unit,
        },
    },
    bytecode::{
        self, ComplexConstant, JUMP_BIASING, NumericConstant, PRIM_FALSE, PRIM_NIL, PRIM_TRUE,
        TableConstantElement,
        extended_bytecode::{
            ExtendedBytecodeUnit, ExtendedInstruction, ExtendedInstructionVariant,
            ExtendedPrototype, ExtendedVariableData, Label,
        },
        op_codes::*,
    },
    diagnostics::{Diagnostic, DiagnosticCollector, Hint},
    errors::{
        DIV_BY_ZERO, DUPLICATED_KEY, ErrorInstance, ErrorInstanceArg, ErrorTemplate,
        NO_VALUE_FOR_PARAM, NOT_UNIT_BLOCK_ELEM, POS_AND_NAMED_VALUE_FOR_PARAM,
        UNINITIALIZED_SYMBOL,
    },
    intermediate_tree::{
        ArithOperator, ArithOperatorVariant, CompOperator, CompOperatorVariant, ExecutionUnit,
        ExecutionUnitVariant, Identifier, LogicOperatorVariant, MiscOperatorVariant, Node,
        NodeVariant,
    },
    passes::{
        compilation::context::{CompilationContext, SlotRange},
        static_evaluation::{ConstantValue, ConstantValueVariant},
        value_closing::{ClosedValueRepository, ClosingTarget},
    },
    runtime::{G_NULL, G_UNIT},
    sources::SourceSection,
};
use core::slice;
use num_bigint::BigInt;
use std::{collections::HashSet, mem};

mod context;

// ----- Compilation processes -----

impl ExecutionUnit {
    /// Compile this execution unit as a LuaJIT bytecode buffer. The result of this function can be
    /// used to execute the semantics described by the execution unit with the LuaJIT engine.
    pub(crate) fn compile(
        &self,
        closed_values: &ClosedValueRepository,
    ) -> Result<ExtendedBytecodeUnit, DiagnosticCollector> {
        // Open the initial compilation context and create the prototypes vector
        let mut compile_context = CompilationContext::new(self, closed_values);

        // Compile the current execution unit
        self.internal_compile(&mut compile_context);

        // Then return the success result
        if compile_context.diagnostics.is_empty() {
            Ok(ExtendedBytecodeUnit::new(
                self.origin_location.source,
                compile_context.prototypes,
            ))
        } else {
            Err(compile_context.diagnostics)
        }
    }

    /// Compile the execution unit and all its children (direct and indirect ones), and place the
    /// result in the provided `output` buffer.
    fn internal_compile<'a, 'b>(&'a self, ctx: &mut CompilationContext<'b>)
    where
        'a: 'b,
    {
        // Save the previous context
        let previous_unit_data = mem::take(&mut ctx.unit_data);
        let previous_instructions = mem::take(&mut ctx.instructions);

        // Push the current execution unit on the stack
        ctx.unit_stack.push(self);

        // Create compilation working values
        let mut arg_count = 0;
        let mut is_variadic = false;

        // Compile the execution unit
        match &self.variant {
            ExecutionUnitVariant::Module { exports, elements } => {
                // Set the emitted prototype as variadic
                is_variadic = true;

                // Declare all locals in the module
                ctx.declare_locals(exports);

                // Compile module elements
                for elem in elements {
                    let elem_access = elem.compile_as_access(ctx, None);
                    elem_access.release(ctx);
                }

                // Reserve a slot for the module table
                let result_tmp = ctx.get_slot();

                // Create a source section at the end of the module
                let end_source_section = SourceSection::new(
                    self.origin_location.source,
                    self.origin_location.end,
                    self.origin_location.end,
                );

                // Emit instructions to create the module table
                emit_new_table(ctx, &end_source_section, result_tmp, 0, exports.len() as u32);
                emit_set_metatable(
                    ctx,
                    Some(&end_source_section),
                    result_tmp,
                    &namespace::IMPLEMENTATION,
                );
                for local_to_export in exports {
                    let local_id = self.get_local_identifier(*local_to_export);
                    let local_slot = ctx.get_local_slot(*local_to_export);
                    emit_table_member_write(
                        ctx,
                        Some(&end_source_section),
                        local_slot,
                        result_tmp,
                        &local_id.text,
                    );
                }

                // Emit local values closing
                emit_closing_instruction(ctx);

                // Release locals
                ctx.release_locals(exports);

                // Emit returning of the module table
                ctx.instructions
                    .ad(&end_source_section, RET1, result_tmp, 2);
                ctx.release_slot(result_tmp);
            }
            ExecutionUnitVariant::Function { params, body } => {
                // Set the argument count and add one for the named arguments table
                arg_count = params.len();

                // Declare and initialize function parameters
                for (id, _) in params.iter() {
                    ctx.declare_local(*id);
                }

                // Get the slot of the named arguments table and flag it as initialized
                let named_args_id = params[0].0;
                let named_args_slot = ctx.get_local_slot(named_args_id);
                ctx.init_local(named_args_id);

                // Emit instructions to ensure all parameters have a valid and unique value
                for (param_id, maybe_default_value) in &params[1..] {
                    // Get the parameter slot and name
                    let param_slot = ctx.get_local_slot(*param_id);
                    let param_name = ctx.get_local_identifier(*param_id).text.clone();

                    // Create working labels
                    let no_value_label = ctx.instructions.new_label();
                    let test_both_label = ctx.instructions.new_label();
                    let next_label = ctx.instructions.new_label();

                    // Flag the parameter as initialized
                    ctx.init_local(*param_id);

                    // Test if the parameter has a positional value
                    ctx.instructions.ad_no_loc(ISNEP, param_slot, PRIM_NIL);
                    ctx.goto(test_both_label);

                    // If there is no positional value, start by checking if there is a named value
                    // for the parameter.
                    ctx.instructions.ad_no_loc(ISEQP, named_args_slot, PRIM_NIL);
                    ctx.goto(no_value_label);
                    emit_table_member_read(ctx, None, param_slot, named_args_slot, &param_name);
                    ctx.instructions.ad_no_loc(ISNEP, param_slot, PRIM_NIL);
                    ctx.goto(next_label);

                    // If parameter has no value, emit an error
                    ctx.instructions.label(no_value_label);
                    if let Some(default_value) = maybe_default_value {
                        default_value.compile_as_value(ctx, param_slot);
                    } else {
                        emit_runtime_error(
                            ctx,
                            None,
                            &NO_VALUE_FOR_PARAM,
                            &[ErrorInstanceArg::Static(param_name.clone())],
                        );
                    }

                    // Test if the parameter have both positional and named values
                    ctx.instructions.label(test_both_label);
                    ctx.instructions.ad_no_loc(ISEQP, named_args_slot, PRIM_NIL);
                    ctx.goto(next_label);
                    let named_value_tmp = ctx.get_slot();
                    emit_table_member_read(
                        ctx,
                        None,
                        named_value_tmp,
                        named_args_slot,
                        &param_name,
                    );
                    ctx.instructions.ad_no_loc(ISEQP, named_value_tmp, PRIM_NIL);
                    ctx.goto(next_label);
                    ctx.release_slot(named_value_tmp);
                    emit_runtime_error(
                        ctx,
                        None,
                        &POS_AND_NAMED_VALUE_FOR_PARAM,
                        &[ErrorInstanceArg::Static(param_name)],
                    );

                    // Label the next instruction
                    ctx.instructions.label(next_label);
                }

                // The compile the body as a returning node
                body.compile_as_function_body(ctx);

                // Release function parameters
                for (id, _) in params {
                    ctx.release_local(*id);
                }
            }
            ExecutionUnitVariant::RawCallable { params, body } => {
                // Store the argument count
                arg_count = params.len();

                // Initialize function parameters
                for param_id in params {
                    ctx.declare_local(*param_id);
                    ctx.init_local(*param_id);
                }

                // Finally compile the body of the function
                body.compile_as_function_body(ctx);

                // Release function parameters
                ctx.release_locals(params);
            }
        };

        // Emit instructions to initialize unsafely closed values
        for (value_id, is_safe) in &ctx
            .closed_values
            .get_info_for_unit(ctx.current_unit())
            .closed_values
        {
            if !*is_safe {
                ctx.instructions.insert_instruction(
                    0,
                    ExtendedInstruction {
                        origin_location: None,
                        variant: ExtendedInstructionVariant::AD {
                            op_code: KPRI,
                            a: ctx.get_local_slot(*value_id),
                            d: PRIM_NIL,
                        },
                    },
                );
            }
        }

        // Sort closed values by their index
        let mut sorted_up_values = ctx
            .get_closed_access()
            .iter()
            .map(|(id, info)| (ctx.get_local_identifier(*id).text.as_str(), info))
            .collect::<Vec<_>>();
        sorted_up_values.sort_by_key(|(_, info)| info.index);

        // Create up-values from sorted closed values
        let up_values = sorted_up_values
            .into_iter()
            .map(|(name, uv)| match uv.target {
                ClosingTarget::ParentLocal(s) => {
                    bytecode::UpValue::parent_local(name, ctx.get_local_slot(s) as u16)
                }
                ClosingTarget::ParentClosedAccess(u) => {
                    bytecode::UpValue::parent_up_value(name, u as u16)
                }
            })
            .collect();

        // Restore the previous compilation context
        ctx.unit_stack.pop();
        let mut data = mem::replace(&mut ctx.unit_data, previous_unit_data);
        let instructions = mem::replace(&mut ctx.instructions, previous_instructions);

        // Tell the parent execution unit it has a child
        ctx.unit_data.has_child = true;

        // We add the prototype identifier as the last numeric constant of the prototype
        data.constants
            .numeric_constants
            .push(NumericConstant::Integer(ctx.prototypes.len() as i32));

        // Create the bytecode prototype and add it to the current context result
        ctx.prototypes.push(ExtendedPrototype {
            has_child: data.has_child,
            is_variadic,
            has_ffi: false,
            arg_count,
            frame_size: data.frame_size,
            instructions,
            up_values,
            complex_consts: data.constants.complex_constants,
            numeric_consts: data.constants.numeric_constants,
            name: self.name.clone(),
            origin_location: self.origin_location,
            variable_data: data
                .locals_debug_info
                .iter()
                .map(|(n, b)| ExtendedVariableData {
                    name: self.get_local_identifier(*n).text.clone(),
                    birth_label: b.birth_label,
                    death_label: b.death_label,
                })
                .collect(),
        })
    }
}

impl Node {
    /// Compile the node as a value creating unit, meaning that the result of this node execution is
    /// placed into the `target_slot` during the execution. Instructions produced by this
    /// compilation are placed in the `output` vector.
    fn compile_as_value(&self, ctx: &mut CompilationContext, result_slot: u8) {
        // If the node can be evaluated as a constant value that can be directly compiled, just
        // return now.
        if let Some(constant) = self.eval_as_constant()
            && constant.try_to_compile(ctx, result_slot)
        {
            return;
        }

        // If we reach here the node can't be evaluated as a constant, so we have to compile it
        // manually
        match &self.variant {
            // --- Call expressions
            NodeVariant::CallExpr { callee, positional_args, named_args } => {
                // Prepare the call by getting working slots
                let call_slots = Self::prepare_function_call(
                    ctx,
                    &self.origin_location,
                    callee,
                    positional_args,
                    named_args,
                );

                // Finally emit a call instruction and place the result in the result slot
                ctx.instructions.abc(
                    &self.origin_location,
                    CALL,
                    call_slots.first,
                    2,
                    call_slots.count() - 1,
                );
                ctx.instructions.ad(
                    &self.origin_location,
                    MOV,
                    result_slot,
                    call_slots.first as u16,
                );
                ctx.release_slots(call_slots);
            }

            // --- Composite expressions
            NodeVariant::DottedExpr { prefix, suffix } => {
                // Compile the prefix node
                let prefix_access = prefix.compile_as_access(ctx, Some(result_slot));

                // Then we get the table member corresponding to the suffix
                emit_table_member_read(
                    ctx,
                    Some(&self.origin_location),
                    result_slot,
                    prefix_access.slot(),
                    &suffix.text,
                );
                prefix_access.release(ctx);
            }
            NodeVariant::LengthExpr(value) => {
                let value_access = value.compile_as_access(ctx, Some(result_slot));
                ctx.instructions.ad(
                    &self.origin_location,
                    LEN,
                    result_slot,
                    value_access.slot() as u16,
                );
                value_access.release(ctx);
            }
            NodeVariant::IndexExpr { indexed_val, index } => {
                // Compile the indexed value and the index
                let indexed_value_access = indexed_val.compile_as_access(ctx, Some(result_slot));
                let index_access = index.compile_as_access(ctx, None);

                // Emit indexing instruction
                ctx.instructions.abc(
                    &self.origin_location,
                    TGETV,
                    result_slot,
                    indexed_value_access.slot(),
                    index_access.slot(),
                );

                // Finally, release reserved slot
                indexed_value_access.release(ctx);
                index_access.release(ctx);
            }
            NodeVariant::InClause { value, collection } => {
                // First compile the value to look for
                let value_access = value.compile_as_access(ctx, None);

                // First compile the iterable value
                let iterable_access = collection.compile_as_access(ctx, None);

                // Set the result to "true" by default
                ctx.instructions
                    .ad(&self.origin_location, KPRI, result_slot, PRIM_TRUE);

                // Then emit the iteration code
                let next_label = ctx.instructions.new_label();
                let success_label = ctx.instructions.new_label();
                emit_iteration(
                    ctx,
                    &self.origin_location,
                    iterable_access.slot(),
                    next_label,
                    |ctx, variant_slot| {
                        ctx.instructions.ad(
                            &self.origin_location,
                            ISEQV,
                            value_access.slot(),
                            variant_slot as u16,
                        );
                        ctx.goto(success_label);
                    },
                );

                // Label the next instruction
                ctx.instructions.label(next_label);

                // Emit instruction to set the result to "false"
                ctx.instructions
                    .ad(&self.origin_location, KPRI, result_slot, PRIM_FALSE);
                ctx.instructions.label(success_label);

                // Release slots
                value_access.release(ctx);
                iterable_access.release(ctx);
            }
            NodeVariant::IfExpr { condition, consequence, alternative } => {
                // In a first place, we try to evaluate the condition as a boolean constant. If it
                // succeeds, we only compile the useful branch.
                if let Some(ConstantValue {
                    variant: ConstantValueVariant::Bool(const_cond), ..
                }) = condition.eval_as_constant()
                {
                    if const_cond {
                        consequence.compile_as_value(ctx, result_slot);
                    } else {
                        alternative.compile_as_value(ctx, result_slot);
                    }
                    return;
                }

                // Create required labels
                let alternative_label = ctx.instructions.new_label();
                let next_label = ctx.instructions.new_label();

                // Compile the condition as a branching node
                condition.compile_as_branching(ctx, alternative_label);

                // Then, compile the consequence, that is going to be executed if the condition is
                // true
                consequence.compile_as_value(ctx, result_slot);
                ctx.goto(next_label);

                // Finally, compile the alternative with the appropriate label
                ctx.instructions.label(alternative_label);
                alternative.compile_as_value(ctx, result_slot);
                ctx.instructions.label(next_label);
            }
            NodeVariant::BlockExpr { body, val } => {
                // Compile the block body
                Self::compile_block_body(ctx, result_slot, body);

                // Then compile the expression representing the value of the block
                val.compile_as_value(ctx, result_slot);
            }

            // --- Binary operations
            NodeVariant::ArithBinOp { left, operator, right } => {
                // Try to compile the operation with a constant-operand shape
                let mut already_compiled = false;
                if let Some(left_numeric_constant) = left
                    .eval_as_constant()
                    .and_then(|c| c.to_numeric_constant())
                {
                    already_compiled = compile_arith_bin_op_with_constant_operand(
                        ctx,
                        result_slot,
                        self,
                        operator,
                        right,
                        left_numeric_constant,
                        true,
                    );
                } else if let Some(right_numeric_constant) = right
                    .eval_as_constant()
                    .and_then(|c| c.to_numeric_constant())
                {
                    already_compiled = compile_arith_bin_op_with_constant_operand(
                        ctx,
                        result_slot,
                        self,
                        operator,
                        left,
                        right_numeric_constant,
                        false,
                    )
                }

                // If the node hasn't been compile yet, fallback on emitting the fully slot-based
                // variant.
                if !already_compiled {
                    // Compile operands
                    let left_access = left.compile_as_access(ctx, Some(result_slot));
                    let right_access = right.compile_as_access(ctx, None);

                    // Emit code to check the divider isn't equal to zero
                    if matches!(operator.variant, ArithOperatorVariant::Divide) {
                        emit_div_by_zero_check(
                            ctx,
                            Some(&self.origin_location),
                            right_access.slot(),
                        );
                    }

                    // Finally emit the code to perform the operation
                    let op = match operator.variant {
                        ArithOperatorVariant::Plus => ADDVV,
                        ArithOperatorVariant::Minus => SUBVV,
                        ArithOperatorVariant::Multiply => MULVV,
                        ArithOperatorVariant::Divide => DIVVV,
                    };
                    ctx.instructions.abc(
                        &self.origin_location,
                        op,
                        result_slot,
                        left_access.slot(),
                        right_access.slot(),
                    );
                    left_access.release(ctx);
                    right_access.release(ctx);
                }

                // Emit a call to floor the division result
                if matches!(operator.variant, ArithOperatorVariant::Divide) {
                    emit_int_part_fetching(ctx, Some(&self.origin_location), result_slot);
                }
            }
            NodeVariant::LogicBinOp { .. } | NodeVariant::CompBinOp { .. } => {
                // Create required labels
                let if_false_label = ctx.instructions.new_label();
                let next_label = ctx.instructions.new_label();

                // Compile the current node as branching to emit short circuiting instructions
                self.compile_as_branching(ctx, if_false_label);

                // Emit the code to set the result to "true"
                ctx.instructions
                    .ad(&self.origin_location, KPRI, result_slot, PRIM_TRUE);
                ctx.goto(next_label);

                // Emit the code to set the result to "false"
                ctx.instructions.label(if_false_label);
                ctx.instructions
                    .ad(&self.origin_location, KPRI, result_slot, PRIM_FALSE);

                // Label the next instruction as such
                ctx.instructions.label(next_label);
            }
            NodeVariant::MiscBinOp { left, operator, right } => {
                let (left_access, right_access) = match operator.variant {
                    // The concatenation operation requires that values are stored in contiguous
                    // slots.
                    MiscOperatorVariant::Concat => {
                        let operand_slots = ctx.reserve_contiguous_slots(2);
                        left.compile_as_value(ctx, operand_slots.first);
                        right.compile_as_value(ctx, operand_slots.last);
                        (
                            ValueAccess::OwnedTmp(operand_slots.first),
                            ValueAccess::OwnedTmp(operand_slots.last),
                        )
                    }
                };
                let op = match operator.variant {
                    MiscOperatorVariant::Concat => CAT,
                };
                ctx.instructions.abc(
                    &self.origin_location,
                    op,
                    result_slot,
                    left_access.slot(),
                    right_access.slot(),
                );
                left_access.release(ctx);
                right_access.release(ctx);
            }

            // --- Unary operations
            NodeVariant::ArithUnOp { operator, operand } => {
                let operand_access = operand.compile_as_access(ctx, Some(result_slot));
                let op = match operator.variant {
                    ArithOperatorVariant::Plus => MOV,
                    ArithOperatorVariant::Minus => UNM,
                    _ => unreachable!(),
                };
                ctx.instructions.ad(
                    &self.origin_location,
                    op,
                    result_slot,
                    operand_access.slot() as u16,
                );
                operand_access.release(ctx);
            }
            NodeVariant::LogicUnOp { operator, operand } => {
                let operand_access = operand.compile_as_access(ctx, Some(result_slot));
                let op = match operator.variant {
                    LogicOperatorVariant::Not => NOT,
                    _ => unreachable!(),
                };
                ctx.instructions.ad(
                    &self.origin_location,
                    op,
                    result_slot,
                    operand_access.slot() as u16,
                );
                operand_access.release(ctx);
            }

            // --- Lazy values
            NodeVariant::LazyComprehension { source_iterables, body_index } => {
                // First load the empty table that is going to be the result
                emit_new_table(ctx, &self.origin_location, result_slot, 0, 5);

                // Then compile all source iterables, placing them in a table in the same order
                let collections_table_slot = ctx.get_slot();
                emit_new_table(
                    ctx,
                    &self.origin_location,
                    collections_table_slot,
                    source_iterables.len() as u16,
                    0,
                );
                for (i, collection) in source_iterables.iter().enumerate() {
                    let collection_access = collection.compile_as_access(ctx, None);
                    emit_table_index_write(
                        ctx,
                        Some(&self.origin_location),
                        collection_access.slot(),
                        collections_table_slot,
                        i + 1,
                    );
                    collection_access.release(ctx);
                }

                // Place the table with all source collections in the resulting value
                emit_table_member_write(
                    ctx,
                    Some(&self.origin_location),
                    collections_table_slot,
                    result_slot,
                    lazy_comprehension::COLLECTIONS_FIELD,
                );
                ctx.release_slot(collections_table_slot);

                // Get the child execution unit representing the comprehension body and place it in
                // the result.
                let body_slot = ctx.get_slot();
                Self::compile_child_unit(
                    ctx,
                    body_slot,
                    &self.origin_location,
                    *body_index as usize,
                );
                emit_table_member_write(
                    ctx,
                    Some(&self.origin_location),
                    body_slot,
                    result_slot,
                    lazy_comprehension::BODY_FIELD,
                );
                ctx.release_slot(body_slot);

                // Finally, set the meta-table of the resulting value
                emit_set_metatable(
                    ctx,
                    Some(&self.origin_location),
                    result_slot,
                    &lazy_comprehension::SPECIALIZATION,
                );
            }
            NodeVariant::SelectorInstantiation {
                root,
                depth,
                min_depth,
                max_depth,
                body_index,
            } => {
                // First load the empty table that is going to be the result
                emit_new_table(ctx, &self.origin_location, result_slot, 0, 7);

                // Get the body index and emit code to place it in the result
                let body_slot = ctx.get_slot();
                Self::compile_child_unit(
                    ctx,
                    body_slot,
                    &self.origin_location,
                    *body_index as usize,
                );
                emit_table_member_write(
                    ctx,
                    Some(&self.origin_location),
                    body_slot,
                    result_slot,
                    selector_list::BODY_FIELD,
                );
                ctx.release_slot(body_slot);

                // Compile depths, min_depth and max_depth and emit code to place them in the
                // result.
                for (field_name, node) in &[
                    (selector_list::ROOT_FIELD, root),
                    (selector_list::DEPTH_FIELD, depth),
                    (selector_list::MIN_DEPTH_FIELD, min_depth),
                    (selector_list::MAX_DEPTH_FIELD, max_depth),
                ] {
                    let field_access = node.compile_as_access(ctx, None);
                    emit_table_member_write(
                        ctx,
                        Some(&node.origin_location),
                        field_access.slot(),
                        result_slot,
                        field_name,
                    );
                }

                // Finally, set the meta-table of the result
                emit_set_metatable(
                    ctx,
                    Some(&self.origin_location),
                    result_slot,
                    &selector_list::SPECIALIZATION,
                );
            }

            // --- Value introduction
            NodeVariant::WithLocals { ids, expr } => {
                ctx.declare_locals(ids);
                expr.compile_as_value(ctx, result_slot);
                ctx.release_locals(ids);
            }
            NodeVariant::InitLocal { id, val } => {
                // Initialize the local value and get its slot
                ctx.init_local(*id);
                let binding_slot = ctx.get_local_slot(*id);

                // Compile the initialization value
                val.compile_as_value(ctx, binding_slot);

                // Finally, set the result to unit
                emit_global_read(ctx, Some(&self.origin_location), result_slot, G_UNIT);
            }
            NodeVariant::Let { id, value, r#in } => {
                // Get an access to the value and set it as a temporary
                let value_access = value.compile_as_access(ctx, None);
                ctx.let_bindings.insert(*id, value_access.slot());

                // Compile the body
                r#in.compile_as_value(ctx, result_slot);

                // Release access the the value and remove it from temporaries table
                ctx.let_bindings.remove(id);
                value_access.release(ctx);
            }

            // --- Value accesses
            NodeVariant::ReadLocal(id) => {
                // First check if the identifier is in the current frame
                if ctx.is_in_current_frame(*id) {
                    ctx.instructions.ad(
                        &self.origin_location,
                        MOV,
                        result_slot,
                        ctx.get_local_slot(*id) as u16,
                    );
                }
                // Otherwise, we know that the value is an up-value
                else {
                    // Get information about the up-value
                    let (uv_index, is_safe) = {
                        let closed_access = ctx.get_closed_access().get(id).unwrap();
                        (closed_access.index, closed_access.is_safe)
                    };

                    // Then emit instructions to read the up-value and check it
                    ctx.instructions
                        .ad(&self.origin_location, UGET, result_slot, uv_index as u16);
                    if !is_safe {
                        let next_label = ctx.instructions.new_label();
                        ctx.instructions
                            .ad(&self.origin_location, ISNEP, result_slot, PRIM_NIL);
                        ctx.goto(next_label);
                        emit_runtime_error(
                            ctx,
                            Some(&self.origin_location),
                            &UNINITIALIZED_SYMBOL,
                            &[ErrorInstanceArg::Static(
                                ctx.get_local_identifier(*id).text.clone(),
                            )],
                        );
                        ctx.instructions.label(next_label);
                    }
                }
            }
            NodeVariant::ReadGlobal(symbol) => {
                emit_global_read(ctx, Some(&self.origin_location), result_slot, symbol);
            }

            // --- Child execution unit access
            NodeVariant::ReadChildUnit(child_index) => {
                Self::compile_child_unit(
                    ctx,
                    result_slot,
                    &self.origin_location,
                    *child_index as usize,
                );
            }

            // --- Temporary values
            NodeVariant::ReadLetBinding(id) => {
                let tmp_slot = *ctx
                    .let_bindings
                    .get(id)
                    .expect("Unknown temporary identifier");
                ctx.instructions
                    .ad(&self.origin_location, MOV, result_slot, tmp_slot as u16);
            }

            // --- Type checkers
            NodeVariant::InstanceOf { expression, .. }
            | NodeVariant::HasTrait { expression, .. } => {
                // Get an access to the tested expression
                let expression_access = expression.compile_as_access(ctx, None);

                // Set the default result to "true"
                ctx.instructions
                    .ad(&self.origin_location, KPRI, result_slot, PRIM_TRUE);

                // Emit the type checking
                let next_label = ctx.instructions.new_label();
                match &self.variant {
                    NodeVariant::InstanceOf { expected_type_tag, .. } => emit_type_check(
                        ctx,
                        Some(&self.origin_location),
                        expression_access.slot(),
                        *expected_type_tag,
                        next_label,
                        false,
                    ),
                    NodeVariant::HasTrait { expected_trait, .. } => emit_trait_check(
                        ctx,
                        Some(&self.origin_location),
                        expression_access.slot(),
                        expected_trait,
                        next_label,
                        false,
                    ),
                    _ => unreachable!(),
                };
                ctx.instructions
                    .ad(&self.origin_location, KPRI, result_slot, PRIM_FALSE);

                // Release the expression access
                expression_access.release(ctx);

                // Finally, label the next instruction
                ctx.instructions.label(next_label);
            }

            // --- Error emission
            NodeVariant::RuntimeError { error_template, message_args } => {
                // Create vectors to store error arguments and slots to release
                let mut error_args = Vec::with_capacity(message_args.len());
                let mut slots_to_release = Vec::new();

                // Compile message arguments node, optimizing constant ones
                for message_arg in message_args {
                    if let Some(static_value) = message_arg.eval_as_constant() {
                        error_args.push(ErrorInstanceArg::Static(static_value.to_string()));
                    } else {
                        let arg_access = message_arg.compile_as_access(ctx, None);
                        error_args.push(ErrorInstanceArg::LocalValue(arg_access.slot()));
                        slots_to_release.push(arg_access);
                    }
                }

                // Emit the code to raise the error at runtime
                emit_runtime_error(ctx, Some(&self.origin_location), error_template, &error_args);

                // Finally, release slots
                slots_to_release.into_iter().for_each(|s| s.release(ctx));
            }

            // --- Non-trivial literals
            NodeVariant::TupleLiteral(elements) | NodeVariant::ListLiteral(elements) => {
                // Compile nodes inside the tuple literals and place them in a table
                Self::compile_table(ctx, result_slot, &self.origin_location, elements, &Vec::new());

                // Then set the meta-table of this new table
                let type_impl = match &self.variant {
                    NodeVariant::TupleLiteral(_) => &tuple::IMPLEMENTATION,
                    NodeVariant::ListLiteral(_) => &list::IMPLEMENTATION,
                    _ => unreachable!(),
                };
                emit_set_metatable(ctx, Some(&self.origin_location), result_slot, type_impl);
            }
            NodeVariant::ObjectLiteral(items) => {
                // Check if there is the same key multiple times in the object and emit a diagnostic
                // if so.
                let mut seen_keys: HashSet<&Identifier> = HashSet::new();
                for (key, _) in items {
                    if let Some(previous_key) = seen_keys.get(key) {
                        ctx.diagnostics
                            .add(Diagnostic::from_error_template_with_hints(
                                &key.origin_location,
                                &DUPLICATED_KEY,
                                slice::from_ref(&key.text),
                                vec![Hint::new(
                                    String::from("Previous key declared here"),
                                    previous_key.origin_location,
                                )],
                            ));
                    } else {
                        seen_keys.insert(key);
                    }
                }

                // Then compile the object value
                Self::compile_table(ctx, result_slot, &self.origin_location, &Vec::new(), items);
                emit_set_metatable(
                    ctx,
                    Some(&self.origin_location),
                    result_slot,
                    &obj::IMPLEMENTATION,
                );
            }

            // --- All trivial literal nodes should've been compiled by now
            NodeVariant::NilLiteral
            | NodeVariant::NullLiteral
            | NodeVariant::UnitLiteral
            | NodeVariant::BoolLiteral(_)
            | NodeVariant::IntLiteral(_)
            | NodeVariant::StringLiteral(_)
            | NodeVariant::PatternLiteral(_) => unreachable!(),
        }

        /// Try compiling the provided arithmetic operation in a constant optimized way, returning
        /// whether it is successful.
        fn compile_arith_bin_op_with_constant_operand(
            ctx: &mut CompilationContext,
            result_slot: u8,
            operation: &Node,
            operator: &ArithOperator,
            variable_operand: &Node,
            constant_operand: NumericConstant,
            is_constant_left: bool,
        ) -> bool {
            // If the right operand is 0 and the operation is a division, we statically know that
            // the code is invalid.
            if !is_constant_left && constant_operand == NumericConstant::Integer(0) {
                ctx.diagnostics.add(Diagnostic::error_from_template::<&str>(
                    &operation.origin_location,
                    &DIV_BY_ZERO,
                    &[],
                ));
                return true;
            }

            // Get the operation code regarding the arithmetic operator
            let op = match operator.variant {
                ArithOperatorVariant::Plus => ADDVN,
                ArithOperatorVariant::Minus => {
                    if is_constant_left {
                        SUBNV
                    } else {
                        SUBVN
                    }
                }
                ArithOperatorVariant::Multiply => MULVN,
                ArithOperatorVariant::Divide => {
                    if is_constant_left {
                        DIVNV
                    } else {
                        DIVVN
                    }
                }
            };

            // Try to get the numeric constant index as an u8
            if let Some(numeric_cst) = ctx
                .unit_data
                .constants
                .try_from_numeric_constant_as_u8(constant_operand)
            {
                // First compile the variable operand
                let operand_access = variable_operand.compile_as_access(ctx, Some(result_slot));

                // Emit code to check the divider isn't equal to zero
                if is_constant_left && matches!(operator.variant, ArithOperatorVariant::Divide) {
                    emit_div_by_zero_check(
                        ctx,
                        Some(&operation.origin_location),
                        operand_access.slot(),
                    );
                }

                // Emit the code the perform the arithmetic operation with the constant operand
                ctx.instructions.abc(
                    &operation.origin_location,
                    op,
                    result_slot,
                    operand_access.slot(),
                    numeric_cst,
                );
                operand_access.release(ctx);

                // Return the success
                true
            } else {
                // The compilation failed
                false
            }
        }
    }

    /// Compile the node as a value, but instead of placing it in a result slot like the
    /// [`Self::compile_as_value`] function does, this function returns a value representing an
    /// access to the node's result. If the compiled node represent an access to an already stored
    /// value, the result allow direct access to it, avoiding a useless copy. Otherwise, this
    /// function reserve a temporary slot (or use the already reserved provided one), and use the
    /// [`Self::compile_as_value`] function to place the node result in it.
    fn compile_as_access(
        &self,
        ctx: &mut CompilationContext,
        already_reserved_slot: Option<u8>,
    ) -> ValueAccess {
        fn fallback(
            ctx: &mut CompilationContext,
            already_reserved_slot: Option<u8>,
            node: &Node,
        ) -> ValueAccess {
            let result_access = if let Some(already_reserved) = already_reserved_slot {
                ValueAccess::BorrowedTmp(already_reserved)
            } else {
                ValueAccess::OwnedTmp(ctx.get_slot())
            };
            node.compile_as_value(ctx, result_access.slot());
            result_access
        }

        match &self.variant {
            NodeVariant::CallExpr { callee, positional_args, named_args } => {
                // Prepare the call by getting slots used for it
                let call_slots = Self::prepare_function_call(
                    ctx,
                    &self.origin_location,
                    callee,
                    positional_args,
                    named_args,
                );

                // Emit the call instruction
                ctx.instructions.abc(
                    &self.origin_location,
                    CALL,
                    call_slots.first,
                    2,
                    call_slots.count() - 1,
                );

                // Then free all slots except the first one that contains the result
                ctx.release_slots(call_slots.sub_range(Some(1), None));
                ValueAccess::OwnedTmp(call_slots.first)
            }

            NodeVariant::WithLocals { ids, expr } => {
                ctx.declare_locals(ids);
                let res = expr.compile_as_access(ctx, already_reserved_slot);
                ctx.release_locals(ids);
                res
            }

            NodeVariant::ReadLocal(id) => {
                // We only handle local value accessing
                if ctx.is_in_current_frame(*id) {
                    ValueAccess::BorrowedTmp(ctx.get_local_slot(*id))
                } else {
                    fallback(ctx, already_reserved_slot, self)
                }
            }

            NodeVariant::Let { id, value, r#in: body } => {
                // Get an access to the value and set it as a temporary
                let value_access = value.compile_as_access(ctx, None);
                ctx.let_bindings.insert(*id, value_access.slot());

                // Compile the body
                let res = body.compile_as_access(ctx, already_reserved_slot);

                // Release access the the value and remove it from temporaries table
                ctx.let_bindings.remove(id);
                value_access.release(ctx);

                // Finally return the result on the body result
                res
            }

            NodeVariant::ReadLetBinding(id) => {
                let tmp_slot = *ctx
                    .let_bindings
                    .get(id)
                    .expect("Unknown temporary identifier");
                ValueAccess::BorrowedTmp(tmp_slot)
            }

            _ => fallback(ctx, already_reserved_slot, self),
        }
    }

    /// Compile the node as a branching one. It means that the node value is going to be tested at
    /// runtime, and if it is falsy, execution is going to jump to the provided `if_false_label`
    /// label. This function also optimize boolean evaluation of logic and equality operations.
    fn compile_as_branching(&self, ctx: &mut CompilationContext, if_false_label: Label) {
        // Use the `internal_compile` function to compile the node as a branching one
        let if_true_label = ctx.instructions.new_label();
        internal_compile(self, ctx, if_true_label, if_false_label, BranchingKind::IfFalse);
        ctx.instructions.label(if_true_label);

        /// Internal branching compilation function, this is used to hide branching optimization to
        /// other compiler parts.
        fn internal_compile(
            node: &Node,
            ctx: &mut CompilationContext,
            if_true_label: Label,
            if_false_label: Label,
            branching_kind: BranchingKind,
        ) {
            // Closure to try compiling the provided comparison operation in a constant optimized
            // way, returning whether it is successful.
            let compile_comp_bin_op_with_constant_operand =
                |ctx: &mut CompilationContext,
                 operator: &CompOperator,
                 variable_operand: &Node,
                 constant_operand: &ConstantValue| {
                    // Get operation code and the "d" operand if possible
                    let maybe_op_and_d = match (operator.variant, branching_kind) {
                        (CompOperatorVariant::Equals, BranchingKind::IfFalse)
                        | (CompOperatorVariant::NotEquals, BranchingKind::IfTrue) => {
                            match &constant_operand.variant {
                                ConstantValueVariant::Nil => Some((ISNEP, PRIM_NIL)),
                                ConstantValueVariant::Bool(constant_bool) => Some((
                                    ISNEP,
                                    if *constant_bool { PRIM_TRUE } else { PRIM_FALSE },
                                )),
                                ConstantValueVariant::String(s) => {
                                    Some((ISNES, ctx.unit_data.constants.get_from_string(s)))
                                }
                                _ => constant_operand.to_numeric_constant().map(|n| {
                                    (ISNEN, ctx.unit_data.constants.get_from_numeric_constant(n))
                                }),
                            }
                        }
                        (CompOperatorVariant::NotEquals, BranchingKind::IfFalse)
                        | (CompOperatorVariant::Equals, BranchingKind::IfTrue) => {
                            match &constant_operand.variant {
                                ConstantValueVariant::Nil => Some((ISEQP, PRIM_NIL)),
                                ConstantValueVariant::Bool(constant_bool) => Some((
                                    ISEQP,
                                    if *constant_bool { PRIM_TRUE } else { PRIM_FALSE },
                                )),
                                ConstantValueVariant::String(s) => {
                                    Some((ISEQS, ctx.unit_data.constants.get_from_string(s)))
                                }
                                _ => constant_operand.to_numeric_constant().map(|n| {
                                    (ISEQN, ctx.unit_data.constants.get_from_numeric_constant(n))
                                }),
                            }
                        }
                        _ => None,
                    };

                    // Compile the node if possible
                    if let Some((op, d)) = maybe_op_and_d {
                        // Get an access to the variable operand
                        let operand_access = variable_operand.compile_as_access(ctx, None);

                        // Emit the branching instruction
                        ctx.instructions
                            .ad(&node.origin_location, op, operand_access.slot(), d);
                        ctx.goto(match branching_kind {
                            BranchingKind::IfTrue => if_true_label,
                            BranchingKind::IfFalse => if_false_label,
                        });

                        // Label the next instruction as such and release the operand access
                        operand_access.release(ctx);
                        true
                    } else {
                        false
                    }
                };

            match &node.variant {
                NodeVariant::LogicBinOp { left, operator, right } => {
                    // Create a label in case left operand is also a short circuit operation
                    let eval_right_part_label = ctx.instructions.new_label();

                    // First, evaluate the left operand as a branching
                    match operator.variant {
                        LogicOperatorVariant::Or => {
                            internal_compile(
                                left,
                                ctx,
                                if_true_label,
                                eval_right_part_label,
                                BranchingKind::IfTrue,
                            );
                        }
                        LogicOperatorVariant::And => {
                            internal_compile(
                                left,
                                ctx,
                                eval_right_part_label,
                                if_false_label,
                                BranchingKind::IfFalse,
                            );
                        }
                        _ => unreachable!(),
                    }

                    // Then, emit code to evaluate the right operand
                    ctx.instructions.label(eval_right_part_label);
                    internal_compile(right, ctx, if_true_label, if_false_label, branching_kind);
                }

                NodeVariant::CompBinOp { left, operator, right } => {
                    // Try to compile the operation with a constant-operand shape
                    let already_compiled = match (left.eval_as_constant(), right.eval_as_constant())
                    {
                        (_, Some(right_constant_value)) => {
                            compile_comp_bin_op_with_constant_operand(
                                ctx,
                                operator,
                                left,
                                &right_constant_value,
                            )
                        }
                        (Some(left_constant_value), _) => {
                            compile_comp_bin_op_with_constant_operand(
                                ctx,
                                operator,
                                right,
                                &left_constant_value,
                            )
                        }
                        _ => false,
                    };

                    // If the node hasn't been compile yet, fallback on emitting the fully
                    // slot-based variant.
                    if !already_compiled {
                        // Get access to left and right values
                        let left_access = left.compile_as_access(ctx, None);
                        let right_access = right.compile_as_access(ctx, None);

                        // Get the inverted comparison operation code according to the operator
                        let op = match (operator.variant, branching_kind) {
                            (CompOperatorVariant::Equals, BranchingKind::IfFalse)
                            | (CompOperatorVariant::NotEquals, BranchingKind::IfTrue) => ISNEV,
                            (CompOperatorVariant::NotEquals, BranchingKind::IfFalse)
                            | (CompOperatorVariant::Equals, BranchingKind::IfTrue) => ISEQV,
                            (CompOperatorVariant::Greater, BranchingKind::IfFalse)
                            | (CompOperatorVariant::LessOrEquals, BranchingKind::IfTrue) => ISLE,
                            (CompOperatorVariant::LessOrEquals, BranchingKind::IfFalse)
                            | (CompOperatorVariant::Greater, BranchingKind::IfTrue) => ISGT,
                            (CompOperatorVariant::GreaterOrEquals, BranchingKind::IfFalse)
                            | (CompOperatorVariant::Less, BranchingKind::IfTrue) => ISLT,
                            (CompOperatorVariant::Less, BranchingKind::IfFalse)
                            | (CompOperatorVariant::GreaterOrEquals, BranchingKind::IfTrue) => ISGE,
                        };

                        // Emit code to jump to the provided label if the comparison is false
                        ctx.instructions.ad(
                            &node.origin_location,
                            op,
                            left_access.slot(),
                            right_access.slot() as u16,
                        );
                        ctx.goto(match branching_kind {
                            BranchingKind::IfTrue => if_true_label,
                            BranchingKind::IfFalse => if_false_label,
                        });

                        // Release access to values
                        left_access.release(ctx);
                        right_access.release(ctx);
                    }
                }

                NodeVariant::InstanceOf { expression, .. }
                | NodeVariant::HasTrait { expression, .. } => {
                    // Compile the expression
                    let expression_access = expression.compile_as_access(ctx, None);

                    // Emit the type checking
                    let (reverse_check, target_label) = match branching_kind {
                        BranchingKind::IfTrue => (false, if_true_label),
                        BranchingKind::IfFalse => (true, if_false_label),
                    };
                    match &node.variant {
                        NodeVariant::InstanceOf { expected_type_tag, .. } => emit_type_check(
                            ctx,
                            Some(&node.origin_location),
                            expression_access.slot(),
                            *expected_type_tag,
                            target_label,
                            reverse_check,
                        ),
                        NodeVariant::HasTrait { expected_trait, .. } => emit_trait_check(
                            ctx,
                            Some(&node.origin_location),
                            expression_access.slot(),
                            expected_trait,
                            target_label,
                            reverse_check,
                        ),
                        _ => unreachable!(),
                    };

                    // Release the expression access
                    expression_access.release(ctx);
                }

                // In all other cases, the node is compiled as an access and the value of the latter
                // is tested to branch if required.
                _ => {
                    let result_access = node.compile_as_access(ctx, None);
                    let (op, label) = match branching_kind {
                        BranchingKind::IfTrue => (IST, if_true_label),
                        BranchingKind::IfFalse => (ISF, if_false_label),
                    };
                    ctx.instructions
                        .ad(&node.origin_location, op, 0, result_access.slot() as u16);
                    ctx.goto(label);
                    result_access.release(ctx);
                }
            }
        }

        /// This type is used for internal branching optimization, it represents what kind of
        /// branching the current node should compile to.
        #[derive(Clone, Copy)]
        enum BranchingKind {
            IfTrue,
            IfFalse,
        }
    }

    /// Compile the node as a function body, meaning that the emitted code is going to return the
    /// value of this node to the caller. This function also emits required instructions to close
    /// local up-values for them to be available to children functions. This function is used to
    /// compile composite expressions in an optimized way by having return instructions in every
    /// branch, and use the tail call recursion.
    fn compile_as_function_body(&self, ctx: &mut CompilationContext) {
        match &self.variant {
            // In the case of a function / method call, we can emit a tail call
            NodeVariant::CallExpr { callee, positional_args, named_args } => {
                // Prepare the call by getting working slots
                let call_slots = Self::prepare_function_call(
                    ctx,
                    &self.origin_location,
                    callee,
                    positional_args,
                    named_args,
                );

                // Enclose required bindings
                emit_closing_instruction(ctx);

                // Emit a function tail call
                ctx.instructions.ad(
                    &self.origin_location,
                    CALLT,
                    call_slots.first,
                    call_slots.count() as u16 - 1,
                );

                // Release call slots
                ctx.release_slots(call_slots);
            }

            // In the case of a conditional expression, avoid useless jump and compile each branch
            // as returning.
            NodeVariant::IfExpr { condition, consequence, alternative } => {
                // In a first place, we try to evaluate the condition as a boolean constant. If it
                // succeeds, we only compile the useful branch.
                if let Some(ConstantValue {
                    variant: ConstantValueVariant::Bool(const_cond), ..
                }) = condition.eval_as_constant()
                {
                    if const_cond {
                        consequence.compile_as_function_body(ctx);
                    } else {
                        alternative.compile_as_function_body(ctx);
                    }
                    return;
                }

                // Prepare the alternative label
                let alternative_label = ctx.instructions.new_label();

                // Compile the condition as a branching one
                condition.compile_as_branching(ctx, alternative_label);

                // Emit code to return the consequence value
                consequence.compile_as_function_body(ctx);

                // Emit code to return the alternative
                ctx.instructions.label(alternative_label);
                alternative.compile_as_function_body(ctx);
            }

            // In the case of a block expression, compile its result as return
            NodeVariant::BlockExpr { body, val } => {
                // Compile the block body
                let body_elem_tmp = ctx.get_slot();
                Self::compile_block_body(ctx, body_elem_tmp, body);
                ctx.release_slot(body_elem_tmp);

                // The compile the value as a returning node
                val.compile_as_function_body(ctx);
            }

            // In the case of a `nil` literal, return nothing
            NodeVariant::NilLiteral => {
                ctx.instructions.ad(&self.origin_location, RET0, 0, 1);
            }

            // In all other cases, just get an access to the value and return it
            _ => {
                let value_access = self.compile_as_access(ctx, None);
                emit_closing_instruction(ctx);
                ctx.instructions
                    .ad(&self.origin_location, RET1, value_access.slot(), 2);
                value_access.release(ctx);
            }
        }
    }

    /// Util function to compile a child execution unit. This function initialize the local slot
    /// associated to the child at the provided index with the child identifier as debug name.
    fn compile_child_unit(
        ctx: &mut CompilationContext,
        result_slot: u8,
        origin_location: &SourceSection,
        child_index: usize,
    ) {
        // Get the execution unit corresponding to the provided child index
        let child_unit = &ctx.current_unit().children_units[child_index];

        // Compile the unit if it hasn't already been
        if !ctx.compiled_units.contains_key(child_unit) {
            child_unit.internal_compile(ctx);
            ctx.compiled_units
                .insert(child_unit, ctx.unit_data.constants.get_child());
        }

        // Finally, emit instruction to set place the functional value in the local slot
        let child_cst = ctx.compiled_units[child_unit];
        ctx.instructions
            .ad(origin_location, FNEW, result_slot, child_cst);
    }

    /// Util function used to compile a collection of nodes into a table value.
    fn compile_table(
        ctx: &mut CompilationContext,
        result_slot: u8,
        origin_location: &SourceSection,
        array_part_nodes: &[Node],
        hash_part_nodes: &[(Identifier, Node)],
    ) {
        // Create the constant array part
        let mut array_constant_elems = Vec::new();
        let mut array_remains = Vec::new();
        for (i, array_elem) in array_part_nodes.iter().enumerate() {
            if let Some(array_elem_table_constant) = array_elem
                .eval_as_constant()
                .and_then(|c| c.to_table_constant_element())
            {
                array_constant_elems.push(array_elem_table_constant);
            } else {
                array_constant_elems.push(TableConstantElement::Nil);
                array_remains.push((i, array_elem));
            }
        }

        // Create the constant hash part
        let mut hash_constant_elems = Vec::new();
        let mut hash_remains = Vec::new();
        for (name, hash_elem) in hash_part_nodes {
            if let Some(hash_elem_table_constant) = hash_elem
                .eval_as_constant()
                .and_then(|c| c.to_table_constant_element())
            {
                hash_constant_elems.push((
                    TableConstantElement::String(name.text.clone()),
                    hash_elem_table_constant,
                ));
            } else {
                hash_remains.push((name, hash_elem));
            }
        }

        // Emit instruction to create a new table or copy the constant one if the table has constant
        // parts.
        if !array_constant_elems.is_empty() || !hash_constant_elems.is_empty() {
            let table_cst =
                ctx.unit_data
                    .constants
                    .get_from_complex_constant(ComplexConstant::Table {
                        array_part: array_constant_elems,
                        hash_part: hash_constant_elems,
                    });
            ctx.instructions
                .ad(origin_location, TDUP, result_slot, table_cst);
        } else {
            emit_new_table(
                ctx,
                origin_location,
                result_slot,
                array_part_nodes.len() as u16,
                hash_part_nodes.len() as u32,
            );
        }

        // Finally place values that cannot be represented with table constants in the table
        for (i, array_elem) in array_remains {
            let elem_access = array_elem.compile_as_access(ctx, None);
            emit_table_index_write(
                ctx,
                Some(origin_location),
                elem_access.slot(),
                result_slot,
                i + 1,
            );
            elem_access.release(ctx);
        }
        for (name, hash_elem) in hash_remains {
            let elem_access = hash_elem.compile_as_access(ctx, None);
            emit_table_member_write(
                ctx,
                Some(origin_location),
                elem_access.slot(),
                result_slot,
                &name.text,
            );
            elem_access.release(ctx);
        }
    }

    /// Util function to prepare a function call and then return the slot range in which the
    /// function and arguments are placed.
    fn prepare_function_call(
        ctx: &mut CompilationContext,
        origin_location: &SourceSection,
        callee: &Node,
        positional_args: &[Node],
        named_args: &[(Identifier, Node)],
    ) -> SlotRange {
        // Reserve slots for the call
        let call_slots = ctx.reserve_contiguous_slots(positional_args.len() + 3);
        let named_args_slot = call_slots.first + 2;

        // Evaluate the callee and place it in the first of the call slots
        callee.compile_as_value(ctx, call_slots.first);

        // Compile named arguments to a table (or nil if there are no named arguments)
        if named_args.is_empty() {
            ctx.instructions
                .ad(origin_location, KPRI, named_args_slot, PRIM_NIL);
        } else {
            Self::compile_table(ctx, named_args_slot, origin_location, &Vec::new(), named_args);
        }

        // Place positional arguments in the required slots
        for (i, positional_arg) in positional_args.iter().enumerate() {
            positional_arg.compile_as_value(ctx, named_args_slot + 1 + i as u8);
        }

        // Finally return slots used for the call
        call_slots
    }

    /// Util function to compile the body of a block expression.
    fn compile_block_body(ctx: &mut CompilationContext, working_slot: u8, body: &[Node]) {
        // Get the unit value to compare it to element result
        let unit_tmp = ctx.get_slot();
        emit_global_read(ctx, None, unit_tmp, G_UNIT);

        // Compile the body of the block
        for body_elem in body {
            // Compile the element
            let elem_access = body_elem.compile_as_access(ctx, Some(working_slot));

            // Try to statically determine whether the body element is unit
            match body_elem.expr_type() {
                Some(t) if t == &unit::TYPE => elem_access.release(ctx),
                Some(_) => {
                    ctx.diagnostics.add(Diagnostic::error_from_template::<&str>(
                        &body_elem.origin_location,
                        &NOT_UNIT_BLOCK_ELEM,
                        &[],
                    ));
                    elem_access.release(ctx)
                }
                None => {
                    // Emit code to ensure the expression result is unit
                    let next_label = ctx.instructions.new_label();
                    ctx.instructions.ad(
                        &body_elem.origin_location,
                        ISEQV,
                        elem_access.slot(),
                        unit_tmp as u16,
                    );
                    ctx.goto(next_label);
                    emit_runtime_error(
                        ctx,
                        Some(&body_elem.origin_location),
                        &NOT_UNIT_BLOCK_ELEM,
                        &[],
                    );

                    // Release resources
                    elem_access.release(ctx);
                    ctx.instructions.label(next_label);
                }
            }
        }

        // Release the slot when "unit" is stored
        ctx.release_slot(unit_tmp);
    }
}

impl ConstantValue {
    /// Try to compile the constant value by emitting required instructions to set the `result_slot`
    /// to the runtime value represented by the constant. Return whether the value has been
    /// compiled. For now, only integers lower than [`i32::MAX`] are handled (see
    /// https://github.com/HugoGGuerrier/lkqlua_jit/issues/3).
    fn try_to_compile(&self, ctx: &mut CompilationContext, result_slot: u8) -> bool {
        match &self.variant {
            ConstantValueVariant::Nil => {
                ctx.instructions
                    .ad(&self.origin_location, KPRI, result_slot, PRIM_NIL);
                true
            }
            ConstantValueVariant::Null => {
                emit_global_read(ctx, Some(&self.origin_location), result_slot, G_NULL);
                true
            }
            ConstantValueVariant::Unit => {
                emit_global_read(ctx, Some(&self.origin_location), result_slot, G_UNIT);
                true
            }
            ConstantValueVariant::Bool(value) => {
                ctx.instructions.ad(
                    &self.origin_location,
                    KPRI,
                    result_slot,
                    if *value { PRIM_TRUE } else { PRIM_FALSE },
                );
                true
            }
            ConstantValueVariant::Int(value) => {
                let value_le_bytes = value.to_signed_bytes_le();

                // If the value is in the i16 bounds, we can emit a simple immediate loading
                // instruction.
                if value <= &BigInt::from(i16::MAX) && value >= &BigInt::from(i16::MIN) {
                    let mut le_bytes = [if value < &BigInt::ZERO { 0xFF_u8 } else { 0_u8 }; 2];
                    value_le_bytes
                        .iter()
                        .enumerate()
                        .for_each(|(i, b)| le_bytes[i] = *b);
                    ctx.instructions.ad(
                        &self.origin_location,
                        KSHORT,
                        result_slot,
                        u16::from_le_bytes(le_bytes),
                    );
                }
                // Else, we have to create a new numeric constant and load it
                else if let Some(numeric_constant) = self.to_numeric_constant() {
                    let value_cst = ctx
                        .unit_data
                        .constants
                        .get_from_numeric_constant(numeric_constant);
                    ctx.instructions
                        .ad(&self.origin_location, KNUM, result_slot, value_cst);
                }
                // Else, we have to handle the number as a big integer
                else {
                    panic!("Big integers aren't handled for now");
                }

                true
            }
            ConstantValueVariant::String(value) => {
                let value_cst = ctx.unit_data.constants.get_from_string(value);
                ctx.instructions
                    .ad(&self.origin_location, KSTR, result_slot, value_cst);
                true
            }
            ConstantValueVariant::Pattern(regex) => {
                // Create a new table, representing the pattern value
                emit_new_table(ctx, &self.origin_location, result_slot, 0, 2);
                emit_set_metatable(
                    ctx,
                    Some(&self.origin_location),
                    result_slot,
                    &pattern::IMPLEMENTATION,
                );

                // Create a vector with all bytes of the regex pointer
                let regex_ptr = Box::into_raw(Box::new(regex.clone()));
                let regex_addr = regex_ptr.addr();
                let mut bytes = Vec::new();
                for i in 0..size_of_val(&regex_addr) {
                    bytes.push((regex_addr >> (i * 8) & 0xFF) as u8);
                }

                // Create a integer table, each element being a byte from the regex pointer
                let ptr_table_cst =
                    ctx.unit_data
                        .constants
                        .get_from_complex_constant(ComplexConstant::Table {
                            array_part: bytes
                                .into_iter()
                                .map(|b| TableConstantElement::Integer(b as i32))
                                .collect(),
                            hash_part: vec![],
                        });

                // Load the pointer table and place it in the result
                let ptr_table_tmp = ctx.get_slot();
                ctx.instructions
                    .ad(&self.origin_location, TDUP, ptr_table_tmp, ptr_table_cst);
                emit_table_member_write(
                    ctx,
                    Some(&self.origin_location),
                    ptr_table_tmp,
                    result_slot,
                    pattern::NATIVE_HANDLE_TABLE_FIELD,
                );
                ctx.release_slot(ptr_table_tmp);

                // Then return the success
                true
            }

            // All other constant values are handled by the "standard" compilation function
            _ => false,
        }
    }
}

// ----- Compilation helpers -----

/// Helper function to emit an iteration on an iterable value provided in a slot.
fn emit_iteration<F>(
    ctx: &mut CompilationContext,
    origin_location: &SourceSection,
    iterable_slot: u8,
    next_label: Label,
    body_provider: F,
) where
    F: Fn(&mut CompilationContext, u8),
{
    // Start by allocating two slots to work with
    let iterator_tmp = ctx.get_slot();
    let variant_tmp = ctx.get_slot();

    // Create a label to flag the loop start
    let loop_start = ctx.instructions.new_label();

    // Get the iterator for the provided iterable value
    emit_table_member_read(ctx, Some(origin_location), iterator_tmp, iterable_slot, ITERATOR_FIELD);

    // Declare the loop
    ctx.instructions.label(loop_start);
    ctx.r#loop(next_label);

    // Then make the loop variant progress
    ctx.instructions
        .ad(origin_location, MOV, variant_tmp, iterator_tmp as u16);
    ctx.instructions
        .abc(origin_location, CALL, variant_tmp, 2, 1);

    // Check that the loop is not ended
    ctx.instructions
        .ad(origin_location, ISEQP, variant_tmp, PRIM_NIL);
    ctx.goto(next_label);

    // Then, emit the loop body
    body_provider(ctx, variant_tmp);

    // Finally, emit the instruction that loops back
    ctx.goto(loop_start);

    // Release temporary slots
    ctx.release_slot(iterator_tmp);
    ctx.release_slot(variant_tmp);
}

/// Emit required instructions to raise a runtime error during the program execution. For now this
/// function call the `error` Lua built-in with a simple text message.
fn emit_runtime_error(
    ctx: &mut CompilationContext,
    maybe_error_location: Option<&SourceSection>,
    error_template: &ErrorTemplate,
    message_args: &[ErrorInstanceArg],
) {
    // Create the runtime error instance object
    let runtime_error_instance = ErrorInstance::new(error_template.id, Vec::from(message_args));

    // Add constants in the current repository
    let message_cst = ctx
        .unit_data
        .constants
        .get_from_string(&runtime_error_instance.to_json());

    // Reserve temporary slots, fill them and call the function
    let call_slots = ctx.reserve_contiguous_slots(3);
    emit_global_read(ctx, maybe_error_location, call_slots.first, "error");
    ctx.instructions
        .ad_maybe_loc(maybe_error_location, KSTR, call_slots.last, message_cst);
    ctx.instructions
        .abc_maybe_loc(maybe_error_location, CALL, call_slots.first, 1, 2);

    // Free slots allocated for the call
    ctx.release_slots(call_slots);
}

/// Util function to get a table element by its index.
fn emit_table_index_read(
    ctx: &mut CompilationContext,
    origin_location: Option<&SourceSection>,
    result_slot: u8,
    table_slot: u8,
    index: usize,
) {
    _access_table_index(ctx, origin_location, result_slot, table_slot, index, TGETB, TGETV);
}

/// Util function to set a table element by its index.
fn emit_table_index_write(
    ctx: &mut CompilationContext,
    origin_location: Option<&SourceSection>,
    source_slot: u8,
    table_slot: u8,
    index: usize,
) {
    _access_table_index(ctx, origin_location, source_slot, table_slot, index, TSETB, TSETV);
}

/// Internal function to factorize table index accesses. Do not use directly.
fn _access_table_index(
    ctx: &mut CompilationContext,
    origin_location: Option<&SourceSection>,
    working_slot: u8,
    table_slot: u8,
    index: usize,
    immediate_access_op: u8,
    slot_access_op: u8,
) {
    if index <= u8::MAX as usize {
        ctx.instructions.abc_maybe_loc(
            origin_location,
            immediate_access_op,
            working_slot,
            table_slot,
            index as u8,
        );
    } else if index <= i32::MAX as usize {
        let index_tmp = ctx.get_slot();
        let index_cst = ctx.unit_data.constants.get_from_int(index as i32);
        ctx.instructions
            .ad_maybe_loc(origin_location, KNUM, index_tmp, index_cst);
        ctx.instructions.abc_maybe_loc(
            origin_location,
            slot_access_op,
            working_slot,
            table_slot,
            index_tmp,
        );
        ctx.release_slot(index_tmp);
    } else {
        panic!("Big integers aren't handled for now")
    }
}

/// Util function to load a table member (designated by a string constant). This function is used to
/// factorize [`TGETS`] emission and optimization.
fn emit_table_member_read(
    ctx: &mut CompilationContext,
    maybe_origin_location: Option<&SourceSection>,
    result_slot: u8,
    table_slot: u8,
    member_name: &str,
) {
    _access_table_field(
        ctx,
        maybe_origin_location,
        result_slot,
        table_slot,
        member_name,
        TGETS,
        TGETV,
    );
}

/// Util function to set a table member (designated by a string constant). This function is used to
/// factorize [`TSETS`] emission and optimization.
fn emit_table_member_write(
    ctx: &mut CompilationContext,
    maybe_origin_location: Option<&SourceSection>,
    source_slot: u8,
    table_slot: u8,
    member_name: &str,
) {
    _access_table_field(
        ctx,
        maybe_origin_location,
        source_slot,
        table_slot,
        member_name,
        TSETS,
        TSETV,
    );
}

/// Internal function to factorize table field accesses. Do not use directly.
fn _access_table_field(
    ctx: &mut CompilationContext,
    maybe_origin_location: Option<&SourceSection>,
    working_slot: u8,
    table_slot: u8,
    member_name: &str,
    immediate_access_op: u8,
    slot_access_op: u8,
) {
    let member_name_cst = ctx.unit_data.constants.get_from_string(member_name);
    if member_name_cst <= u8::MAX as u16 {
        ctx.instructions.abc_maybe_loc(
            maybe_origin_location,
            immediate_access_op,
            working_slot,
            table_slot,
            member_name_cst as u8,
        );
    } else {
        let field_tmp = ctx.get_slot();
        ctx.instructions
            .ad_maybe_loc(maybe_origin_location, KSTR, field_tmp, member_name_cst);
        ctx.instructions.abc_maybe_loc(
            maybe_origin_location,
            slot_access_op,
            working_slot,
            table_slot,
            field_tmp,
        );
        ctx.release_slot(field_tmp);
    }
}

/// Util function used to generate an instruction to create a new table and store it in the provided
/// slot.
fn emit_new_table(
    ctx: &mut CompilationContext,
    origin_location: &SourceSection,
    result_slot: u8,
    array_size: u16,
    hash_size: u32,
) {
    // Ensure the required array size is lower than 2^11
    assert!(array_size <= 2 ^ 11, "Maximum \"array_size\" exceeded: {array_size}");

    // Then get the real hash size
    let real_hash_size = (hash_size as f64).log2().ceil() as u16;

    // Compute the "D" operand for the new instruction
    let d = (real_hash_size << 11) | array_size;

    // Then emit the instruction
    ctx.instructions.ad(origin_location, TNEW, result_slot, d);
}

/// Util function used to generate a global table reading.
fn emit_global_read(
    ctx: &mut CompilationContext,
    maybe_origin_location: Option<&SourceSection>,
    result_slot: u8,
    global_name: &str,
) {
    let global_name_cst = ctx.unit_data.constants.get_from_string(global_name);
    ctx.instructions
        .ad_maybe_loc(maybe_origin_location, GGET, result_slot, global_name_cst);
}

/// Emit instructions to set the meta-table of the type designated by the provided name as the one
/// of the table at the provided slot.
fn emit_set_metatable(
    ctx: &mut CompilationContext,
    maybe_origin_location: Option<&SourceSection>,
    table_slot: u8,
    type_implementation: &TypeImplementation,
) {
    // Get slots for the call
    let call_slots = ctx.reserve_contiguous_slots(4);

    // Get the "setmetatable", fill arguments and make a call
    emit_global_read(ctx, maybe_origin_location, call_slots.first, "setmetatable");
    ctx.instructions.ad_maybe_loc(
        maybe_origin_location,
        MOV,
        call_slots.last - 1,
        table_slot as u16,
    );
    emit_global_read(
        ctx,
        maybe_origin_location,
        call_slots.last,
        &type_implementation.global_field_name(),
    );
    ctx.instructions
        .abc_maybe_loc(maybe_origin_location, CALL, call_slots.first, 1, 3);

    // Release call slot
    ctx.release_slots(call_slots);
}

/// Emit code that checks whether the value at `value_slot` is an instance of the `checked_type`. If
/// so, jumps to the `target_label`.
///
/// If `reverse` is `true`, the checking logic is reversed and the emitted code will go to
/// `target_label` if the value is NOT an instance of `checked_type`.
fn emit_type_check(
    ctx: &mut CompilationContext,
    maybe_origin_location: Option<&SourceSection>,
    value_slot: u8,
    checked_type_tag: i32,
    target_label: Label,
    reverse_check: bool,
) {
    // First get the type tag of the actual value
    let working_tmp = ctx.get_slot();
    emit_table_member_read(ctx, maybe_origin_location, working_tmp, value_slot, TYPE_TAGS_FIELD);

    // Then get if the tags table contains the checked type
    emit_table_index_read(
        ctx,
        maybe_origin_location,
        working_tmp,
        working_tmp,
        checked_type_tag as usize,
    );
    ctx.instructions.ad_maybe_loc(
        maybe_origin_location,
        if reverse_check { ISF } else { IST },
        0,
        working_tmp as u16,
    );
    ctx.release_slot(working_tmp);
    ctx.goto(target_label);
}

/// Emit code that checks whether the value at `value_slot` implements the `checked_trait`. If so,
/// jumps to the `target_label`.
///
/// If `reverse` is `true`, the checking logic is reversed and the emitted code will go to
/// `target_label` if the value is NOT implementing the `checked_trait`.
fn emit_trait_check(
    ctx: &mut CompilationContext,
    maybe_origin_location: Option<&SourceSection>,
    value_slot: u8,
    checked_trait: &BuiltinTrait,
    target_label: Label,
    reverse_check: bool,
) {
    // First get whether the value has the required trait
    let working_tmp = ctx.get_slot();
    emit_table_member_read(
        ctx,
        maybe_origin_location,
        working_tmp,
        value_slot,
        &checked_trait.runtime_field(),
    );

    // Then emit the code to branch
    ctx.instructions.ad_maybe_loc(
        maybe_origin_location,
        if reverse_check { ISF } else { IST },
        0,
        working_tmp as u16,
    );
    ctx.release_slot(working_tmp);
    ctx.goto(target_label);
}

/// Emit, if required, the instruction to close local values in the current frame.
fn emit_closing_instruction(ctx: &mut CompilationContext) {
    if let Some(close_from) = ctx
        .get_closed_values()
        .keys()
        .map(|id| ctx.get_local_slot(*id))
        .min()
    {
        ctx.instructions.ad_no_loc(UCLO, close_from, JUMP_BIASING);
    }
}

/// Emit required instructions to check if the divider in the `divider_slot` is zero.
fn emit_div_by_zero_check(
    ctx: &mut CompilationContext,
    maybe_origin_location: Option<&SourceSection>,
    divider_slot: u8,
) {
    let next_label = ctx.instructions.new_label();
    let zero_cst = ctx.unit_data.constants.get_from_int(0);
    ctx.instructions
        .ad_maybe_loc(maybe_origin_location, ISNEN, divider_slot, zero_cst);
    ctx.goto(next_label);
    emit_runtime_error(ctx, maybe_origin_location, &DIV_BY_ZERO, &[]);
    ctx.instructions.label(next_label);
}

/// Emit instructions to preform an integer part fetching from the provided `working_slot`. The
/// result is also placed in this `working_slot`.
fn emit_int_part_fetching(
    ctx: &mut CompilationContext,
    maybe_origin_location: Option<&SourceSection>,
    working_slot: u8,
) {
    // Reserve calling slots
    let call_slots = ctx.reserve_contiguous_slots(3);

    // Load the "math" module
    emit_global_read(ctx, maybe_origin_location, call_slots.first, "math");

    // Then load the rounding function according to the valid to process
    let negative_label = ctx.instructions.new_label();
    let next_label = ctx.instructions.new_label();
    let z_cst = ctx.unit_data.constants.get_from_int(0);
    ctx.instructions
        .ad_maybe_loc(maybe_origin_location, KNUM, call_slots.last, z_cst);
    ctx.instructions.ad_maybe_loc(
        maybe_origin_location,
        ISLT,
        working_slot,
        call_slots.last as u16,
    );
    ctx.goto(negative_label);
    emit_table_member_read(ctx, maybe_origin_location, call_slots.first, call_slots.first, "floor");
    ctx.goto(next_label);
    ctx.instructions.label(negative_label);
    emit_table_member_read(ctx, maybe_origin_location, call_slots.first, call_slots.first, "ceil");
    ctx.instructions.label(next_label);

    // Move the value to round
    ctx.instructions
        .ad_maybe_loc(maybe_origin_location, MOV, call_slots.last, working_slot as u16);

    // Do the call
    ctx.instructions
        .abc_maybe_loc(maybe_origin_location, CALL, call_slots.first, 1, 2);

    // Finally move the result in the result slot
    ctx.instructions.ad_maybe_loc(
        maybe_origin_location,
        MOV,
        working_slot,
        call_slots.first as u16,
    );

    // Release calling slots
    ctx.release_slots(call_slots);
}

// ----- Compilation support -----

/// This type represents an access to an already reserved slot, it is used to discriminate an owned
/// access (the caller must release the slot) and a borrowed one (the caller isn't responsible of
/// freeing it).
enum ValueAccess {
    OwnedTmp(u8),
    BorrowedTmp(u8),
}

impl ValueAccess {
    fn slot(&self) -> u8 {
        match self {
            ValueAccess::OwnedTmp(s) | ValueAccess::BorrowedTmp(s) => *s,
        }
    }

    fn release(self, ctx: &mut CompilationContext) {
        match self {
            ValueAccess::OwnedTmp(s) => ctx.release_slot(s),
            ValueAccess::BorrowedTmp(_) => (),
        }
    }
}

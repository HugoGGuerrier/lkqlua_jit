//! # Source lowering pass
//!
//! This module is the base of the source lowering process. Its purpose is to hold all common logics
//! used by source lowering passes.

use crate::{
    ExecutionContext,
    builtins::{
        traits::BuiltinTrait,
        types::{BuiltinType, TYPE_NAME_FIELD},
    },
    diagnostics::{Diagnostic, DiagnosticCollector},
    errors::{ErrorTemplate, MISSING_TRAIT, WRONG_PARAM_TYPE, WRONG_TYPE},
    intermediate_tree::{CompOperator, CompOperatorVariant, Identifier, Node, NodeVariant},
    passes::scoping::{BindingData, LocalId, ScopeRc},
    sources::{SourceId, SourceSection},
};
use std::{
    collections::{HashMap, HashSet, VecDeque},
    fmt::Display,
    hash::Hash,
    rc::Weak,
};

pub mod lkql;

/// Context that holds information during a lowering pass.
struct LoweringContext<'a: 'b, 'b, T: Display + Eq + Hash + Clone> {
    /// The list of diagnostics emitted during the lowering.
    diagnostics: &'a mut DiagnosticCollector,

    /// Execution context the lowering takes place in.
    execution_context: &'a ExecutionContext<'b>,

    /// The source that is currently being lowered.
    lowered_source: SourceId,

    /// Map each execution unit declaration node to the its index in its parent children unit array.
    child_index_map: HashMap<T, u16>,

    /// Symbols that are available as globals during the runtime.
    globals: &'a HashSet<String>,

    /// Locals values associated to their initialization state.
    locals: HashMap<LocalId, bool>,

    /// Current scope we're working in.
    current_scope: ScopeRc<T>,

    /// Counter of anonymous functions, used to name them.
    anonymous_function_counter: usize,

    /// Counter of created temporary values.
    tmp_counter: usize,
}

impl<'a: 'b, 'b, T: Display + Eq + Hash + Clone> LoweringContext<'a, 'b, T> {
    pub fn new(
        diagnostics: &'a mut DiagnosticCollector,
        execution_context: &'a ExecutionContext,
        lowered_source: SourceId,
        globals: &'a HashSet<String>,
        scope: ScopeRc<T>,
    ) -> Self {
        Self {
            diagnostics,
            execution_context,
            lowered_source,
            child_index_map: HashMap::new(),
            globals,
            locals: HashMap::new(),
            current_scope: scope,
            anonymous_function_counter: 0,
            tmp_counter: 0,
        }
    }

    /// Get the next available lambda name, incrementing the counter.
    fn next_anonymous_name(&mut self) -> String {
        let res = format!("#anonymous_{}", self.anonymous_function_counter);
        self.anonymous_function_counter += 1;
        res
    }

    /// Get a fresh temporary value identifier.
    fn new_tmp_id(&mut self) -> usize {
        let res = self.tmp_counter;
        self.tmp_counter += 1;
        res
    }

    /// Enter the scope designated by the provided `opener`. This function assumes that the provided
    /// `opener` opens a new scope child to the current one.
    fn enter_scope(&mut self, opener: &T) {
        let child_scope = self.current_scope.borrow().get_child(opener);
        self.current_scope = child_scope;
    }

    /// Exit the current scope, restoring its parent.
    fn exit_scope(&mut self) {
        let parent_scope = self
            .current_scope
            .borrow()
            .parent
            .as_ref()
            .unwrap()
            .upgrade()
            .unwrap();
        self.current_scope = parent_scope;
    }

    /// Get all binding data associated to the provided `name`. The resulting vector is going from
    /// the nearest reference to the farthest. It may be empty if the name isn't associated to any
    /// binding.
    fn get_bindings(&self, name: &str) -> VecDeque<BindingData> {
        // Create the result and initialize the iteration
        let mut res = VecDeque::new();
        let mut maybe_scope = Some(self.current_scope.clone());

        // Go though all scopes and collect bindings
        while let Some(current_scope) = maybe_scope.clone() {
            // Get the binding inside the current scope if there is one
            if let Some(binding_data) = current_scope.borrow().get_binding(name) {
                res.push_back(binding_data.clone());
            }

            // Go to the parent frame
            maybe_scope = current_scope
                .borrow()
                .parent
                .as_ref()
                .and_then(Weak::upgrade)
        }

        // Finally, return the result
        res
    }

    /// Get the binding data associated to the provided binding name, going recursively through
    /// parent scopes.
    fn get_binding(&self, name: &str) -> Option<BindingData> {
        self.get_bindings(name).pop_front()
    }

    /// Get the local identifier associated to the provided binding name, assuming this name exists
    /// in scopes.
    fn get_binding_id(&self, name: &str) -> LocalId {
        self.get_binding(name).unwrap().id
    }

    /// Flag the local value as initialized.
    fn init_local(&mut self, id: LocalId) {
        if let Some(is_init) = self.locals.get_mut(&id) {
            *is_init = true;
        }
    }
}

// ----- Lowering helpers -----

impl Node {
    /// Wrap the current node using the provided wrapper creation function, propagating all
    /// information in the current node to the wrapper.
    fn with_wrapper<F>(self, create_wrapper: F) -> Result<Self, Diagnostic>
    where
        F: FnOnce(Self) -> Result<NodeVariant, Diagnostic>,
    {
        Ok(n(self.origin_location, create_wrapper(self)?))
    }

    /// Wrap the node in a type requirement one.
    fn with_type_requirement<T: Display + Eq + Hash + Clone>(
        self,
        ctx: &mut LoweringContext<T>,
        required_type: &'static BuiltinType,
    ) -> Self {
        let l = self.origin_location;
        type_requirement_helper(
            ctx,
            self,
            |r| NodeVariant::InstanceOf { expression: r, expected_type_tag: required_type.tag },
            &WRONG_TYPE,
            |actual| {
                vec![
                    n(l, NodeVariant::StringLiteral(String::from(required_type.display_name()))),
                    actual,
                ]
            },
        )
    }

    fn with_param_type_requirement<T: Display + Eq + Hash + Clone>(
        self,
        ctx: &mut LoweringContext<T>,
        required_type: &'static BuiltinType,
        param_name: &str,
    ) -> Self {
        let l = self.origin_location;
        type_requirement_helper(
            ctx,
            self,
            |r| NodeVariant::InstanceOf { expression: r, expected_type_tag: required_type.tag },
            &WRONG_PARAM_TYPE,
            |actual| {
                vec![
                    n(l, NodeVariant::StringLiteral(String::from(required_type.display_name()))),
                    n(l, NodeVariant::StringLiteral(String::from(param_name))),
                    actual,
                ]
            },
        )
    }

    /// Wrap the node in a trait requirement one.
    fn with_trait_requirement<T: Display + Eq + Hash + Clone>(
        self,
        ctx: &mut LoweringContext<T>,
        required_trait: &'static BuiltinTrait,
    ) -> Self {
        let l = self.origin_location;
        type_requirement_helper(
            ctx,
            self,
            |r| NodeVariant::HasTrait { expression: r, expected_trait: required_trait },
            &MISSING_TRAIT,
            |actual| {
                vec![
                    n(l, NodeVariant::StringLiteral(String::from(required_trait.name))),
                    actual,
                ]
            },
        )
    }

    /// Wrap this node in another to introduce a new named value in its environment.
    fn with_let(self, id: usize, value: Self) -> Self {
        self.with_wrapper(|n| {
            Ok(NodeVariant::Let { id, value: Box::new(value), r#in: Box::new(n) })
        })
        .unwrap()
    }

    /// Wrap the node inside an equality check dispatching the execution according to the result.
    fn with_equality_check(
        self,
        comparing_to: NodeVariant,
        consequence: Self,
        alternative: Self,
    ) -> Node {
        n(
            self.origin_location,
            NodeVariant::IfExpr {
                condition: bn(
                    self.origin_location,
                    NodeVariant::CompBinOp {
                        operator: CompOperator {
                            origin_location: self.origin_location,
                            variant: CompOperatorVariant::Equals,
                        },
                        right: bn(self.origin_location, comparing_to),
                        left: Box::new(self),
                    },
                ),
                consequence: Box::new(consequence),
                alternative: Box::new(alternative),
            },
        )
    }

    /// Wrap the provided node in a call to method named `method_name` on the value represented by
    /// this node with provided arguments.
    fn with_method_call<T: Display + Eq + Hash + Clone>(
        self,
        ctx: &mut LoweringContext<T>,
        method_name: &str,
        mut positional_args: Vec<Node>,
    ) -> Self {
        // Get the location of the node
        let l = self.origin_location;

        // Create or get temporary valid id and reference for the dispatching parameter
        let (dispatching_arg_id, dispatching_arg_ref) = match &self.variant {
            NodeVariant::ReadLetBinding(id) => (*id, self.clone()),
            _ => {
                let id = ctx.new_tmp_id();
                (id, n(l, NodeVariant::ReadLetBinding(id)))
            }
        };

        // Create the method calling node
        positional_args.insert(0, dispatching_arg_ref.clone());
        let res = n(
            l,
            NodeVariant::CallExpr {
                callee: bn(
                    l,
                    NodeVariant::DottedExpr {
                        prefix: Box::new(dispatching_arg_ref),
                        suffix: id_str(l, method_name),
                    },
                ),
                positional_args,
                named_args: vec![],
            },
        );

        // If required, wraps the result node in a let-in one
        if matches!(&self.variant, NodeVariant::ReadLetBinding(_)) {
            res
        } else {
            res.with_let(dispatching_arg_id, self)
        }
    }
}

/// Util function to emit a type checking node that raise an error in case of failure.
fn type_requirement_helper<
    T: Display + Eq + Hash + Clone,
    F: Fn(Box<Node>) -> NodeVariant,
    G: FnOnce(Node) -> Vec<Node>,
>(
    ctx: &mut LoweringContext<T>,
    node: Node,
    condition_creator: F,
    error_template: &'static ErrorTemplate,
    error_args_creator: G,
) -> Node {
    // Create working variables
    let l = node.origin_location;
    let checked_value_id = ctx.new_tmp_id();
    let checked_value_ref = bn(l, NodeVariant::ReadLetBinding(checked_value_id));

    // Create the list of error template arguments
    let message_args = error_args_creator(n(
        l,
        NodeVariant::DottedExpr {
            prefix: checked_value_ref.clone(),
            suffix: id_str(l, TYPE_NAME_FIELD),
        },
    ));

    // Create the node that check whether the value has the require trait
    let check_trait = bn(
        l,
        NodeVariant::IfExpr {
            condition: bn(l, condition_creator(checked_value_ref.clone())),
            consequence: checked_value_ref,
            alternative: bn(l, NodeVariant::RuntimeError { error_template, message_args }),
        },
    );

    // Then return the node that ensure the value has the required trait
    check_trait.with_let(checked_value_id, node)
}

/// Shortcut function to create an identifier from a string.
fn id_str(origin_location: SourceSection, text: &str) -> Identifier {
    Identifier::new(origin_location, String::from(text))
}

/// Shortcut function to create a new intermediate node.
fn n(origin_location: SourceSection, variant: NodeVariant) -> Node {
    Node::new(origin_location, variant)
}

/// Shortcut function to create a new intermediate node wrapped in a [`Box`].
fn bn(origin_location: SourceSection, variant: NodeVariant) -> Box<Node> {
    Box::new(n(origin_location, variant))
}

/// Unescape the provided string.
fn unescape_string(string: &str) -> String {
    string
        .replace("\\n", "\n")
        .replace("\\n", "\n")
        .replace("\\r", "\r")
        .replace("\\t", "\t")
        .replace("\\\"", "\"")
        .replace("\\'", "'")
        .replace("\\\\", "\\")
}

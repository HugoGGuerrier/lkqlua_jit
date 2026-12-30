//! # Intermediate tree module
//!
//! This module contains all required types and functions to generate an abstract tree representing
//! an intermediate step between parsing trees and their bytecode representations. Such a tree
//! represents the semantics of a program in an arborescent way while being low enough to easily
//! compile to LuaJIT bytecode.

use crate::{
    builtins::traits::BuiltinTrait, errors::ErrorTemplate, passes::scoping::LocalId,
    sources::SourceSection,
};
use regex::Regex;
use std::{
    collections::BTreeMap,
    fmt::{Debug, Display},
    hash::Hash,
};

const INDENT_STR: &str = "|  ";
const EMPTY_STR: &str = "[EMPTY]";

/// This type represents an intermediate execution unit. This is a part of code that can be executed
/// such as functions or modules. This type is used to map parsing structures to the
/// [`crate::bytecode::Prototype`] concept.
#[derive(Debug)]
pub struct ExecutionUnit {
    /// Source location that was used to create this function object.
    pub origin_location: SourceSection,

    /// Name of the execution unit.
    pub name: String,

    /// All locals in this execution unit, each one being defined by its identifier and related to
    /// its original name.
    pub locals: BTreeMap<LocalId, Identifier>,

    /// List of children execution units.
    pub children_units: Vec<ExecutionUnit>,

    /// Variant part, containing specific data.
    pub variant: ExecutionUnitVariant,
}

#[derive(Debug)]
pub enum ExecutionUnitVariant {
    /// This variant represents an LKQL module. This execution unit perform all semantics of its
    /// elements and return a table associating each symbol of the module to its value.
    Module {
        /// All top-level values that this module is exporting.
        exports: Vec<LocalId>,

        /// All elements of the module (declarations and expressions).
        elements: Vec<Node>,
    },

    /// This variant represents a function callable by the user directly in the language. This
    /// callable value implies some runtime checks and a specific calling convention. See
    /// [`Node::compile_as_value`] for more information.
    Function {
        /// Function parameters, each one being optionally associated to a default value.
        params: Vec<(LocalId, Option<Node>)>,

        /// The body of the function, representing its semantics.
        body: Node,
    },

    /// This variant is like [`ExecutionUnitVariant::Function`] but without any additional semantics
    /// than getting called and returning a result. It doesn't perform any runtime checks.
    RawCallable {
        /// Parameters of the execution unit, there is no possibility to provide default value for
        /// them.
        params: Vec<LocalId>,

        /// The body of the callable, result of its execution.
        body: Node,
    },
}

impl Display for ExecutionUnit {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.pretty_print(0))
    }
}

impl PartialEq for ExecutionUnit {
    fn eq(&self, other: &Self) -> bool {
        self.origin_location == other.origin_location && self.name == other.name
    }
}

impl Eq for ExecutionUnit {}

impl Hash for ExecutionUnit {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.origin_location.hash(state);
        self.name.hash(state);
    }
}

impl ExecutionUnit {
    /// Create a new execution unit object.
    pub fn new(
        origin_location: SourceSection,
        name: String,
        locals: BTreeMap<LocalId, Identifier>,
        children_units: Vec<ExecutionUnit>,
        variant: ExecutionUnitVariant,
    ) -> Self {
        Self { origin_location, name, locals, children_units, variant }
    }

    /// Get the textual identifier associated to the provided local identifier.
    pub(crate) fn get_local_identifier(&self, id: LocalId) -> &Identifier {
        self.get_local_identifier_safe(id).unwrap()
    }

    /// Get the textual identifier associated to the provided local identifier.
    pub(crate) fn get_local_identifier_safe(&self, id: LocalId) -> Option<&Identifier> {
        self.locals.get(&id)
    }

    // --- Pretty printing

    fn pretty_print(&self, indent_level: usize) -> String {
        // Get images of the specific children
        let child_level = indent_level + 1;
        let (name, mut pretty_elements) = match &self.variant {
            ExecutionUnitVariant::Module { exports, elements } => (
                format!("Module \"{}\"", self.name),
                vec![
                    (
                        "exports",
                        format!(
                            "{:?}",
                            exports
                                .iter()
                                .map(|id| &self.get_local_identifier(*id).text)
                                .collect::<Vec<_>>()
                        ),
                    ),
                    ("elements", Node::pretty_print_vec(elements, child_level)),
                ],
            ),
            ExecutionUnitVariant::Function { params, body } => (
                format!("Function \"{}\"", self.name),
                vec![
                    (
                        "params",
                        pretty_print_vec_helper(
                            &params
                                .iter()
                                .map(|(id, v)| {
                                    (
                                        format!("\"{}\"", self.get_local_identifier(*id).text),
                                        v.as_ref().map_or(String::from("None"), |n| {
                                            n.pretty_print(child_level + 1)
                                        }),
                                    )
                                })
                                .collect::<Vec<_>>(),
                            child_level,
                        ),
                    ),
                    ("body", body.pretty_print(child_level)),
                ],
            ),
            ExecutionUnitVariant::RawCallable { params, body } => (
                format!("RawCallable \"{}\"", self.name),
                vec![
                    (
                        "params",
                        format!(
                            "{:?}",
                            params
                                .iter()
                                .map(|i| &self.get_local_identifier(*i).text)
                                .collect::<Vec<_>>()
                        ),
                    ),
                    ("body", body.pretty_print(child_level)),
                ],
            ),
        };

        // Insert the image of locals defined in the execution unit
        pretty_elements.insert(
            0,
            (
                "locals",
                format!(
                    "[{}]",
                    self.locals
                        .iter()
                        .map(|(i, n)| format!("{n}: {i}"))
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
            ),
        );

        // Then, append image of children execution units
        pretty_elements.push((
            "children_units",
            pretty_print_vec_helper(
                &self
                    .children_units
                    .iter()
                    .enumerate()
                    .map(|(i, c)| (i.to_string(), c.pretty_print(child_level + 1)))
                    .collect::<Vec<_>>(),
                child_level,
            ),
        ));

        // Finally pretty print all elements of the execution unit
        pretty_print_node_helper(&(&name, &pretty_elements), indent_level)
    }
}

/// This structure represents a node of the intermediate tree. The structure of the tree is made to
/// easily represents the program semantics while being convenient to analyze and compile to LuaJIT
/// bytecode.
#[derive(Debug, Clone)]
pub struct Node {
    pub origin_location: SourceSection,
    pub variant: NodeVariant,
}

/// This enumeration represents the variant part of an [`Node`].
#[derive(Debug, Clone)]
pub enum NodeVariant {
    // --- Call expressions
    CallExpr {
        callee: Box<Node>,
        positional_args: Vec<Node>,
        named_args: Vec<(Identifier, Node)>,
    },

    // --- Composite expressions
    DottedExpr {
        prefix: Box<Node>,
        suffix: Identifier,
    },
    LengthExpr(Box<Node>),
    IndexExpr {
        indexed_val: Box<Node>,
        index: Box<Node>,
    },
    InClause {
        value: Box<Node>,
        collection: Box<Node>,
    },
    IfExpr {
        condition: Box<Node>,
        consequence: Box<Node>,
        alternative: Box<Node>,
    },
    BlockExpr {
        body: Vec<Node>,
        val: Box<Node>,
    },

    // --- Binary operations
    ArithBinOp {
        left: Box<Node>,
        operator: ArithOperator,
        right: Box<Node>,
    },
    LogicBinOp {
        left: Box<Node>,
        operator: LogicOperator,
        right: Box<Node>,
    },
    CompBinOp {
        left: Box<Node>,
        operator: CompOperator,
        right: Box<Node>,
    },
    MiscBinOp {
        left: Box<Node>,
        operator: MiscOperator,
        right: Box<Node>,
    },

    // --- Unary operations
    ArithUnOp {
        operator: ArithOperator,
        operand: Box<Node>,
    },
    LogicUnOp {
        operator: LogicOperator,
        operand: Box<Node>,
    },

    // --- Lazy values
    LazyComprehension {
        source_iterables: Vec<Node>,
        body_index: u16,
    },
    SelectorInstantiation {
        root: Box<Node>,
        depth: Box<Node>,
        min_depth: Box<Node>,
        max_depth: Box<Node>,
        body_index: u16,
    },

    // --- Symbol introduction
    WithLocals {
        ids: Vec<LocalId>,
        expr: Box<Node>,
    },
    InitLocal {
        id: LocalId,
        val: Box<Node>,
    },
    Let {
        id: usize,
        value: Box<Node>,
        r#in: Box<Node>,
    },

    // --- Symbol access
    ReadGlobal(String),
    ReadLocal(LocalId),
    ReadLetBinding(usize),
    ReadChildUnit(u16),

    // --- Type checkers
    InstanceOf {
        expression: Box<Node>,
        expected_type_tag: i32,
    },
    HasTrait {
        expression: Box<Node>,
        expected_trait: &'static BuiltinTrait,
    },

    // --- Error emission
    RuntimeError {
        error_template: &'static ErrorTemplate,
        message_args: Vec<Node>,
    },

    // --- Literals
    NilLiteral,
    NullLiteral,
    UnitLiteral,
    BoolLiteral(bool),
    IntLiteral(String),
    StringLiteral(String),
    PatternLiteral(Regex),
    TupleLiteral(Vec<Node>),
    ListLiteral(Vec<Node>),
    ObjectLiteral(Vec<(Identifier, Node)>),
}

impl PartialEq for Node {
    fn eq(&self, other: &Self) -> bool {
        self.origin_location == other.origin_location && self.variant == other.variant
    }
}

impl PartialEq for NodeVariant {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (
                Self::CallExpr {
                    callee: l_callee,
                    positional_args: l_positional_args,
                    named_args: l_named_args,
                },
                Self::CallExpr {
                    callee: r_callee,
                    positional_args: r_positional_args,
                    named_args: r_named_args,
                },
            ) => {
                l_callee == r_callee
                    && l_positional_args == r_positional_args
                    && l_named_args == r_named_args
            }
            (
                Self::DottedExpr { prefix: l_prefix, suffix: l_suffix },
                Self::DottedExpr { prefix: r_prefix, suffix: r_suffix },
            ) => l_prefix == r_prefix && l_suffix == r_suffix,
            (Self::LengthExpr(l_operant), Self::LengthExpr(r_operand)) => l_operant == r_operand,
            (
                Self::IndexExpr { indexed_val: l_indexed_val, index: l_index },
                Self::IndexExpr { indexed_val: r_indexed_val, index: r_index },
            ) => l_indexed_val == r_indexed_val && l_index == r_index,
            (
                Self::InClause { value: l_value, collection: l_collection },
                Self::InClause { value: r_value, collection: r_collection },
            ) => l_value == r_value && l_collection == r_collection,
            (
                Self::IfExpr {
                    condition: l_condition,
                    consequence: l_consequence,
                    alternative: l_alternative,
                },
                Self::IfExpr {
                    condition: r_condition,
                    consequence: r_consequence,
                    alternative: r_alternative,
                },
            ) => {
                l_condition == r_condition
                    && l_consequence == r_consequence
                    && l_alternative == r_alternative
            }
            (
                Self::BlockExpr { body: l_body, val: l_val },
                Self::BlockExpr { body: r_body, val: r_val },
            ) => l_body == r_body && l_val == r_val,
            (
                Self::ArithBinOp { left: l_left, operator: l_operator, right: l_right },
                Self::ArithBinOp { left: r_left, operator: r_operator, right: r_right },
            ) => l_left == r_left && l_operator == r_operator && l_right == r_right,
            (
                Self::LogicBinOp { left: l_left, operator: l_operator, right: l_right },
                Self::LogicBinOp { left: r_left, operator: r_operator, right: r_right },
            ) => l_left == r_left && l_operator == r_operator && l_right == r_right,
            (
                Self::CompBinOp { left: l_left, operator: l_operator, right: l_right },
                Self::CompBinOp { left: r_left, operator: r_operator, right: r_right },
            ) => l_left == r_left && l_operator == r_operator && l_right == r_right,
            (
                Self::MiscBinOp { left: l_left, operator: l_operator, right: l_right },
                Self::MiscBinOp { left: r_left, operator: r_operator, right: r_right },
            ) => l_left == r_left && l_operator == r_operator && l_right == r_right,
            (
                Self::ArithUnOp { operator: l_operator, operand: l_operand },
                Self::ArithUnOp { operator: r_operator, operand: r_operand },
            ) => l_operator == r_operator && l_operand == r_operand,
            (
                Self::LogicUnOp { operator: l_operator, operand: l_operand },
                Self::LogicUnOp { operator: r_operator, operand: r_operand },
            ) => l_operator == r_operator && l_operand == r_operand,
            (
                Self::LazyComprehension {
                    source_iterables: l_source_iterables,
                    body_index: l_body_index,
                },
                Self::LazyComprehension {
                    source_iterables: r_source_iterables,
                    body_index: r_body_index,
                },
            ) => l_source_iterables == r_source_iterables && l_body_index == r_body_index,
            (
                Self::SelectorInstantiation {
                    root: l_root,
                    depth: l_depth,
                    min_depth: l_min_depth,
                    max_depth: l_max_depth,
                    body_index: l_body_index,
                },
                Self::SelectorInstantiation {
                    root: r_root,
                    depth: r_depth,
                    min_depth: r_min_depth,
                    max_depth: r_max_depth,
                    body_index: r_body_index,
                },
            ) => {
                l_root == r_root
                    && l_depth == r_depth
                    && l_min_depth == r_min_depth
                    && l_max_depth == r_max_depth
                    && l_body_index == r_body_index
            }
            (
                Self::WithLocals { ids: l_ids, expr: l_expr },
                Self::WithLocals { ids: r_ids, expr: r_expr },
            ) => l_ids == r_ids && l_expr == r_expr,
            (
                Self::InitLocal { id: l_id, val: l_val },
                Self::InitLocal { id: r_id, val: r_val },
            ) => l_id == r_id && l_val == r_val,
            (
                Self::Let { id: l_id, value: l_value, r#in: l_r },
                Self::Let { id: r_id, value: r_value, r#in: r_r },
            ) => l_id == r_id && l_value == r_value && l_r == r_r,
            (Self::ReadGlobal(l_name), Self::ReadGlobal(r_name)) => l_name == r_name,
            (Self::ReadLocal(l_id), Self::ReadLocal(r_id)) => l_id == r_id,
            (Self::ReadLetBinding(l_id), Self::ReadLetBinding(r_id)) => l_id == r_id,
            (Self::ReadChildUnit(l_index), Self::ReadChildUnit(r_index)) => l_index == r_index,
            (
                Self::InstanceOf {
                    expression: l_expression,
                    expected_type_tag: l_expected_type_tag,
                },
                Self::InstanceOf {
                    expression: r_expression,
                    expected_type_tag: r_expected_type_tag,
                },
            ) => l_expression == r_expression && l_expected_type_tag == r_expected_type_tag,
            (
                Self::HasTrait { expression: l_expression, expected_trait: l_expected_trait },
                Self::HasTrait { expression: r_expression, expected_trait: r_expected_trait },
            ) => l_expression == r_expression && l_expected_trait == r_expected_trait,
            (
                Self::RuntimeError {
                    error_template: l_error_template,
                    message_args: l_message_args,
                },
                Self::RuntimeError {
                    error_template: r_error_template,
                    message_args: r_message_args,
                },
            ) => l_error_template == r_error_template && l_message_args == r_message_args,
            (Self::BoolLiteral(l_v), Self::BoolLiteral(r_v)) => l_v == r_v,
            (Self::IntLiteral(l_v), Self::IntLiteral(r_v)) => l_v == r_v,
            (Self::StringLiteral(l_v), Self::StringLiteral(r_v)) => l_v == r_v,
            (Self::PatternLiteral(l_v), Self::PatternLiteral(r_v)) => l_v.as_str() == r_v.as_str(),
            (Self::TupleLiteral(l_v), Self::TupleLiteral(r_v)) => l_v == r_v,
            (Self::ListLiteral(l_v), Self::ListLiteral(r_v)) => l_v == r_v,
            (Self::ObjectLiteral(l_v), Self::ObjectLiteral(r0)) => l_v == r0,
            _ => core::mem::discriminant(self) == core::mem::discriminant(other),
        }
    }
}

impl Eq for Node {}

impl Eq for NodeVariant {}

impl Hash for Node {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.origin_location.hash(state);
        self.variant.hash(state);
    }
}

impl Hash for NodeVariant {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        core::mem::discriminant(self).hash(state);
    }
}

impl Node {
    /// Create a new intermediate node object.
    pub fn new(origin_location: SourceSection, variant: NodeVariant) -> Self {
        Self { origin_location, variant }
    }

    /// Create a new node, with the same location as this one, with the provided variant.
    pub fn related_node(&self, variant: NodeVariant) -> Self {
        Self::new(self.origin_location, variant)
    }

    // --- Generic iteration

    /// Get all children of the node
    pub fn children(&self) -> Vec<&Node> {
        match &self.variant {
            NodeVariant::CallExpr { callee, positional_args, named_args } => {
                let mut res =
                    Vec::<&Node>::with_capacity(positional_args.len() + named_args.len() + 1);
                res.push(callee);
                positional_args.iter().for_each(|n| res.push(n));
                named_args.iter().for_each(|(_, n)| res.push(n));
                res
            }
            NodeVariant::DottedExpr { prefix, .. } => vec![prefix],
            NodeVariant::LengthExpr(node) => vec![node],
            NodeVariant::IndexExpr { indexed_val, index } => vec![indexed_val, index],
            NodeVariant::InClause { value, collection } => vec![value, collection],
            NodeVariant::IfExpr { condition, consequence, alternative } => {
                vec![condition, consequence, alternative]
            }
            NodeVariant::BlockExpr { body, val } => {
                let mut res = Vec::with_capacity(body.len() + 1);
                body.iter().for_each(|n| res.push(n));
                res.push(val);
                res
            }
            NodeVariant::ArithBinOp { left, right, .. }
            | NodeVariant::LogicBinOp { left, right, .. }
            | NodeVariant::CompBinOp { left, right, .. }
            | NodeVariant::MiscBinOp { left, right, .. } => vec![left, right],
            NodeVariant::ArithUnOp { operand, .. } | NodeVariant::LogicUnOp { operand, .. } => {
                vec![operand]
            }
            NodeVariant::LazyComprehension { source_iterables, .. } => {
                source_iterables.iter().collect()
            }
            NodeVariant::SelectorInstantiation { root, depth, min_depth, max_depth, .. } => {
                vec![root, depth, min_depth, max_depth]
            }
            NodeVariant::InitLocal { val, .. } => vec![val],
            NodeVariant::Let { value, r#in, .. } => vec![value, r#in],
            NodeVariant::InstanceOf { expression, .. }
            | NodeVariant::HasTrait { expression, .. } => vec![expression],
            NodeVariant::RuntimeError { message_args, .. } => message_args.iter().collect(),
            NodeVariant::TupleLiteral(nodes) | NodeVariant::ListLiteral(nodes) => {
                nodes.iter().collect()
            }
            NodeVariant::ObjectLiteral(items) => items.iter().map(|(_, n)| n).collect(),
            NodeVariant::WithLocals { expr, .. } => vec![expr],
            NodeVariant::ReadGlobal(_)
            | NodeVariant::ReadLocal(_)
            | NodeVariant::ReadLetBinding(_)
            | NodeVariant::ReadChildUnit(_)
            | NodeVariant::NilLiteral
            | NodeVariant::NullLiteral
            | NodeVariant::UnitLiteral
            | NodeVariant::BoolLiteral(_)
            | NodeVariant::IntLiteral(_)
            | NodeVariant::StringLiteral(_)
            | NodeVariant::PatternLiteral(_) => vec![],
        }
    }

    // --- Pretty printing

    /// Get a pretty tree representation of this node.
    fn pretty_print(&self, indent_level: usize) -> String {
        let child_level = indent_level + 1;
        // Match the node variant to extract information to display
        let pretty_node: (&str, &[(&str, String)]) = match &self.variant {
            NodeVariant::CallExpr { callee, positional_args, named_args } => (
                "CallExpr",
                &[
                    ("callee", callee.pretty_print(child_level)),
                    ("positional_args", Self::pretty_print_vec(positional_args, child_level)),
                    ("named_args", Self::pretty_print_labeled_vec(named_args, child_level)),
                ],
            ),
            NodeVariant::DottedExpr { prefix, suffix } => (
                "DottedExpr",
                &[
                    ("prefix", prefix.pretty_print(child_level)),
                    ("suffix", format!("\"{}\"", suffix.text)),
                ],
            ),
            NodeVariant::LengthExpr(value) => {
                ("LengthExpr", &[("value", value.pretty_print(child_level))])
            }
            NodeVariant::IndexExpr { indexed_val, index } => (
                "IndexExpr",
                &[
                    ("indexed_val", indexed_val.pretty_print(child_level)),
                    ("index", index.pretty_print(child_level)),
                ],
            ),
            NodeVariant::InClause { value, collection } => (
                "InClause",
                &[
                    ("value", value.pretty_print(child_level)),
                    ("collection", collection.pretty_print(child_level)),
                ],
            ),
            NodeVariant::IfExpr { condition, consequence, alternative } => (
                "IfExpr",
                &[
                    ("condition", condition.pretty_print(child_level)),
                    ("consequence", consequence.pretty_print(child_level)),
                    ("alternative", alternative.pretty_print(child_level)),
                ],
            ),
            NodeVariant::BlockExpr { body, val } => (
                "BlockExpr",
                &[
                    ("body", Self::pretty_print_vec(body, child_level)),
                    ("val", val.pretty_print(child_level)),
                ],
            ),
            NodeVariant::ArithBinOp { left, operator, right } => (
                "ArithBinOp",
                &[
                    ("left", left.pretty_print(child_level)),
                    ("operator", operator.to_string()),
                    ("right", right.pretty_print(child_level)),
                ],
            ),
            NodeVariant::LogicBinOp { left, operator, right } => (
                "LogicBinOp",
                &[
                    ("left", left.pretty_print(child_level)),
                    ("operator", operator.to_string()),
                    ("right", right.pretty_print(child_level)),
                ],
            ),
            NodeVariant::CompBinOp { left, operator, right } => (
                "CompBinOp",
                &[
                    ("left", left.pretty_print(child_level)),
                    ("operator", operator.to_string()),
                    ("right", right.pretty_print(child_level)),
                ],
            ),
            NodeVariant::MiscBinOp { left, operator, right } => (
                "MiscBinOp",
                &[
                    ("left", left.pretty_print(child_level)),
                    ("operator", operator.to_string()),
                    ("right", right.pretty_print(child_level)),
                ],
            ),
            NodeVariant::ArithUnOp { operator, operand } => (
                "ArithUnOp",
                &[
                    ("operator", operator.to_string()),
                    ("operand", operand.pretty_print(child_level)),
                ],
            ),
            NodeVariant::LogicUnOp { operator, operand } => (
                "LogicUnOp",
                &[
                    ("operator", operator.to_string()),
                    ("operand", operand.pretty_print(child_level)),
                ],
            ),
            NodeVariant::LazyComprehension { source_iterables, body_index } => (
                "LazyComprehension",
                &[
                    ("source_iterables", Self::pretty_print_vec(source_iterables, child_level)),
                    ("body_index", body_index.to_string()),
                ],
            ),
            NodeVariant::SelectorInstantiation {
                root,
                depth,
                min_depth,
                max_depth,
                body_index,
            } => (
                "SelectorInstantiation",
                &[
                    ("root", root.pretty_print(child_level)),
                    ("depth", depth.pretty_print(child_level)),
                    ("min_depth", min_depth.pretty_print(child_level)),
                    ("max_depth", max_depth.pretty_print(child_level)),
                    ("body_index", body_index.to_string()),
                ],
            ),
            NodeVariant::WithLocals { ids, expr } => (
                "WithLocals",
                &[
                    ("ids", format!("{:?}", ids)),
                    ("expr", expr.pretty_print(child_level)),
                ],
            ),
            NodeVariant::InitLocal { id, val } => (
                "InitLocal",
                &[
                    ("id", id.to_string()),
                    ("val", val.pretty_print(child_level)),
                ],
            ),
            NodeVariant::Let { id, value, r#in } => (
                "Let",
                &[
                    ("id", id.to_string()),
                    ("value", value.pretty_print(child_level)),
                    ("in", r#in.pretty_print(child_level)),
                ],
            ),
            NodeVariant::ReadGlobal(name) => ("ReadGlobal", &[("name", name.clone())]),
            NodeVariant::ReadLocal(id) => ("ReadLocal", &[("id", id.to_string())]),
            NodeVariant::ReadLetBinding(id) => ("ReadLetBinding", &[("id", id.to_string())]),
            NodeVariant::ReadChildUnit(child_index) => {
                ("ReadChildUnit", &[("child_index", child_index.to_string())])
            }
            NodeVariant::InstanceOf { expression, expected_type_tag } => (
                "InstanceOf",
                &[
                    ("expression", expression.pretty_print(child_level)),
                    ("expected_type_tag", expected_type_tag.to_string()),
                ],
            ),
            NodeVariant::HasTrait { expression, expected_trait } => (
                "HasTrait",
                &[
                    ("expression", expression.pretty_print(child_level)),
                    ("expected_trait", expected_trait.name.to_string()),
                ],
            ),
            NodeVariant::RuntimeError { error_template, message_args } => (
                "RuntimeError",
                &[
                    ("error_template", format!("\"{}\"", error_template.title)),
                    ("message_args", Self::pretty_print_vec(message_args, child_level)),
                ],
            ),
            NodeVariant::NilLiteral => ("NilLiteral", &[]),
            NodeVariant::NullLiteral => ("NullLiteral", &[]),
            NodeVariant::UnitLiteral => ("UnitLiteral", &[]),
            NodeVariant::BoolLiteral(value) => ("BoolLiteral", &[("value", value.to_string())]),
            NodeVariant::IntLiteral(value) => ("IntLiteral", &[("value", format!("\"{value}\""))]),
            NodeVariant::StringLiteral(value) => {
                ("StringLiteral", &[("value", format!("{:?}", value))])
            }
            NodeVariant::PatternLiteral(value) => {
                ("PatternLiteral", &[("value", value.as_str().to_string())])
            }
            NodeVariant::TupleLiteral(items) => {
                ("TupleLiteral", &[("items", Self::pretty_print_vec(items, child_level))])
            }
            NodeVariant::ListLiteral(items) => {
                ("ListLiteral", &[("items", Self::pretty_print_vec(items, child_level))])
            }
            NodeVariant::ObjectLiteral(items) => (
                "ObjectLiteral",
                &[("items", Self::pretty_print_labeled_vec(items, child_level))],
            ),
        };

        // Format the gathered information
        pretty_print_node_helper(&pretty_node, indent_level)
    }

    /// Internal util function used to ease the pretty print of a vector of nodes.
    fn pretty_print_vec(nodes: &[Node], indent_level: usize) -> String {
        pretty_print_vec_helper(
            &nodes
                .iter()
                .enumerate()
                .map(|(i, n)| (i.to_string(), n.pretty_print(indent_level + 1)))
                .collect::<Vec<_>>(),
            indent_level,
        )
    }

    /// Internal util function used to ease the pretty print of a vector of labeled nodes.
    fn pretty_print_labeled_vec(nodes: &[(Identifier, Node)], indent_level: usize) -> String {
        pretty_print_vec_helper(
            &nodes
                .iter()
                .map(|(id, n)| {
                    (format!("\"{}\"", id.text.clone()), n.pretty_print(indent_level + 1))
                })
                .collect::<Vec<_>>(),
            indent_level,
        )
    }
}

/// This type represents an arithmetic operator in the intermediate tree.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ArithOperator {
    pub origin_location: SourceSection,
    pub variant: ArithOperatorVariant,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArithOperatorVariant {
    Plus,
    Minus,
    Multiply,
    Divide,
}

impl Display for ArithOperator {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.variant.fmt(f)
    }
}

impl ArithOperator {
    /// Create a new arithmetic operator object.
    pub fn new(origin_location: SourceSection, variant: ArithOperatorVariant) -> Self {
        Self { origin_location, variant }
    }
}

/// This type represents a logic operator in the intermediate tree.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LogicOperator {
    pub origin_location: SourceSection,
    pub variant: LogicOperatorVariant,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LogicOperatorVariant {
    Or,
    And,
    Not,
}

impl Display for LogicOperator {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.variant.fmt(f)
    }
}

impl LogicOperator {
    /// Create a new logic operator object.
    pub fn new(origin_location: SourceSection, variant: LogicOperatorVariant) -> Self {
        Self { origin_location, variant }
    }
}

/// This type represents a comparison operator in the intermediate tree.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CompOperator {
    pub origin_location: SourceSection,
    pub variant: CompOperatorVariant,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CompOperatorVariant {
    Equals,
    NotEquals,
    Greater,
    GreaterOrEquals,
    Less,
    LessOrEquals,
}

impl Display for CompOperator {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.variant.fmt(f)
    }
}

impl CompOperator {
    /// Create a new comparison operator object.
    pub fn new(origin_location: SourceSection, variant: CompOperatorVariant) -> Self {
        Self { origin_location, variant }
    }
}

/// This type represents all miscellaneous operator in the intermediate tree.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MiscOperator {
    pub origin_location: SourceSection,
    pub variant: MiscOperatorVariant,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MiscOperatorVariant {
    Concat,
}

impl Display for MiscOperator {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.variant.fmt(f)
    }
}

impl MiscOperator {
    /// Create a new miscellaneous operator object.
    pub fn new(origin_location: SourceSection, variant: MiscOperatorVariant) -> Self {
        Self { origin_location, variant }
    }
}

/// This structure represents a textual information in the intermediate tree, with additional data.
#[derive(Debug, Clone, Eq)]
pub struct Identifier {
    pub origin_location: SourceSection,
    pub text: String,
}

impl Display for Identifier {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.text)
    }
}

impl Hash for Identifier {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.text.hash(state);
    }
}

impl PartialEq for Identifier {
    fn eq(&self, other: &Self) -> bool {
        self.text == other.text
    }
}

impl Identifier {
    /// Create a new identifier object.
    pub fn new(origin_location: SourceSection, text: String) -> Self {
        Self { origin_location, text }
    }
}

/// Helper function to get the image of a node in a pretty-tree representation.
fn pretty_print_node_helper(
    pretty_node: &(&str, &[(&str, String)]),
    indent_level: usize,
) -> String {
    let indent = INDENT_STR.repeat(indent_level);
    let (node_name, node_children) = pretty_node;
    let mut res = format!("{indent}<{node_name}>");
    if !node_children.is_empty() {
        let children_string = node_children
            .iter()
            .map(|(name, image)| {
                let trimmed_image = image.trim_start_matches(INDENT_STR);
                let final_image = if image.contains('\n') || trimmed_image.starts_with('|') {
                    format!("\n{image}")
                } else {
                    format!(" {trimmed_image}")
                };
                format!("{indent}|{name}:{final_image}")
            })
            .collect::<Vec<_>>()
            .join("\n");
        res.push_str(":\n");
        res.push_str(&children_string);
    }
    res
}

/// Internal util function factorizing the node vector printing process.
fn pretty_print_vec_helper(labeled_values: &[(String, String)], indent_level: usize) -> String {
    let indent = INDENT_STR.repeat(indent_level);
    if labeled_values.is_empty() {
        String::from(EMPTY_STR)
    } else {
        labeled_values
            .iter()
            .map(|(label, value)| {
                let final_image = if value.contains('\n') {
                    format!("\n{value}")
                } else {
                    format!(" {}", value.trim_start_matches(INDENT_STR))
                };
                format!("{indent}|[{label}]:{final_image}")
            })
            .collect::<Vec<_>>()
            .join("\n")
    }
}

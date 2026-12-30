//! # The value closing pass
//!
//! This module contains all entities to close values in an intermediate tree and emit data
//! structures required for the compilation.

use crate::{
    intermediate_tree::{ExecutionUnit, ExecutionUnitVariant, Node, NodeVariant},
    passes::scoping::LocalId,
};
use std::{
    collections::{HashMap, HashSet},
    fmt::Display,
};

#[derive(Debug)]
pub(crate) struct ClosedValueRepository<'a> {
    /// This map associates to execution units information about closed values inside them.
    closing_map: HashMap<&'a ExecutionUnit, UnitClosingInfo>,
}

impl Display for ClosedValueRepository<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "ClosedValueRepository{{")?;
        for (unit, info) in &self.closing_map {
            writeln!(f, "   {}: {info}", unit.name)?;
        }
        write!(f, "}}")
    }
}

impl<'a> ClosedValueRepository<'a> {
    pub(crate) fn get_info_for_unit(&self, unit: &'a ExecutionUnit) -> &UnitClosingInfo {
        self.closing_map.get(unit).unwrap()
    }
}

/// This type represents value closing information related to an execution unit.
#[derive(Debug)]
pub(crate) struct UnitClosingInfo {
    /// Values stored inside the unit frame that are being accessed by child units of it. A boolean
    /// is associated to each identifier, marking whether the value is initialized when being
    /// closed.
    pub(crate) closed_values: HashMap<LocalId, bool>,

    /// Closed values accessed in this execution unit.
    pub(crate) closed_accesses: HashMap<LocalId, ClosedAccess>,
}

impl Display for UnitClosingInfo {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "closed values: {:?} | closed access {:?}",
            self.closed_values, self.closed_accesses
        )
    }
}

impl UnitClosingInfo {
    fn new() -> Self {
        Self { closed_values: HashMap::new(), closed_accesses: HashMap::new() }
    }
}

/// This type represents
#[derive(Debug)]
pub(crate) struct ClosedAccess {
    /// Whether the access is statically proved as initialized and can be safely read.
    pub(crate) is_safe: bool,

    /// Index of this access in the unit.
    pub(crate) index: usize,

    /// What is the closed value access targeting.
    pub(crate) target: ClosingTarget,
}

impl ClosedAccess {
    fn new(is_safe: bool, index: usize, target: ClosingTarget) -> Self {
        Self { is_safe, index, target }
    }
}

/// This type represents different kinds of target a closed value access can have.
#[derive(Debug)]
pub(crate) enum ClosingTarget {
    /// When the closed value is a local value in the parent frame.
    ParentLocal(LocalId),

    /// When the closed value is a closed value in the parent frame.
    ParentClosedAccess(usize),
}

// ----- Value closing processes -----

/// Generate value closing information for the provided execution unit. This function also checks
/// that all static accesses are safe.
pub(crate) fn close_values<'a>(execution_unit: &'a ExecutionUnit) -> ClosedValueRepository<'a> {
    let mut closing_context = Context::new();
    explore_unit(&mut closing_context, execution_unit);
    ClosedValueRepository { closing_map: closing_context.closing_map }
}

/// Explore the provided execution unit, populating the closing map in the closing context.
fn explore_unit<'a>(ctx: &mut Context<'a>, execution_unit: &'a ExecutionUnit) {
    // Create an entry in the global closing map
    ctx.closing_map
        .insert(execution_unit, UnitClosingInfo::new());

    // Set the current execution unit of the context and extends the parents stack
    let previous_unit = ctx.current_unit.take();
    ctx.current_unit = Some(execution_unit);
    if let Some(parent_unit) = previous_unit {
        ctx.parent_units.push(parent_unit);
    }

    // Get nodes representing the body of the execution unit
    let (body, locals_to_init) = match &execution_unit.variant {
        ExecutionUnitVariant::Module { elements, .. } => (elements.iter().collect(), vec![]),
        ExecutionUnitVariant::Function { params, body } => {
            let mut res = params
                .iter()
                .filter_map(|(_, n)| n.as_ref())
                .collect::<Vec<_>>();
            res.push(body);
            (res, params.iter().map(|(id, _)| *id).collect())
        }
        ExecutionUnitVariant::RawCallable { params, body } => (vec![body], params.clone()),
    };

    // Initialize all locals
    for local in locals_to_init {
        ctx.initialized_locals.insert(local);
    }

    // Explore all nodes of the execution unit
    for node in body {
        explore_node(ctx, node);
    }

    // Restore the previous context
    ctx.parent_units.pop();
    ctx.current_unit = previous_unit;
}

/// Explore the provided node and populate the closing map in the context.
fn explore_node<'a>(ctx: &mut Context<'a>, node: &Node) {
    match &node.variant {
        NodeVariant::LazyComprehension { source_iterables, body_index } => {
            // Explore source iterables
            for iterable in source_iterables {
                explore_node(ctx, iterable);
            }

            // Explore the body of the list comprehension
            explore_unit(ctx, &ctx.current_unit.unwrap().children_units[*body_index as usize]);
        }
        NodeVariant::SelectorInstantiation { root, depth, min_depth, max_depth, body_index } => {
            // Explore instantiation arguments
            for node in [root, depth, min_depth, max_depth] {
                explore_node(ctx, node);
            }

            // Explore the selector body
            explore_unit(ctx, &ctx.current_unit.unwrap().children_units[*body_index as usize]);
        }
        NodeVariant::ReadChildUnit(child_index) => {
            explore_unit(ctx, &ctx.current_unit.unwrap().children_units[*child_index as usize])
        }
        NodeVariant::InitLocal { id, val } => {
            // Flag the local as initialized
            ctx.initialized_locals.insert(*id);

            // Then, explore the initialization value
            explore_node(ctx, val);
        }
        NodeVariant::ReadLocal(id) => {
            // We check whether the value is in the current unit, if not close the value
            if !ctx.current_unit.unwrap().locals.contains_key(id) {
                ctx.close_value(id);
            }
        }
        _ => {
            for child in node.children() {
                explore_node(ctx, child);
            }
        }
    }
}

/// Context used to perform the value closing process.
#[derive(Debug)]
struct Context<'a> {
    /// Execution unit that is currently being explored.
    current_unit: Option<&'a ExecutionUnit>,

    /// Stack of traversed units, the first one being the nearest parent of the current one.
    parent_units: Vec<&'a ExecutionUnit>,

    /// A set containing all local identifier that has been initialized.
    initialized_locals: HashSet<LocalId>,

    /// Map containing final closing information.
    closing_map: HashMap<&'a ExecutionUnit, UnitClosingInfo>,
}

impl<'a> Context<'a> {
    fn new() -> Self {
        Self {
            current_unit: None,
            parent_units: Vec::new(),
            initialized_locals: HashSet::new(),
            closing_map: HashMap::new(),
        }
    }

    /// Close the value with the provided identifier, populating internal structures to represent
    /// this closing.
    fn close_value(&mut self, id: &LocalId) {
        // Prepare values for closing propagation
        let mut upward_closing_target = None;
        let mut is_safe: bool = self.initialized_locals.contains(id);

        // Create a unit vector with the current unit at the end
        let mut all_units = self.parent_units.clone();
        all_units.push(self.current_unit.unwrap());

        // Iterate on all parent units to close the required value
        for unit in all_units {
            // Get a reference to the unit closing information
            let unit_closing_info = self.closing_map.get_mut(unit).unwrap();

            // If the local is in the current unit
            if unit.locals.contains_key(id) {
                // If the value is already closed update the propagation info, otherwise register
                // the closing.
                if let Some(safe_closing) = unit_closing_info.closed_values.get(id) {
                    is_safe = *safe_closing;
                } else {
                    unit_closing_info.closed_values.insert(*id, is_safe);
                }
                upward_closing_target = Some(ClosingTarget::ParentLocal(*id));
            }
            // Otherwise, if the value has already been closed, propagate it in to downward frames
            else if let Some(closing_target) = upward_closing_target.take() {
                let parent_index =
                    if let Some(closed_access) = unit_closing_info.closed_accesses.get(id) {
                        closed_access.index
                    } else {
                        let index = unit_closing_info.closed_accesses.len();
                        unit_closing_info
                            .closed_accesses
                            .insert(*id, ClosedAccess::new(is_safe, index, closing_target));
                        index
                    };
                upward_closing_target = Some(ClosingTarget::ParentClosedAccess(parent_index));
            }
        }
    }
}

//! # LKQL scoping module
//!
//! This module defines all functions required to create scopes from a given LKQL node.
//!
//! It also provides util function to reason on how scopes are created in a LKQL parsing tree.

use crate::{
    diagnostics::{Diagnostic, DiagnosticCollector, Hint},
    errors::{DUPLICATED_SYMBOL, PREVIOUS_SYMBOL_HINT},
    passes::{
        DEPTH_NAME, ELEM_NAME, MAX_DEPTH_NAME, MIN_DEPTH_NAME, NAMED_ARGS_NAME, ROOT_NAME,
        THIS_NAME,
        scoping::{LocalId, Scope, ScopeRc},
    },
    sources::{Location, SourceId, SourceSection},
};
use liblkqllang::LkqlNode;

/// Create all scopes defined by the provided `top_level` LKQL node and populate them. If the
/// provided source defines the same symbol multiple time, add the corresponding diagnostics in
/// `diagnostics`.
pub(crate) fn create_and_populate(
    diagnostics: &mut DiagnosticCollector,
    source: SourceId,
    top_level: &LkqlNode,
) -> Result<ScopeRc<LkqlNode>, Diagnostic> {
    /// Util function to create a source section from the provided LKQL node
    fn loc(source: SourceId, node: &LkqlNode) -> SourceSection {
        let sloc_range = node.sloc_range().unwrap();
        SourceSection::new(
            source,
            Location::from_lkql_location(sloc_range.start),
            Location::from_lkql_location(sloc_range.end),
        )
    }

    /// Add `binding` in the provided `scope`.
    fn add_binding(
        diagnostics: &mut DiagnosticCollector,
        source: SourceId,
        node: &LkqlNode,
        scope: &ScopeRc<LkqlNode>,
        binding: &String,
        id_counter: &mut LocalId,
    ) {
        // Check that the symbol isn't duplicated in the current scope
        if let Some(previous_binding) = scope.borrow().get_binding(binding) {
            diagnostics.add(Diagnostic::from_error_template_with_hints(
                &loc(source, node),
                &DUPLICATED_SYMBOL,
                &[binding],
                vec![Hint::new(
                    String::from(PREVIOUS_SYMBOL_HINT),
                    previous_binding.location,
                )],
            ));
        } else {
            scope
                .borrow_mut()
                .add_binding(binding, *id_counter, loc(source, node));
            *id_counter += 1;
        }
    }

    /// Add all `bindings` in `scope`, making them defined by the provided `node`.
    fn add_bindings(
        diagnostics: &mut DiagnosticCollector,
        source: SourceId,
        node: &LkqlNode,
        scope: &ScopeRc<LkqlNode>,
        bindings: &Vec<String>,
        id_counter: &mut LocalId,
    ) {
        for binding in bindings {
            add_binding(diagnostics, source, node, scope, binding, id_counter);
        }
    }

    /// Explore all children of the provided `node`, populating the provided `scope` according to
    /// encountered nodes.
    fn populate_from_node(
        diagnostics: &mut DiagnosticCollector,
        source: SourceId,
        scope: &ScopeRc<LkqlNode>,
        node: &LkqlNode,
        id_counter: &mut LocalId,
    ) -> Result<(), Diagnostic> {
        // First handle nodes that introduce symbols in the current scope
        let maybe_symbol_node = match node {
            LkqlNode::ValDecl(vd) => Some(vd.f_identifier()?),
            LkqlNode::FunDecl(fd) => Some(fd.f_name()?),
            LkqlNode::SelectorDecl(sd) => Some(sd.f_name()?),
            LkqlNode::ParameterDecl(pd) => Some(pd.f_param_identifier()?),
            LkqlNode::Import(i) => Some(i.f_name()?),
            LkqlNode::ComplexPattern(cp) => cp.f_binding()?,
            LkqlNode::SplatPattern(sp) => sp.f_binding()?,
            LkqlNode::Identifier(id) => {
                let id_node = id.as_node();
                match id.parent()? {
                    Some(LkqlNode::ListCompAssoc(lca)) if lca.f_binding_name()? == id_node => {
                        Some(id_node)
                    }
                    _ => None,
                }
            }
            _ => None,
        };
        if let Some(symbol_node) = maybe_symbol_node {
            add_binding(diagnostics, source, &symbol_node, scope, &symbol_node.text()?, id_counter);
        }

        // Then handle the recursion and scope introducing nodes
        if opens_scope(node) {
            // Create the new scope
            let new_scope = Scope::new_with_parent(scope);

            // Handle special cases where a node open a new scope and introduce synthetic bindings
            // in it.
            let (maybe_decl_node, synthetic_bindings) = match node {
                LkqlNode::FunDecl(_) | LkqlNode::AnonymousFunction(_) => {
                    (Some(node.clone()), vec![String::from(NAMED_ARGS_NAME)])
                }
                LkqlNode::SelectorDecl(sd) => (
                    Some(sd.f_name()?),
                    vec![
                        String::from(NAMED_ARGS_NAME),
                        String::from(ROOT_NAME),
                        String::from(DEPTH_NAME),
                        String::from(MIN_DEPTH_NAME),
                        String::from(MAX_DEPTH_NAME),
                    ],
                ),
                LkqlNode::SelectorArmList(sal) => {
                    (Some(sal.as_node()), vec![String::from(THIS_NAME)])
                }
                LkqlNode::Query(_) | LkqlNode::NodePatternSelector(_) => (
                    Some(node.clone()),
                    vec![String::from(NAMED_ARGS_NAME), String::from(ELEM_NAME)],
                ),
                _ => (None, vec![]),
            };
            if let Some(decl_node) = maybe_decl_node {
                add_bindings(
                    diagnostics,
                    source,
                    &decl_node,
                    &new_scope,
                    &synthetic_bindings,
                    id_counter,
                );
            }

            // Now recurse on node children that are in the new scope
            for child in children_in_node_scope(node)? {
                populate_from_node(diagnostics, source, &new_scope, &child, id_counter)?;
            }

            // Finally, insert the new scope in the current scope as child
            scope.borrow_mut().children.insert(node.clone(), new_scope);
        }

        // In any case, recurse on all children that belongs to the node parent scope
        for child in children_in_parent_scope(node, true)? {
            populate_from_node(diagnostics, source, scope, &child, id_counter)?;
        }

        // If we get here, the execution is successful
        Ok(())
    }

    // Assert that the provided LKQL node is a top level list
    assert!(matches!(top_level, LkqlNode::TopLevelList(_)));

    // Create the symbol identifier counter
    let mut id_counter = 0usize;

    // Create the root scope
    let root_scope = Scope::new();

    // Create the root scope, populate it and associate it to the root unit
    for child in children_in_node_scope(top_level)? {
        populate_from_node(diagnostics, source, &root_scope, &child, &mut id_counter)?;
    }

    // If we get here, there weren't any error
    Ok(root_scope)
}

/// Return children of the `node` that also belongs to the scope of the node's parent. Parameter
/// `consider_lexical` sets whether to also consider lexical scopes and not only semantic ones.
///
/// A scope is considered as semantic if the function [`starts_execution_unit`] returns true on the
/// node that is opening it.
pub(crate) fn children_in_parent_scope(
    node: &LkqlNode,
    consider_lexical: bool,
) -> Result<Vec<LkqlNode>, Diagnostic> {
    Ok(match node {
        LkqlNode::ListComprehension(list_comp) => list_comp
            .f_generators()?
            .children()?
            .into_iter()
            .flatten()
            .map(|assoc| match assoc {
                LkqlNode::ListCompAssoc(assoc) => assoc.f_coll_expr(),
                _ => unreachable!(),
            })
            .collect::<Result<Vec<_>, _>>()?,
        LkqlNode::Query(query) => {
            let mut res = Vec::new();
            if let Some(from_expr) = query.f_from_expr()? {
                res.push(from_expr);
            }
            if let Some(through_expr) = query.f_through_expr()? {
                res.push(through_expr);
            }
            res
        }
        LkqlNode::NodePatternSelector(pattern_selector) => {
            vec![pattern_selector.f_call()?]
        }
        _ => {
            if (consider_lexical && opens_scope(node)) || starts_execution_unit(node) {
                vec![]
            } else {
                node.children()?.into_iter().flatten().collect()
            }
        }
    })
}

/// Return children of the `node` that belongs to the scope defined by it if there is some,
/// otherwise return all children.
pub(crate) fn children_in_node_scope(node: &LkqlNode) -> Result<Vec<LkqlNode>, Diagnostic> {
    Ok(match node {
        LkqlNode::ListComprehension(list_comp) => {
            let mut res = vec![list_comp.f_expr()?];
            if let Some(guard) = list_comp.f_guard()? {
                res.push(guard);
            }
            for generator in list_comp.f_generators()?.children()?.iter().flatten() {
                match generator {
                    LkqlNode::ListCompAssoc(assoc) => res.push(assoc.f_binding_name()?),
                    _ => unreachable!(),
                }
            }
            res
        }
        LkqlNode::Query(query) => vec![query.f_pattern()?],
        LkqlNode::NodePatternSelector(pattern_selector) => {
            vec![pattern_selector.f_pattern()?]
        }
        _ => node.children()?.into_iter().flatten().collect(),
    })
}

/// Return whether the provided `node` opens a new lexical scope.
pub(crate) fn opens_scope(node: &LkqlNode) -> bool {
    matches!(
        node,
        LkqlNode::BlockExpr(_)
            | LkqlNode::IsClause(_)
            | LkqlNode::SelectorArm(_)
            | LkqlNode::MatchArm(_)
    ) || starts_execution_unit(node)
}

/// Return whether the provided `node` defines a new execution unit.
pub(crate) fn starts_execution_unit(node: &LkqlNode) -> bool {
    matches!(
        node,
        LkqlNode::TopLevelList(_)
            | LkqlNode::FunDecl(_)
            | LkqlNode::AnonymousFunction(_)
            | LkqlNode::SelectorDecl(_)
            | LkqlNode::SelectorArmList(_)
            | LkqlNode::ListComprehension(_)
            | LkqlNode::Query(_)
            | LkqlNode::NodePatternSelector(_),
    )
}

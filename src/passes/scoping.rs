//! # Scoping pass
//!
//! This module contains all required components to create and populate lexical scopes from a
//! parsing tree.
//!
//! Those scopes are associating each name defined in them to a unique identifier in order to
//! de-duplicate symbols.

use std::{
    cell::RefCell,
    collections::HashMap,
    fmt::Display,
    hash::Hash,
    rc::{Rc, Weak},
};

pub(crate) mod lkql;

pub(crate) type ScopeRc<T> = Rc<RefCell<Scope<T>>>;
pub(crate) type ScopeWeak<T> = Weak<RefCell<Scope<T>>>;

/// This type represents a unique opaque identifier that leads to a local value.
pub type LocalId = usize;

/// A lexical scope, with its parent, its children scopes and all bindings defined in it.
pub(crate) struct Scope<T: Display + Eq + Hash + Clone> {
    /// A map binding symbols declared in this scope to a unique identifier and an arbitrary value.
    pub(crate) bindings: HashMap<String, BindingData<T>>,

    /// Parent scope of this one.
    pub(crate) parent: Option<ScopeWeak<T>>,

    /// All children scope of this one.
    pub(crate) children: HashMap<T, ScopeRc<T>>,
}

impl<T: Display + Eq + Hash + Clone> Display for Scope<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.image(0))
    }
}

impl<T: Display + Eq + Hash + Clone> Scope<T> {
    pub(crate) fn new() -> ScopeRc<T> {
        Rc::new(RefCell::new(Self {
            parent: None,
            children: HashMap::new(),
            bindings: HashMap::new(),
        }))
    }

    pub(crate) fn new_with_parent(parent: &ScopeRc<T>) -> ScopeRc<T> {
        Rc::new(RefCell::new(Self {
            parent: Some(Rc::downgrade(parent)),
            children: HashMap::new(),
            bindings: HashMap::new(),
        }))
    }

    pub(crate) fn add_binding(&mut self, name: &str, id: LocalId, value: T) {
        self.bindings
            .insert(String::from(name), BindingData { id, value });
    }

    pub(crate) fn get_local_binding(&self, name: &str) -> Option<&BindingData<T>> {
        self.bindings.get(name)
    }

    pub(crate) fn get_binding(&self, name: &str) -> Option<BindingData<T>> {
        if let Some(local_binding) = self.get_local_binding(name) {
            Some(local_binding.clone())
        } else if let Some(parent) = &self.parent {
            Weak::upgrade(parent).unwrap().borrow().get_binding(name)
        } else {
            None
        }
    }

    pub(crate) fn get_child(&self, opener: &T) -> ScopeRc<T> {
        self.get_child_safe(opener).unwrap()
    }

    pub(crate) fn get_child_safe(&self, opener: &T) -> Option<ScopeRc<T>> {
        self.children.get(opener).cloned().or_else(|| {
            self.children
                .iter()
                .find_map(|(_, c)| c.borrow().get_child_safe(opener))
        })
    }

    fn image(&self, indent_level: usize) -> String {
        // Create indent strings
        let indent_string = "   ";
        let self_indent = indent_string.repeat(indent_level);
        let elem_indent = indent_string.repeat(indent_level + 1);

        // Now create the string representation of all bindings in the scope
        let mut sorted_bindings = self.bindings.iter().collect::<Vec<_>>();
        sorted_bindings.sort_by_key(|(n, _)| *n);
        let bindings_image = sorted_bindings
            .into_iter()
            .map(|(k, d)| format!("{elem_indent}{k} -> {}", d.value))
            .collect::<Vec<_>>()
            .join("\n");

        // Then, create the string representation of children scopes
        let mut sorted_children = self.children.iter().collect::<Vec<_>>();
        sorted_children.sort_by_key(|(n, _)| format!("{n}"));
        let children_image = sorted_children
            .iter()
            .map(|(n, s)| format!("{elem_indent}[{n}]{}", s.borrow().image(indent_level + 1)))
            .collect::<Vec<_>>()
            .join("\n\n");

        // Create the result string buffer
        let mut res = String::from("{");

        // The case where the scope is totally empty
        if children_image.is_empty() && bindings_image.is_empty() {
            res.push_str(" EMPTY }");
        } else {
            res.push('\n');

            if !bindings_image.is_empty() {
                res.push_str(&bindings_image);
                if !children_image.is_empty() {
                    res.push_str("\n\n");
                }
            }

            if !children_image.is_empty() {
                res.push_str(&children_image);
            }

            res.push_str(&format!("\n{self_indent}}}"));
        }

        // Finally, return the result
        res
    }
}

/// Structure that store information about a binding in a scope.
#[derive(Clone)]
pub(crate) struct BindingData<T: Display + Eq + Hash + Clone> {
    /// The opaque identifier associated to the binding.
    pub(crate) id: LocalId,

    /// An arbitrary value associated to the binding.
    pub(crate) value: T,
}

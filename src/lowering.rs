//! # Source lowering module
//!
//! This module is the base of the source lowering process. Its purpose is to
//! hold all common logics used by source lowering passes.

use crate::{ExecutionContext, diagnostics::DiagnosticCollector, sources::SourceId};
use std::collections::HashMap;

pub mod lkql;

/// Context that holds information during a lowering pass.
struct LoweringContext<'a: 'b, 'b, T> {
    /// Execution context the lowering takes place in.
    execution_context: &'a ExecutionContext<'b>,

    /// The source that is currently being lowered.
    lowered_source: SourceId,

    /// Map each execution unit declaration node to the its index in its parent
    /// children unit array.
    child_index_map: HashMap<T, u16>,

    /// Counter of anonymous functions, used to name them.
    anonymous_function_counter: usize,

    /// Counter of created temporary values.
    tmp_counter: usize,

    /// The list of diagnostics emitted during the lowering.
    diagnostics: DiagnosticCollector,
}

impl<'a: 'b, 'b, T> LoweringContext<'a, 'b, T> {
    pub fn new(execution_context: &'a ExecutionContext, lowered_source: SourceId) -> Self {
        Self {
            execution_context,
            lowered_source,
            child_index_map: HashMap::new(),
            anonymous_function_counter: 0,
            tmp_counter: 0,
            diagnostics: DiagnosticCollector::new(),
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

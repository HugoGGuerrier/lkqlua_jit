//! # Passes module
//!
//! This module hosts all compilation passes.

pub(crate) mod compilation;
pub(crate) mod lowering;
pub(crate) mod reduction;
pub(crate) mod scoping;
pub(crate) mod static_evaluation;
pub(crate) mod value_closing;

// ----- Constants -----

/// Synthetic name for the named arguments table
const NAMED_ARGS_NAME: &str = "#named_args";

/// Parameter accessible in the selector body.
const THIS_NAME: &str = "this";

// Parameters for selector top-level
const ROOT_NAME: &str = "root";
const DEPTH_NAME: &str = "depth";
const MIN_DEPTH_NAME: &str = "min_depth";
const MAX_DEPTH_NAME: &str = "max_depth";

/// Synthetic parameter used in implicit functions.
const ELEM_NAME: &str = "#elem";

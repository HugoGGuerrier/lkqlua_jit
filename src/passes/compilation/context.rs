//! # Compilation context module
//!
//! This module contains all entities required to create and manipulate the context of a
//! compilation pass. It is defined in a separate file to avoid fatty files.

use crate::{
    bytecode::{
        ComplexConstant, NumericConstant,
        extended_bytecode::{ExtendedInstructionBuffer, ExtendedPrototype, Label},
    },
    diagnostics::DiagnosticCollector,
    intermediate_tree::{ExecutionUnit, Identifier},
    passes::{
        scoping::LocalId,
        value_closing::{ClosedAccess, ClosedValueRepository},
    },
};
use std::{
    cmp,
    collections::{BTreeMap, HashMap},
    ops::Range,
};

/// This type is the main data holder during the compilation process.
pub(super) struct CompilationContext<'a> {
    /// Execution unit that is currently being compiled, the last one being the current.
    pub(super) unit_stack: Vec<&'a ExecutionUnit>,

    /// Data collected during the compilation of the current execution unit. Those data are used
    /// to emit additional information in the final bytecode.
    pub(super) unit_data: UnitCompilationData,

    /// A cache storing already compiled execution unit, associating them to their constant
    /// index in their parent prototype.
    pub(super) compiled_units: HashMap<&'a ExecutionUnit, u16>,

    /// Mapping local identifiers to their corresponding slots.
    pub(super) local_bindings: HashMap<LocalId, LocalBindingInfo>,

    /// Mapping identifiers introduced by "let-in" expressions to their storing slot.
    pub(super) let_bindings: HashMap<usize, u8>,

    /// Information about value closing.
    pub(super) closed_values: &'a ClosedValueRepository<'a>,

    /// This is the main result of the compilation process, it is filled during the compilation of
    /// execution units (see [`ExecutionUnit::compile`]).
    pub(super) prototypes: Vec<ExtendedPrototype>,

    /// Buffer containing all instructions, result of the compilation process.
    pub(super) instructions: ExtendedInstructionBuffer,

    /// A collection of diagnostics collected during the compilation process, if it is not empty, it
    /// means that the result of the compilation may be invalid.
    pub(super) diagnostics: DiagnosticCollector,
}

impl<'a> CompilationContext<'a> {
    pub(super) fn new(
        unit: &'a ExecutionUnit,
        closed_values: &'a ClosedValueRepository<'a>,
    ) -> Self {
        Self {
            unit_stack: vec![unit],
            compiled_units: HashMap::new(),
            local_bindings: HashMap::new(),
            let_bindings: HashMap::new(),
            unit_data: UnitCompilationData::new(),
            closed_values,
            prototypes: Vec::new(),
            instructions: ExtendedInstructionBuffer::new(),
            diagnostics: DiagnosticCollector::new(),
        }
    }

    /// Get the execution unit that is currently being lowered.
    pub(super) fn current_unit(&self) -> &'a ExecutionUnit {
        self.unit_stack.last().unwrap()
    }

    // ----- Instruction emission helpers -----

    /// Add a new `goto` instruction in the instruction buffer with information about the current
    /// frame in the context.
    pub(super) fn goto(&mut self, label: Label) {
        let next_available_slot = self.peek_next_slot();
        self.instructions.goto(label, next_available_slot);
    }

    /// Add a new `loop` instruction in the instruction buffer with information about the current
    /// frame in the context.
    pub(super) fn r#loop(&mut self, label: Label) {
        let next_available_slot = self.peek_next_slot();
        self.instructions.r#loop(label, next_available_slot);
    }

    // ----- Local value helpers -----

    /// Get the identifier corresponding to the provided local identifier, looking up in the unit
    /// stack.
    pub(super) fn get_local_identifier(&self, id: LocalId) -> &Identifier {
        self.unit_stack
            .iter()
            .find_map(|unit| unit.get_local_identifier_safe(id))
            .unwrap()
    }

    /// Get the local binding information associated to the provided local identifier. This
    /// function assumes that the local value exists.
    fn get_local_binding(&self, id: LocalId) -> &LocalBindingInfo {
        &self.local_bindings[&id]
    }

    /// Get the frame slot corresponding to the provided local identifier. This function assumes
    /// that the local value as already been declared and initialized.
    pub(super) fn get_local_slot(&self, id: LocalId) -> u8 {
        self.get_local_binding(id).slot
    }

    /// Register the provided identifier as a local value in the current frame. This function
    /// reserves a slot but doesn't emit the birth label in the instruction buffer.
    pub(super) fn declare_local(&mut self, id: LocalId) {
        let slot = self.get_slot();
        self.local_bindings
            .insert(id, LocalBindingInfo::new(self.instructions.new_label(), slot));
    }

    /// Register all identifiers in the provided vector as local values. Use the
    /// [`Self::declare_local`] function under the hood.
    pub(super) fn declare_locals(&mut self, ids: &Vec<LocalId>) {
        for id in ids {
            self.declare_local(*id);
        }
    }

    /// Track the initialization of the local value identifier by the provided `id` by emitting
    /// its birthing label.
    pub(super) fn init_local(&mut self, id: LocalId) {
        // Emit the birth label
        self.instructions
            .label(self.get_local_binding(id).birth_label);
    }

    /// Release the local binding associated to the provided identifier. This function emits its
    /// death label and register debug information related to it.
    pub(super) fn release_local(&mut self, id: LocalId) {
        // Get information about the local binding
        let local_info = self.get_local_binding(id);
        let birth_label = local_info.birth_label;
        let local_slot = local_info.slot;

        // Create a new label to tag death of the binding
        let death_label = self.instructions.new_label();

        // Release the bound slot, tag death and register debug information about the binding
        self.release_slot(local_slot);
        self.instructions.label(death_label);
        self.unit_data
            .locals_debug_info
            .insert(id, LocalDebugInfo::new(birth_label, death_label));
    }

    /// Release all local values in the provided vector. Use the [`Self::release_local`] function
    /// under the hood.
    pub(super) fn release_locals(&mut self, ids: &Vec<LocalId>) {
        for id in ids {
            self.release_local(*id);
        }
    }

    /// Get whether the provided local values is store in the frame of the unit that is currently
    /// being lowered.
    pub(super) fn is_in_current_frame(&self, id: LocalId) -> bool {
        self.current_unit().locals.contains_key(&id)
    }

    // ----- Closed value helpers -----

    /// Get a map containing all values that are closed in the unit that is currently being
    /// compiled.
    pub(super) fn get_closed_values(&self) -> &HashMap<LocalId, bool> {
        &self
            .closed_values
            .get_info_for_unit(self.current_unit())
            .closed_values
    }

    /// Get a map containing all information about accesses to closed value in the unit that is
    /// currently being compiled.
    pub(super) fn get_closed_access(&self) -> &HashMap<LocalId, ClosedAccess> {
        &self
            .closed_values
            .get_info_for_unit(self.current_unit())
            .closed_accesses
    }

    // ----- Frame and slot helpers -----

    /// Get an unnamed temporary slot to store working values.
    pub(super) fn get_slot(&mut self) -> u8 {
        self.reserve_contiguous_slots(1).first
    }

    /// Get a range of contiguous available slots, reserving all of them. This function panics if
    /// there are not enough available slots.
    pub(super) fn reserve_contiguous_slots(&mut self, count: usize) -> SlotRange {
        self.get_slots(count, true)
    }

    /// Get the next available slot without flagging it as occupied.
    pub(super) fn peek_next_slot(&mut self) -> u8 {
        self.get_slots(1, false).first
    }

    /// Release the provided slot, making it free to use.
    pub(super) fn release_slot(&mut self, slot: u8) {
        self.release_slots(SlotRange::new(slot, slot));
    }

    /// Release all slots in the provided range, making them free to use.
    pub(super) fn release_slots(&mut self, slots: SlotRange) {
        for slot in slots.as_range() {
            self.unit_data.frame_slots[slot as usize] = false;
        }
    }

    /// Get a contiguous range of `count` available slots, updating the frame according to the
    /// function arguments. The returned range's end is exclusive, meaning that it is not reserved
    /// for use.
    fn get_slots(&mut self, count: usize, update_frame: bool) -> SlotRange {
        let mut start_bound = 0;
        for i in 0..self.unit_data.frame_slots.len() {
            // We know that `start_bound..(i-1)` slots are available, we check if this is
            // enough.
            if i - start_bound == count {
                if update_frame {
                    self.unit_data.frame_slots[start_bound..i].fill(true);
                    self.unit_data.frame_size = cmp::max(i as u8, self.unit_data.frame_size);
                }
                return SlotRange::new(start_bound as u8, i as u8 - 1);
            }

            // If the `i`th slot is occupied, we move the cursor on it
            if self.unit_data.frame_slots[i] {
                start_bound = i + 1;
            }
        }
        panic!("Too many local values");
    }
}

/// This type contains all data required to compile an [`ExecutionUnit`] object into a bytecode
/// [`ExtendedPrototype`].
#[derive(Debug)]
pub(super) struct UnitCompilationData {
    /// Whether the execution unit has a child unit.
    pub(super) has_child: bool,

    /// All constants required during the execution of the unit.
    pub(super) constants: ConstantRepository,

    /// An array representing all slots of the unit. Index at `true` means that the corresponding
    /// slot is occupied.
    pub(super) frame_slots: [bool; u8::MAX as usize],

    /// The index of the highest slot that is occupied.
    pub(super) frame_size: u8,

    /// Debug information about local values to include in the generated bytecode.
    pub(super) locals_debug_info: BTreeMap<LocalId, LocalDebugInfo>,
}

impl Default for UnitCompilationData {
    fn default() -> Self {
        Self::new()
    }
}

impl UnitCompilationData {
    fn new() -> Self {
        Self {
            has_child: false,
            constants: ConstantRepository::new(),
            frame_slots: [false; u8::MAX as usize],
            frame_size: 0,
            locals_debug_info: BTreeMap::new(),
        }
    }
}

/// This type stores all runtime constants, it is meant to be store in a [`ExecUnitCompilationData`]
/// instance.
#[derive(Debug)]
pub(super) struct ConstantRepository {
    pub(super) complex_constants: Vec<ComplexConstant>,
    pub(super) numeric_constants: Vec<NumericConstant>,
}

impl ConstantRepository {
    // --- Creation

    fn new() -> Self {
        Self { complex_constants: Vec::new(), numeric_constants: Vec::new() }
    }

    // --- Constant access

    /// Create a new [`ComplexConstant::Child`] and add it to the constant repository, returning its
    /// index.
    pub(super) fn get_child(&mut self) -> u16 {
        Self::add_constant(ComplexConstant::Child, &mut self.complex_constants)
    }

    /// Get the index in [`Self::numeric_constants`] corresponding to the provided integer value,
    /// adding it as a constant if it is not already in it.
    pub(super) fn get_from_int(&mut self, value: i32) -> u16 {
        self.get_from_numeric_constant(NumericConstant::Integer(value))
    }

    /// Get the index in [`Self::complex_constants`] corresponding to the provided string value,
    /// adding it as a constant if it is not already in it.
    pub(super) fn get_from_string(&mut self, value: &str) -> u16 {
        self.get_from_complex_constant(ComplexConstant::String(String::from(value)))
    }

    /// More generic function to get the index of a complex constant.
    pub(super) fn get_from_complex_constant(&mut self, constant: ComplexConstant) -> u16 {
        match constant {
            ComplexConstant::Table { .. } => {
                Self::add_constant(constant, &mut self.complex_constants)
            }
            _ => Self::get_or_add_constant(constant, &mut self.complex_constants),
        }
    }

    /// More generic function to get the index of a numeric constant.
    pub(super) fn get_from_numeric_constant(&mut self, constant: NumericConstant) -> u16 {
        Self::get_or_add_constant(constant, &mut self.numeric_constants)
    }

    /// Util function to get the index of the provided numeric constant as an [`u8`] value if
    /// possible.
    pub(super) fn try_from_numeric_constant_as_u8(
        &mut self,
        constant: NumericConstant,
    ) -> Option<u8> {
        Self::try_adding_constant_as_u8(constant, &mut self.numeric_constants)
    }

    /// Util internal function to add a constant in a vector of constant if this one doesn't already
    /// contain an equivalent one. The function return the index of the constant in the vector. This
    /// function panics if the number of constant is too high (over [`u16::MAX`]).
    fn get_or_add_constant<T: PartialEq>(constant: T, constant_vector: &mut Vec<T>) -> u16 {
        if let Some(index) = constant_vector.iter().position(|e| e == &constant) {
            index as u16
        } else {
            Self::add_constant(constant, constant_vector)
        }
    }

    /// Util function to add a constant value in the provided vector unconditionally, assert that
    /// the new vector size doesn't exceed the [`u16::MAX`] limit, and return the recently added
    /// constant index.
    fn add_constant<T>(constant: T, constant_vector: &mut Vec<T>) -> u16 {
        constant_vector.push(constant);
        assert!(constant_vector.len() <= u16::MAX as usize, "Too many constants");
        (constant_vector.len() - 1) as u16
    }

    /// Util internal function to try adding a constant element in the provided vector if it is not
    /// already in it. There are several possibilities:
    ///   - If the constant is not in the vector and its size is lower than [`u8::MAX`], then the
    ///     element is added in the vector and the function returns this new index.
    ///   - If the constant is already in the vector and its index is lower than [`u8::MAX`], then
    ///     this index is returned.
    ///   - In all other cases, the vector isn't modified and [`None`] is returned.
    fn try_adding_constant_as_u8<T: PartialEq>(
        constant: T,
        constant_vector: &mut Vec<T>,
    ) -> Option<u8> {
        if let Some(index) = constant_vector.iter().position(|e| e == &constant) {
            u8::try_from(index).ok()
        } else {
            if constant_vector.len() < u8::MAX as usize {
                constant_vector.push(constant);
                Some((constant_vector.len() - 1) as u8)
            } else {
                None
            }
        }
    }
}

/// This type represents a range of slots, bounds included.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct SlotRange {
    pub(super) first: u8,
    pub(super) last: u8,
}

impl SlotRange {
    /// Create a new slot range object.
    pub fn new(first: u8, last: u8) -> Self {
        Self { first, last }
    }

    /// Get a standard range from this slot range to iterate over all slots in the range.
    fn as_range(&self) -> Range<u8> {
        self.first..self.last + 1
    }

    /// Get the count slots in this range
    pub fn count(&self) -> u8 {
        self.last - self.first + 1
    }

    /// Create a new slot range from an existing one by providing offsets.
    pub fn sub_range(&self, start_offset: Option<u8>, end_offset: Option<u8>) -> SlotRange {
        // Get bounds of the new range
        let first = start_offset.unwrap_or(0) + self.first;
        let last = end_offset.map(|i| self.first + i).unwrap_or(self.last);

        // Ensure the bounds are in the range
        assert!(first <= self.last, "Invalid sub-range creation");
        assert!(last <= self.last, "Invalid sub-range creation");

        // Ensure new bounds are sound
        assert!(first <= last, "Invalid sub-range creation");

        // Finally return the new range
        Self::new(first, last)
    }
}

/// Information related to a local binding.
#[derive(Debug, Clone)]
pub(super) struct LocalBindingInfo {
    /// A label corresponding to the instruction from which this local is available.
    pub(super) birth_label: Label,

    /// The slot the local value is bound to.
    pub(super) slot: u8,
}

impl LocalBindingInfo {
    fn new(birth_label: Label, slot: u8) -> Self {
        Self { birth_label, slot }
    }
}

/// This type represents debug information for a local value.
#[derive(Debug, Clone)]
pub(super) struct LocalDebugInfo {
    /// A label corresponding to the instruction from which this local is available.
    pub(super) birth_label: Label,

    /// A label corresponding to the instruction from which this local isn't available anymore.
    pub(super) death_label: Label,
}

impl LocalDebugInfo {
    fn new(birth_label: Label, death_label: Label) -> Self {
        Self { birth_label, death_label }
    }
}

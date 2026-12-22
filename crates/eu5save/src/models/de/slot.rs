/// The position of an ID in a database that the game lists by slot.
///
/// The low 24 bits of such an ID are its slot. The high 8 bits tell the entry
/// from earlier ones in the same slot, so the IDs do not ascend. A database
/// that drops slots needs the search.
pub fn slot_position<T: Copy + PartialEq>(ids: &[T], id: T, value: u32) -> Option<usize> {
    let slot = (value & 0x00ff_ffff) as usize;
    if ids.get(slot) == Some(&id) {
        return Some(slot);
    }
    ids.iter().position(|x| *x == id)
}

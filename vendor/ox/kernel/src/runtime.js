// Js_of_ocaml runtime support for ox_kernel.

///////////// Block indices
// In bytecode, JSOO, and WASM, valid block indices are represented as tag-0
// blocks containing the sequence of field positions.
//
// On JSOO, blocks are arrays whose [0] element is the tag and whose subsequent
// elements are the fields.
//
// For more information on block indices and their bytecode representation, see
// https://github.com/oxcaml/oxcaml/blob/main/jane/doc/extensions/_03-unboxed-types/03-block-indices.md#representation-of-block-indices
//
// We additionally adopt the convention in JSOO that indices with a non-zero
// tag are special --- the tag tells us how to perform the indexing:
//
// - Invalid indices produced by manipulating the null pointer or attempting
//   to advance a length-0 block index (one where the sequence of field
//   positions is empty, e.g. the one typically produced by
//   [ox_get_initial_idx] below) are represented as a tag-1 block whose only
//   field is the number of times the pointer has been advanced. Reads/writes
//   from/to such an index raise.
// - A tag-2 (resp. tag-3, tag-4) block [tag, offset] represents an index to
//   position [offset] of a string (resp. bytes, bigarray). The tag tells us
//   how to perform the indexing into the base value. Such indices are only
//   created as part of generic ("fat") pointers whose base value is the
//   string (resp. bytes, bigarray) itself; in particular, external pointers
//   (which have no base value) never contain them.
//
// Our motivation for permitting a representation of these invalid indices is
// that pointers should generally be safe to create and manipulate, and the
// only points of unsafety should be reads and writes.
//
// Our motivation for permitting string-like indices is to allow slices backed
// by strings, bytes, and bigstrings on JSOO, as they are on native.


// Requires: caml_equal
// Provides: ox_idx_equal const (const, const)
function ox_idx_equal(a, b) {
  return caml_equal(a, b);
}

// Requires: caml_failwith
// Provides: ox_idx_last_component const (const)
function ox_idx_last_component(idx) {
  // The field offset or string index for valid indices, or the advance count
  // for invalid (tag-1) ones.
  //
  // Comparisons of these values are only meaningful for indices with exactly
  // one offset, so we assert that the index has exactly one.
  //
  // Once unboxed arrays are allowed inside other structures, the requirement
  // will instead be that there is a shared prefix between the two indices
  // being compared, which differ only in their final offset.
  if (idx.length != 2)
    caml_failwith("ox_idx_last_component: expected an index with exactly one offset");
  return idx[1];
}

// Provides: ox_null_offset
function ox_null_offset() {
  // The offset that corresponds to the null ponter has tag 1 and field 0: it
  // is an invalid index that has never been advanced.
  var idx = new Array(2);
  idx[0] = 1;
  idx[1] = 0;
  return idx
}

// Provides: ox_idx_advance const (const, const)
function ox_idx_advance(idx, by) {
  var depth = idx.length - 1;
  if (depth <= 0) {
    var idx = new Array(2);
    idx[0] = 1;
    idx[1] = 1;
    return idx;
  }
  else /* depth > 0 */ {
    // Note that this handles every tag correctly: for valid (tag-0) block
    // indices, we advance the deepest field position; for invalid (tag-1)
    // indices, we bump the count of advances; and for string-like (tag-2,
    // tag-3, tag-4) indices, we advance the offset.
    var block = idx.slice();
    block[depth] = idx[depth] + by;
    return block;
  }
}

// Provides: ox_string_idx const
function ox_string_idx() {
  // A tag-2 block [2, 0]: an index pointing at byte 0 of the string that is
  // the base value of the enclosing pointer.
  var idx = new Array(2);
  idx[0] = 2;
  idx[1] = 0;
  return idx;
}

// Provides: ox_bytes_idx const
function ox_bytes_idx() {
  // A tag-3 block [3, 0]: an index pointing at byte 0 of the bytes that is
  // the base value of the enclosing pointer.
  var idx = new Array(2);
  idx[0] = 3;
  idx[1] = 0;
  return idx;
}

// Provides: ox_bigarray1_idx const
function ox_bigarray1_idx() {
  // A tag-4 block [4, 0]: an index pointing at element 0 of the
  // one-dimensional bigarray that is the base value of the enclosing pointer.
  var idx = new Array(2);
  idx[0] = 4;
  idx[1] = 0;
  return idx;
}

// Provides: ox_get_initial_idx const (const)
function ox_get_initial_idx(block) {
  if (block.length != 2) {
    // On bytecode, most types [t] satisfy [t = t#]. The block index [idx] that
    // can give us a [t# ptr] from a [t] is therefore the one for which
    // [get t idx] does nothing and returns the original [t]; namely, the empty
    // array.
    var idx = new Array(1);
    idx[0] = 0;
    return idx;
  }
  else /* block.length == 2 */ {
    // However, unboxed one-field blocks (both blocks corresponding to records
    // defined with the [[@@unboxed]] attribute and the [t#] that corresponds
    // to some boxed one-field [t]) are actually unboxed in bytecode --- this
    // is to ensure compatibility with the upstream [[@@unboxed]] attribute.
    // This means that on bytecode, for a [t] that has one field, [t#] is the
    // same as the field alone.
    //
    // For example, consider:
    // {[
    // type t = { x : a }
    // ]}
    //
    // Since [t#] in this case is identical with the only field [x], the block
    // index that can give us a [t# ptr] is the same as the one that would give
    // us an [a ptr] via [.x]. That index should just read the first field, and
    // corresponds to the array [[ 0 ]].
    var idx = new Array(2);
    idx[0] = 0;
    idx[1] = 0;
    return idx;
  }
}

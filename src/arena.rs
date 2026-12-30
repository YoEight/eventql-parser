use crate::typing::{ArgsRef, FunArgs, Record, Type, TypeRef};
use crate::{Attrs, ExprKey, ExprPtr, ExprRef, Field, RecRef, StrRef, Value, VecRef};
use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};
use serde::Serialize;
use std::collections::hash_map::Entry;
use std::hash::BuildHasher;
use std::ops::Range;
use unicase::Ascii;

const MAX_POOLED_RECORD_MAPS: usize = 32;

#[derive(Debug, Clone, Serialize)]
pub(crate) struct Slot<T> {
    pub(crate) generation: u32,
    pub(crate) value: T,
}

#[derive(Debug, Clone, Copy, Serialize)]
struct StrSpan {
    start: u32,
    len: u32,
    #[serde(skip_serializing)]
    hash: u64,
    #[serde(skip_serializing)]
    nocase: bool,
}

#[derive(Debug, Clone, Serialize)]
enum StrBucket {
    One(StrRef),
    Many(Vec<StrRef>),
}

impl StrBucket {
    #[inline]
    fn as_slice(&self) -> &[StrRef] {
        match self {
            Self::One(sr) => std::slice::from_ref(sr),
            Self::Many(vec) => vec.as_slice(),
        }
    }

    fn push(&mut self, sr: StrRef) {
        match self {
            Self::One(first) => {
                *self = Self::Many(vec![*first, sr]);
            }
            Self::Many(vec) => vec.push(sr),
        }
    }

    fn retain_below(&mut self, offset: usize) -> bool {
        match self {
            Self::One(sr) => sr.idx < offset,
            Self::Many(vec) => {
                vec.retain(|sr| sr.idx < offset);
                !vec.is_empty()
            }
        }
    }
}

/// An arena-based allocator for interning strings into a single contiguous buffer.
///
/// Deduplicates strings with full equality verification on hash buckets, supports
/// both case-sensitive and ASCII case-insensitive lookups, and tracks generations
/// so freed handles cannot silently alias newer strings.
#[derive(Default, Serialize)]
pub(crate) struct StringArena<H = FxBuildHasher> {
    #[serde(skip_serializing)]
    hasher: H,

    generation: u32,
    offset: usize,
    #[serde(skip_serializing)]
    buf_offset: usize,

    exact_cache: FxHashMap<u64, StrBucket>,
    nocase_cache: FxHashMap<u64, StrBucket>,
    buf: String,
    slots: Vec<Slot<StrSpan>>,
}

impl<H: BuildHasher> StringArena<H> {
    pub fn reserve_for_stdlib(&mut self, bytes: usize, entries: usize) {
        self.buf.reserve(bytes);
        self.slots.reserve(entries);
        self.exact_cache.reserve(entries / 2);
        self.nocase_cache.reserve(entries);
    }

    pub fn freeze(&mut self) {
        self.offset = self.slots.len();
        self.buf_offset = self.buf.len();
        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    pub fn free_space(&mut self) {
        if self.slots.len() > self.offset {
            let offset = self.offset;
            for slot in self.slots.drain(offset..) {
                let cache = if slot.value.nocase {
                    &mut self.nocase_cache
                } else {
                    &mut self.exact_cache
                };
                if let Entry::Occupied(mut entry) = cache.entry(slot.value.hash)
                    && !entry.get_mut().retain_below(offset)
                {
                    entry.remove();
                }
            }
            self.buf.truncate(self.buf_offset);
        }

        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    #[inline]
    fn span_str(&self, span: StrSpan) -> &str {
        let start = span.start as usize;
        &self.buf[start..start + span.len as usize]
    }

    /// Interns a string with exact case matching and returns its [`StrRef`].
    #[inline]
    pub fn alloc(&mut self, value: &str) -> StrRef {
        let exact_hash = self.hasher.hash_one(value);
        if let Some(bucket) = self.exact_cache.get(&exact_hash) {
            for &sr in bucket.as_slice() {
                if self.span_str(self.slots[sr.idx].value) == value {
                    return sr;
                }
            }
        }

        let start = u32::try_from(self.buf.len()).expect("string arena buffer exceeded u32::MAX");
        let len = u32::try_from(value.len()).expect("interned string exceeded u32::MAX");
        self.buf.push_str(value);

        let key = StrRef {
            idx: self.slots.len(),
            generation: self.generation,
        };
        self.slots.push(Slot {
            generation: self.generation,
            value: StrSpan {
                start,
                len,
                hash: exact_hash,
                nocase: false,
            },
        });
        match self.exact_cache.entry(exact_hash) {
            Entry::Occupied(mut entry) => entry.get_mut().push(key),
            Entry::Vacant(entry) => {
                entry.insert(StrBucket::One(key));
            }
        }

        key
    }

    /// Interns a string using ASCII case-insensitive matching.
    ///
    /// Two strings that differ only in ASCII case resolve to the same [`StrRef`].
    /// The original casing of the first insertion is preserved.
    #[inline]
    pub fn alloc_no_case(&mut self, value: &str) -> StrRef {
        let nocase_hash = self.hasher.hash_one(Ascii::new(value));
        if let Some(bucket) = self.nocase_cache.get(&nocase_hash) {
            for &sr in bucket.as_slice() {
                if self
                    .span_str(self.slots[sr.idx].value)
                    .eq_ignore_ascii_case(value)
                {
                    return sr;
                }
            }
        }

        let start = u32::try_from(self.buf.len()).expect("string arena buffer exceeded u32::MAX");
        let len = u32::try_from(value.len()).expect("interned string exceeded u32::MAX");
        self.buf.push_str(value);

        let key = StrRef {
            idx: self.slots.len(),
            generation: self.generation,
        };
        self.slots.push(Slot {
            generation: self.generation,
            value: StrSpan {
                start,
                len,
                hash: nocase_hash,
                nocase: true,
            },
        });
        match self.nocase_cache.entry(nocase_hash) {
            Entry::Occupied(mut entry) => entry.get_mut().push(key),
            Entry::Vacant(entry) => {
                entry.insert(StrBucket::One(key));
            }
        }

        key
    }

    /// Looks up a previously interned exact-case string (such as a record field name,
    /// string literal, or subject pattern).
    #[inline]
    pub fn str_ref(&self, value: &str) -> Option<StrRef> {
        let exact_hash = self.hasher.hash_one(value);
        if let Some(bucket) = self.exact_cache.get(&exact_hash) {
            for &sr in bucket.as_slice() {
                if self.span_str(self.slots[sr.idx].value) == value {
                    return Some(sr);
                }
            }
        }

        None
    }

    /// Looks up a previously interned string using ASCII case-insensitive matching.
    #[inline]
    pub fn str_ref_no_case(&self, value: &str) -> Option<StrRef> {
        let nocase_hash = self.hasher.hash_one(Ascii::new(value));
        if let Some(bucket) = self.nocase_cache.get(&nocase_hash) {
            for &sr in bucket.as_slice() {
                if self
                    .span_str(self.slots[sr.idx].value)
                    .eq_ignore_ascii_case(value)
                {
                    return Some(sr);
                }
            }
        }

        None
    }

    /// Retrieves the string associated with the given [`StrRef`].
    ///
    /// # Panics
    ///
    /// Panics if the [`StrRef`] is out of bounds or belongs to a freed arena generation.
    #[inline]
    pub fn get(&self, key: StrRef) -> &str {
        let slot = self
            .slots
            .get(key.idx)
            .expect("invalid StrRef index out of bounds");
        assert_eq!(
            slot.generation, key.generation,
            "stale StrRef from a freed arena generation"
        );
        self.span_str(slot.value)
    }
}

/// An expression node stored in the [`Arena`].
///
/// Combines the expression's metadata ([`Attrs`]) with its actual content ([`Value`]).
#[derive(Debug, Clone, Copy, Serialize)]
pub struct Expr {
    /// Metadata including source position.
    pub attrs: Attrs,
    /// The kind and content of this expression.
    pub value: Value,
}

#[derive(Debug, Clone, Copy, Serialize)]
struct PoolRange {
    start: u32,
    len: u32,
}

/// An arena-based allocator for EventQL expressions backed by flat pools.
#[derive(Default, Serialize)]
pub(crate) struct ExprArena {
    #[serde(skip_serializing)]
    hasher: FxBuildHasher,

    generation: u32,
    expr_offset: usize,
    vec_offset: usize,
    vec_items_offset: usize,
    rec_offset: usize,
    rec_fields_offset: usize,

    exprs: Vec<Slot<Expr>>,
    #[serde(skip_serializing)]
    expr_heights: Vec<u16>,
    vecs: Vec<Slot<PoolRange>>,
    vec_items: Vec<ExprRef>,
    recs: Vec<Slot<PoolRange>>,
    rec_fields: Vec<Field>,
    #[serde(skip_serializing)]
    scratch_exprs: Vec<ExprRef>,
    #[serde(skip_serializing)]
    scratch_fields: Vec<Field>,
}

impl ExprArena {
    pub fn freeze(&mut self) {
        self.expr_offset = self.exprs.len();
        self.vec_offset = self.vecs.len();
        self.vec_items_offset = self.vec_items.len();
        self.rec_offset = self.recs.len();
        self.rec_fields_offset = self.rec_fields.len();
        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    pub fn free_space(&mut self) {
        self.exprs.truncate(self.expr_offset);
        self.expr_heights.truncate(self.expr_offset);
        self.vecs.truncate(self.vec_offset);
        self.vec_items.truncate(self.vec_items_offset);
        self.recs.truncate(self.rec_offset);
        self.rec_fields.truncate(self.rec_fields_offset);
        self.scratch_exprs.clear();
        self.scratch_fields.clear();
        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    #[inline]
    pub fn reserve_for_tokens(&mut self, token_count: usize) {
        let needed = token_count / 2;
        if self.exprs.capacity() - self.exprs.len() < needed {
            self.exprs.reserve(needed);
            self.expr_heights.reserve(needed);
        }
    }

    #[inline]
    pub fn clear_scratch(&mut self) {
        self.scratch_exprs.clear();
        self.scratch_fields.clear();
    }

    #[inline]
    pub fn scratch_expr_mark(&self) -> usize {
        self.scratch_exprs.len()
    }

    #[inline]
    pub fn push_scratch_expr(&mut self, expr: ExprRef) {
        self.scratch_exprs.push(expr);
    }

    #[inline]
    pub fn truncate_scratch_exprs(&mut self, mark: usize) {
        self.scratch_exprs.truncate(mark);
    }

    #[inline]
    pub fn commit_scratch_vec(&mut self, mark: usize) -> VecRef {
        let start =
            u32::try_from(self.vec_items.len()).expect("expression vector pool exceeded u32::MAX");
        let len = u32::try_from(self.scratch_exprs.len() - mark)
            .expect("expression list exceeded u32::MAX");
        self.vec_items
            .extend_from_slice(&self.scratch_exprs[mark..]);
        self.scratch_exprs.truncate(mark);

        let key = VecRef {
            idx: self.vecs.len(),
            generation: self.generation,
        };
        self.vecs.push(Slot {
            generation: self.generation,
            value: PoolRange { start, len },
        });
        key
    }

    #[inline]
    pub fn scratch_field_mark(&self) -> usize {
        self.scratch_fields.len()
    }

    #[inline]
    pub fn push_scratch_field(&mut self, field: Field) {
        self.scratch_fields.push(field);
    }

    #[inline]
    pub fn truncate_scratch_fields(&mut self, mark: usize) {
        self.scratch_fields.truncate(mark);
    }

    #[inline]
    pub fn commit_scratch_rec(&mut self, mark: usize) -> RecRef {
        let start =
            u32::try_from(self.rec_fields.len()).expect("record field pool exceeded u32::MAX");
        let len = u32::try_from(self.scratch_fields.len() - mark)
            .expect("record field list exceeded u32::MAX");
        self.rec_fields
            .extend_from_slice(&self.scratch_fields[mark..]);
        self.scratch_fields.truncate(mark);

        let key = RecRef {
            idx: self.recs.len(),
            generation: self.generation,
        };
        self.recs.push(Slot {
            generation: self.generation,
            value: PoolRange { start, len },
        });
        key
    }

    /// Allocates a new expression in the arena with its precomputed AST height.
    #[inline]
    pub fn alloc_with_height(&mut self, attrs: Attrs, value: Value, height: u16) -> ExprRef {
        let key = ExprKey(self.hasher.hash_one(value));
        let ptr = ExprPtr {
            idx: self.exprs.len(),
            generation: self.generation,
        };
        self.exprs.push(Slot {
            generation: self.generation,
            value: Expr { attrs, value },
        });
        self.expr_heights.push(height);

        ExprRef { key, ptr }
    }

    /// Returns the recorded AST height of an allocated expression.
    #[inline]
    pub fn height(&self, node_ref: ExprRef) -> usize {
        self.expr_heights
            .get(node_ref.ptr.idx)
            .copied()
            .unwrap_or(1) as usize
    }

    /// Retrieves a node from the arena using an [`ExprRef`].
    ///
    /// # Panics
    ///
    /// Panics if the [`ExprRef`] is out of bounds or belongs to a freed arena generation.
    #[inline]
    pub fn get(&self, node_ref: ExprRef) -> Expr {
        let slot = self
            .exprs
            .get(node_ref.ptr.idx)
            .expect("invalid ExprRef index out of bounds");
        assert_eq!(
            slot.generation, node_ref.ptr.generation,
            "stale ExprRef from a freed arena generation"
        );
        slot.value
    }

    /// Allocates a vector of expression references and returns a [`VecRef`] handle.
    #[allow(dead_code)]
    pub fn alloc_vec(&mut self, values: Vec<ExprRef>) -> VecRef {
        let start =
            u32::try_from(self.vec_items.len()).expect("expression vector pool exceeded u32::MAX");
        let len = u32::try_from(values.len()).expect("expression list exceeded u32::MAX");
        self.vec_items.extend_from_slice(&values);
        let key = VecRef {
            idx: self.vecs.len(),
            generation: self.generation,
        };
        self.vecs.push(Slot {
            generation: self.generation,
            value: PoolRange { start, len },
        });

        key
    }

    /// Allocates a vector of record fields and returns a [`RecRef`] handle.
    #[allow(dead_code)]
    pub fn alloc_rec(&mut self, values: Vec<Field>) -> RecRef {
        let start =
            u32::try_from(self.rec_fields.len()).expect("record field pool exceeded u32::MAX");
        let len = u32::try_from(values.len()).expect("record field list exceeded u32::MAX");
        self.rec_fields.extend_from_slice(&values);
        let key = RecRef {
            idx: self.recs.len(),
            generation: self.generation,
        };
        self.recs.push(Slot {
            generation: self.generation,
            value: PoolRange { start, len },
        });

        key
    }

    /// Returns the slice of expression references for the given [`VecRef`].
    #[inline]
    pub fn vec(&self, ptr: VecRef) -> &[ExprRef] {
        let slot = self
            .vecs
            .get(ptr.idx)
            .expect("invalid VecRef index out of bounds");
        assert_eq!(
            slot.generation, ptr.generation,
            "stale VecRef from a freed arena generation"
        );
        let start = slot.value.start as usize;
        &self.vec_items[start..start + slot.value.len as usize]
    }

    /// Returns the expression reference at index `idx` within the given [`VecRef`].
    #[inline]
    pub fn vec_get(&self, ptr: VecRef, idx: usize) -> ExprRef {
        self.vec(ptr)[idx]
    }

    /// Returns an iterator over valid indices for the given [`VecRef`].
    #[inline]
    pub fn vec_idxes(&self, ptr: VecRef) -> Range<usize> {
        0..self.vec(ptr).len()
    }

    /// Returns the slice of fields for the given [`RecRef`].
    #[inline]
    pub fn rec(&self, ptr: RecRef) -> &[Field] {
        let slot = self
            .recs
            .get(ptr.idx)
            .expect("invalid RecRef index out of bounds");
        assert_eq!(
            slot.generation, ptr.generation,
            "stale RecRef from a freed arena generation"
        );
        let start = slot.value.start as usize;
        &self.rec_fields[start..start + slot.value.len as usize]
    }

    /// Returns the field at index `idx` within the given [`RecRef`].
    #[inline]
    pub fn rec_get(&self, ptr: RecRef, idx: usize) -> Field {
        self.rec(ptr)[idx]
    }

    /// Returns an iterator over valid indices for the given [`RecRef`].
    #[inline]
    pub fn rec_idxes(&self, ptr: RecRef) -> Range<usize> {
        0..self.rec(ptr).len()
    }
}

#[derive(Debug, Clone, Serialize)]
enum ArgsBucket {
    One(ArgsRef),
    Many(Vec<ArgsRef>),
}

impl ArgsBucket {
    #[inline]
    fn as_slice(&self) -> &[ArgsRef] {
        match self {
            Self::One(ar) => std::slice::from_ref(ar),
            Self::Many(vec) => vec.as_slice(),
        }
    }

    fn push(&mut self, ar: ArgsRef) {
        match self {
            Self::One(first) => {
                *self = Self::Many(vec![*first, ar]);
            }
            Self::Many(vec) => vec.push(ar),
        }
    }

    fn retain_below(&mut self, offset: usize) -> bool {
        match self {
            Self::One(ar) => ar.idx < offset,
            Self::Many(vec) => {
                vec.retain(|ar| ar.idx < offset);
                !vec.is_empty()
            }
        }
    }
}

#[derive(Debug, Clone, Serialize)]
pub(crate) struct RecordSlot {
    pub(crate) fields: FxHashMap<StrRef, Type>,
    pub(crate) open: bool,
    #[serde(skip_serializing)]
    pub(crate) parents: Vec<usize>,
}

/// An arena-based allocator for type information.
///
/// Stores and deduplicates types, record definitions, and function argument lists.
/// Supports freezing to mark a baseline and freeing types allocated after the baseline.
#[derive(Default, Serialize)]
pub(crate) struct TypeArena<H = FxBuildHasher> {
    #[serde(skip_serializing)]
    args_hasher: H,

    generation: u32,
    mutation_epoch: u64,
    type_offset: usize,
    pub(crate) rec_offset: usize,
    args_offset: usize,
    #[serde(skip_serializing)]
    arg_types_offset: usize,

    dedup_types: FxHashMap<Type, TypeRef>,
    dedup_args: FxHashMap<u64, ArgsBucket>,
    types: Vec<Slot<Type>>,
    pub(crate) records: Vec<Slot<RecordSlot>>,
    #[serde(skip_serializing)]
    record_pool: Vec<FxHashMap<StrRef, Type>>,
    args: Vec<Slot<PoolRange>>,
    arg_types: Vec<Type>,
    pub(crate) null_record_fields: rustc_hash::FxHashSet<(usize, StrRef)>,
    pub(crate) null_array_types: rustc_hash::FxHashSet<usize>,
    null_array_ref: Option<TypeRef>,
    #[serde(skip_serializing)]
    pub(crate) dirty_records: Vec<usize>,
}

#[inline]
fn is_composite_type(tpe: Type) -> bool {
    matches!(tpe, Type::Record(_) | Type::Array(_) | Type::App { .. })
}

impl<H: BuildHasher> TypeArena<H> {
    pub fn reserve_for_stdlib(&mut self) {
        self.types.reserve(16);
        self.dedup_types.reserve(16);
        self.args.reserve(16);
        self.arg_types.reserve(32);
        self.dedup_args.reserve(16);
        self.records.reserve(4);
    }

    /// Marks the current allocation state as the baseline.
    pub fn freeze(&mut self) {
        self.rec_offset = self.records.len();
        self.type_offset = self.types.len();
        self.args_offset = self.args.len();
        self.arg_types_offset = self.arg_types.len();
        self.dirty_records.clear();
        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    /// Frees types, records, and argument lists allocated after the last [`freeze`](TypeArena::freeze) call.
    pub fn free_space(&mut self) {
        let type_offset = self.type_offset;
        for slot in self.types.drain(type_offset..) {
            if let Entry::Occupied(entry) = self.dedup_types.entry(slot.value)
                && entry.get().idx >= type_offset
            {
                entry.remove();
            }
        }

        let rec_offset = self.rec_offset;
        for mut slot in self.records.drain(rec_offset..) {
            if self.record_pool.len() < MAX_POOLED_RECORD_MAPS {
                slot.value.fields.clear();
                self.record_pool.push(slot.value.fields);
            }
        }
        self.dirty_records.clear();
        if !self.null_record_fields.is_empty() {
            self.null_record_fields
                .retain(|&(rec_id, _)| rec_id < rec_offset);
        }
        if !self.null_array_types.is_empty() {
            self.null_array_types.retain(|&idx| idx < type_offset);
        }
        if self.null_array_ref.is_some_and(|r| r.idx >= type_offset) {
            self.null_array_ref = None;
        }

        if self.args.len() > self.args_offset {
            self.args.truncate(self.args_offset);
            self.arg_types.truncate(self.arg_types_offset);
            let args_offset = self.args_offset;
            self.dedup_args
                .retain(|_, bucket| bucket.retain_below(args_offset));
        }

        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    #[inline]
    pub fn take_record_map(&mut self, capacity: usize) -> FxHashMap<StrRef, Type> {
        let mut map = self.record_pool.pop().unwrap_or_default();
        if map.capacity() < capacity {
            map.reserve(capacity);
        }
        map
    }

    /// Registers a type and returns a deduplicated [`TypeRef`].
    #[inline]
    pub fn register_type(&mut self, tpe: Type) -> TypeRef {
        match self.dedup_types.entry(tpe) {
            Entry::Occupied(entry) => *entry.get(),
            Entry::Vacant(entry) => {
                let key = TypeRef {
                    idx: self.types.len(),
                    generation: self.generation,
                };
                self.types.push(Slot {
                    generation: self.generation,
                    value: tpe,
                });
                entry.insert(key);

                key
            }
        }
    }

    #[inline]
    pub fn mutation_epoch(&self) -> u64 {
        self.mutation_epoch
    }

    /// Deep-clones `tpe` only if it references any frozen baseline `Record` (`id < rec_offset`).
    #[inline]
    pub fn ensure_mutable_type(&mut self, tpe: Type) -> Type {
        if !is_composite_type(tpe) {
            return tpe;
        }
        if self.has_frozen_record(tpe) {
            self.alloc_type(tpe)
        } else {
            tpe
        }
    }

    fn has_frozen_record(&self, root: Type) -> bool {
        if !is_composite_type(root) {
            return false;
        }
        if let Type::Record(rec) = root {
            if rec.id < self.rec_offset {
                return true;
            }
            if !self.get_record(rec).values().any(|&v| is_composite_type(v)) {
                return false;
            }
        }

        let mut visited = FxHashSet::default();
        let mut stack = vec![root];
        while let Some(tpe) = stack.pop() {
            match tpe {
                Type::Record(rec) => {
                    if rec.id < self.rec_offset {
                        return true;
                    }
                    if visited.insert(rec.id) {
                        for &v in self.get_record(rec).values() {
                            if is_composite_type(v) {
                                stack.push(v);
                            }
                        }
                    }
                }
                Type::Array(elem) => {
                    let inner = self.get_type(elem);
                    if is_composite_type(inner) {
                        stack.push(inner);
                    }
                }
                Type::App { args, result, .. } => {
                    for &arg in self.get_args(args.values) {
                        if is_composite_type(arg) {
                            stack.push(arg);
                        }
                    }
                    let res = self.get_type(result);
                    if is_composite_type(res) {
                        stack.push(res);
                    }
                }
                _ => {}
            }
        }
        false
    }

    /// Returns `true` if `root` equals or transitively contains `Record` with `target_id` (iterative DAG occurs-check).
    pub fn type_references_record(&self, root: Type, target_id: usize) -> bool {
        if !is_composite_type(root) {
            return false;
        }
        if let Type::Record(rec) = root {
            if rec.id == target_id {
                return true;
            }
            if !self.get_record(rec).values().any(|&v| is_composite_type(v)) {
                return false;
            }
        }

        let mut visited = FxHashSet::default();
        let mut stack = vec![root];
        while let Some(tpe) = stack.pop() {
            match tpe {
                Type::Record(rec) => {
                    if rec.id == target_id {
                        return true;
                    }
                    if visited.insert(rec.id) {
                        for &v in self.get_record(rec).values() {
                            if is_composite_type(v) {
                                stack.push(v);
                            }
                        }
                    }
                }
                Type::Array(elem) => {
                    let inner = self.get_type(elem);
                    if is_composite_type(inner) {
                        stack.push(inner);
                    }
                }
                Type::App { args, result, .. } => {
                    for &arg in self.get_args(args.values) {
                        if is_composite_type(arg) {
                            stack.push(arg);
                        }
                    }
                    let res = self.get_type(result);
                    if is_composite_type(res) {
                        stack.push(res);
                    }
                }
                _ => {}
            }
        }
        false
    }

    /// Allocates a deep, independent copy of a type (preserving internal `Record` DAG sharing)
    /// so per-query type inference cannot mutate baseline or sibling record definitions.
    #[inline]
    pub fn alloc_type(&mut self, tpe: Type) -> Type {
        if !is_composite_type(tpe) {
            return tpe;
        }
        let mut memo = FxHashMap::default();
        self.alloc_type_inner(tpe, &mut memo)
    }

    fn alloc_type_inner(&mut self, tpe: Type, memo: &mut FxHashMap<usize, Record>) -> Type {
        match tpe {
            Type::Record(rec) => {
                if let Some(&cloned_rec) = memo.get(&rec.id) {
                    return Type::Record(cloned_rec);
                }

                let is_open = self.is_record_open(rec);
                let has_composite = self.get_record(rec).values().any(|&v| is_composite_type(v));
                let has_nulls = !self.null_record_fields.is_empty();

                if !has_composite && !has_nulls {
                    let mut cloned_map = self.record_pool.pop().unwrap_or_default();
                    cloned_map.clone_from(self.get_record(rec));

                    let new_id = self.records.len();
                    let key = Record {
                        id: new_id,
                        generation: self.generation,
                        open: is_open,
                    };
                    self.records.push(Slot {
                        generation: self.generation,
                        value: RecordSlot {
                            fields: cloned_map,
                            open: is_open,
                            parents: Vec::new(),
                        },
                    });
                    memo.insert(rec.id, key);
                    return Type::Record(key);
                }

                let fields: Vec<(StrRef, Type)> =
                    self.get_record(rec).iter().map(|(&k, &v)| (k, v)).collect();

                let mut cloned_map = self.take_record_map(fields.len());
                let mut null_keys = Vec::new();
                let mut composite_vals = Vec::new();
                for (k, v) in fields {
                    if has_nulls && self.null_record_fields.contains(&(rec.id, k)) {
                        null_keys.push(k);
                    }
                    let cloned_v = self.alloc_type_inner(v, memo);
                    if is_composite_type(cloned_v) {
                        composite_vals.push(cloned_v);
                    }
                    cloned_map.insert(k, cloned_v);
                }

                let new_id = self.records.len();
                let key = Record {
                    id: new_id,
                    generation: self.generation,
                    open: is_open,
                };
                self.records.push(Slot {
                    generation: self.generation,
                    value: RecordSlot {
                        fields: cloned_map,
                        open: is_open,
                        parents: Vec::new(),
                    },
                });
                for val in composite_vals {
                    self.link_child_records(new_id, val);
                }
                for k in null_keys {
                    self.null_record_fields.insert((new_id, k));
                }
                memo.insert(rec.id, key);

                Type::Record(key)
            }
            Type::Array(elem_ref) => {
                if self.null_array_types.contains(&elem_ref.idx) {
                    return self.alloc_null_array();
                }
                let elem = self.get_type(elem_ref);
                if !is_composite_type(elem) {
                    return Type::Array(elem_ref);
                }
                let cloned_elem = self.alloc_type_inner(elem, memo);
                Type::Array(self.register_type(cloned_elem))
            }
            Type::App {
                args,
                result,
                aggregate,
            } => {
                let arg_vec: Vec<Type> = self.get_args(args.values).to_vec();
                let mut cloned_args = Vec::with_capacity(arg_vec.len());
                for arg in arg_vec {
                    cloned_args.push(self.alloc_type_inner(arg, memo));
                }
                let res_tpe = self.get_type(result);
                let cloned_res = self.alloc_type_inner(res_tpe, memo);

                Type::App {
                    args: FunArgs {
                        values: self.alloc_args(&cloned_args),
                        needed: args.needed,
                    },
                    result: self.register_type(cloned_res),
                    aggregate,
                }
            }
            other => other,
        }
    }

    /// Creates an array type containing elements of the given type.
    #[inline]
    pub fn alloc_array_of(&mut self, tpe: Type) -> Type {
        Type::Array(self.register_type(tpe))
    }

    /// Allocates or reuses the canonical array type representing a non-empty array literal of `NULL` elements.
    pub fn alloc_null_array(&mut self) -> Type {
        if let Some(key) = self.null_array_ref {
            return Type::Array(key);
        }
        let idx = self.types.len();
        let key = TypeRef {
            idx,
            generation: self.generation,
        };
        self.types.push(Slot {
            generation: self.generation,
            value: Type::Unspecified,
        });
        self.null_array_types.insert(idx);
        self.null_array_ref = Some(key);
        Type::Array(key)
    }

    fn link_child_records(&mut self, parent_id: usize, root_val: Type) {
        if parent_id < self.rec_offset || !is_composite_type(root_val) {
            return;
        }
        if let Type::Record(child) = root_val {
            if child.id >= self.rec_offset {
                let parents = &mut self.records[child.id].value.parents;
                if !parents.contains(&parent_id) {
                    parents.push(parent_id);
                }
            }
            return;
        }

        let mut stack = vec![root_val];
        while let Some(tpe) = stack.pop() {
            match tpe {
                Type::Record(child) => {
                    if child.id >= self.rec_offset {
                        let parents = &mut self.records[child.id].value.parents;
                        if !parents.contains(&parent_id) {
                            parents.push(parent_id);
                        }
                    }
                }
                Type::Array(elem) => {
                    let inner = self.get_type(elem);
                    if is_composite_type(inner) {
                        stack.push(inner);
                    }
                }
                Type::App { args, result, .. } => {
                    for &arg in self.get_args(args.values) {
                        if is_composite_type(arg) {
                            stack.push(arg);
                        }
                    }
                    let res = self.get_type(result);
                    if is_composite_type(res) {
                        stack.push(res);
                    }
                }
                _ => {}
            }
        }
    }

    /// Allocates a new closed record type from a map of field names to types.
    pub fn alloc_record(&mut self, record: FxHashMap<StrRef, Type>) -> Record {
        let new_id = self.records.len();
        let key = Record {
            id: new_id,
            generation: self.generation,
            open: false,
        };
        let has_composite = record.values().any(|&v| is_composite_type(v));
        let composite_vals: Vec<Type> = if has_composite && new_id >= self.rec_offset {
            record
                .values()
                .copied()
                .filter(|&v| is_composite_type(v))
                .collect()
        } else {
            Vec::new()
        };
        self.records.push(Slot {
            generation: self.generation,
            value: RecordSlot {
                fields: record,
                open: false,
                parents: Vec::new(),
            },
        });
        for val in composite_vals {
            self.link_child_records(new_id, val);
        }
        key
    }

    /// Allocates a new open record type from a map of field names to types.
    pub fn alloc_open_record(&mut self, record: FxHashMap<StrRef, Type>) -> Record {
        let new_id = self.records.len();
        let key = Record {
            id: new_id,
            generation: self.generation,
            open: true,
        };
        let has_composite = record.values().any(|&v| is_composite_type(v));
        let composite_vals: Vec<Type> = if has_composite && new_id >= self.rec_offset {
            record
                .values()
                .copied()
                .filter(|&v| is_composite_type(v))
                .collect()
        } else {
            Vec::new()
        };
        self.records.push(Slot {
            generation: self.generation,
            value: RecordSlot {
                fields: record,
                open: true,
                parents: Vec::new(),
            },
        });
        for val in composite_vals {
            self.link_child_records(new_id, val);
        }
        key
    }

    /// Allocates a collision-checked deduplicated list of function argument types.
    pub fn alloc_args(&mut self, args: &[Type]) -> ArgsRef {
        let hash = self.args_hasher.hash_one(args);
        if let Some(bucket) = self.dedup_args.get(&hash) {
            for &ar in bucket.as_slice() {
                if self.get_args(ar) == args {
                    return ar;
                }
            }
        }

        let start =
            u32::try_from(self.arg_types.len()).expect("argument type pool exceeded u32::MAX");
        let len = u32::try_from(args.len()).expect("argument list exceeded u32::MAX");
        self.arg_types.extend_from_slice(args);

        let key = ArgsRef {
            idx: self.args.len(),
            generation: self.generation,
        };
        self.args.push(Slot {
            generation: self.generation,
            value: PoolRange { start, len },
        });
        match self.dedup_args.entry(hash) {
            Entry::Occupied(mut entry) => entry.get_mut().push(key),
            Entry::Vacant(entry) => {
                entry.insert(ArgsBucket::One(key));
            }
        }

        key
    }

    /// Retrieves the type for the given [`TypeRef`].
    #[inline]
    pub fn get_type(&self, key: TypeRef) -> Type {
        let slot = self
            .types
            .get(key.idx)
            .expect("invalid TypeRef index out of bounds");
        assert_eq!(
            slot.generation, key.generation,
            "stale TypeRef from a freed arena generation"
        );
        slot.value
    }

    /// Returns the field map for the given record.
    #[inline]
    pub fn get_record(&self, key: Record) -> &FxHashMap<StrRef, Type> {
        let slot = self
            .records
            .get(key.id)
            .expect("invalid Record index out of bounds");
        assert_eq!(
            slot.generation, key.generation,
            "stale Record handle from a freed arena generation"
        );
        &slot.value.fields
    }

    /// Returns whether `key` is currently an open (extensible) record in the arena.
    #[inline]
    pub fn is_record_open(&self, key: Record) -> bool {
        let slot = self
            .records
            .get(key.id)
            .expect("invalid Record index out of bounds");
        assert_eq!(
            slot.generation, key.generation,
            "stale Record handle from a freed arena generation"
        );
        slot.value.open
    }

    /// Closes an open record so subsequent accesses to undeclared fields are rejected.
    pub fn close_record(&mut self, record: Record) {
        assert!(
            record.id >= self.rec_offset,
            "attempted to close a frozen baseline Record"
        );
        let slot = self
            .records
            .get_mut(record.id)
            .expect("invalid Record index out of bounds");
        assert_eq!(
            slot.generation, record.generation,
            "stale Record handle from a freed arena generation"
        );
        if slot.value.open {
            slot.value.open = false;
            self.mutation_epoch += 1;
        }
    }

    /// Returns the argument type slice for the given [`ArgsRef`].
    #[inline]
    pub fn get_args(&self, key: ArgsRef) -> &[Type] {
        let slot = self
            .args
            .get(key.idx)
            .expect("invalid ArgsRef index out of bounds");
        assert_eq!(
            slot.generation, key.generation,
            "stale ArgsRef from a freed arena generation"
        );
        let start = slot.value.start as usize;
        &self.arg_types[start..start + slot.value.len as usize]
    }

    /// Returns an iterator over valid indices for the given [`ArgsRef`].
    #[inline]
    pub fn args_idxes(&self, key: ArgsRef) -> Range<usize> {
        0..self.get_args(key).len()
    }

    /// Returns the argument type at index `idx` for the given [`ArgsRef`].
    #[inline]
    pub fn args_get(&self, key: ArgsRef, idx: usize) -> Type {
        self.get_args(key)[idx]
    }

    /// Returns the type of a field in the given record, or `None` if the field doesn't exist.
    #[inline]
    pub fn record_get(&self, record: Record, field: StrRef) -> Option<Type> {
        self.get_record(record).get(&field).copied()
    }

    /// Checks whether two records have the exact same set of field names.
    pub fn records_have_same_keys(&self, rec_a: Record, rec_b: Record) -> bool {
        let rec_a = self.get_record(rec_a);
        let rec_b = self.get_record(rec_b);

        if rec_a.len() != rec_b.len() {
            return false;
        }

        rec_b.keys().all(|bk| rec_a.contains_key(bk))
    }

    /// Creates an empty open record type using a pooled map when available.
    #[inline]
    pub fn instantiate_open_record(&mut self) -> Record {
        let map = self.take_record_map(0);
        self.alloc_open_record(map)
    }

    /// Sets the type of a field in the given record, inserting or updating as needed.
    ///
    /// # Panics
    ///
    /// Panics if `record` is out of bounds, belongs to a freed generation, refers to
    /// an immutable frozen baseline record, or would introduce a cyclic record reference.
    pub fn record_set(&mut self, record: Record, field: StrRef, value: Type) {
        assert!(
            record.id >= self.rec_offset,
            "attempted to mutate a frozen baseline Record"
        );
        assert!(
            !self.type_references_record(value, record.id),
            "attempted to create a cyclic Record type"
        );
        let slot = self
            .records
            .get_mut(record.id)
            .expect("invalid Record index out of bounds");
        assert_eq!(
            slot.generation, record.generation,
            "stale Record handle from a freed arena generation"
        );
        if slot.value.fields.insert(field, value) != Some(value) {
            if !matches!(value, Type::Unspecified) && !self.null_record_fields.is_empty() {
                self.null_record_fields.remove(&(record.id, field));
            }
            self.mutation_epoch += 1;
            if is_composite_type(value) {
                self.link_child_records(record.id, value);
                self.dirty_records.push(record.id);
            }
        }
    }

    /// Marks an `Unspecified` field on a mutable record as known-`Null`, bumping `mutation_epoch` if newly marked.
    pub fn mark_record_field_null(&mut self, record: Record, field: StrRef) {
        assert!(
            record.id >= self.rec_offset,
            "attempted to mutate a frozen baseline Record"
        );
        let slot = self
            .records
            .get_mut(record.id)
            .expect("invalid Record index out of bounds");
        assert_eq!(
            slot.generation, record.generation,
            "stale Record handle from a freed arena generation"
        );
        if self.null_record_fields.insert((record.id, field)) {
            self.mutation_epoch += 1;
        }
    }

    /// Returns the number of fields in the given record.
    #[inline]
    pub fn record_len(&self, record: Record) -> usize {
        self.get_record(record).len()
    }
}

/// Top-level arena that holds all memory pools for expressions, strings, and types.
#[derive(Default, Serialize)]
pub struct Arena {
    pub(crate) exprs: ExprArena,
    pub(crate) strings: StringArena,
    pub(crate) types: TypeArena,
}

impl Arena {
    /// Freezes all sub-arenas (expressions, strings, and types) to mark the current state as baseline.
    pub fn freeze(&mut self) {
        self.exprs.freeze();
        self.strings.freeze();
        self.types.freeze();
    }

    /// Frees expressions, strings, and types allocated after the last [`freeze`](Arena::freeze),
    /// reclaiming per-query memory and advancing the generation counter to invalidate stale handles.
    pub fn free_space(&mut self) {
        self.exprs.free_space();
        self.strings.free_space();
        self.types.free_space();
    }

    /// Retrieves the interned string associated with the given [`StrRef`].
    pub fn get_str(&self, key: StrRef) -> &str {
        self.strings.get(key)
    }

    /// Returns the [`StrRef`] if `key` has already been interned with exact case matching
    /// (such as record field names, string literals, and subject patterns).
    ///
    /// For case-insensitive identifiers (bindings in [`Scope`](crate::prelude::Scope),
    /// functions, and data sources), use [`str_ref_no_case`](Arena::str_ref_no_case).
    pub fn str_ref(&self, key: &str) -> Option<StrRef> {
        self.strings.str_ref(key)
    }

    /// Returns the [`StrRef`] if `key` has already been interned using ASCII case-insensitive matching.
    pub fn str_ref_no_case(&self, key: &str) -> Option<StrRef> {
        self.strings.str_ref_no_case(key)
    }

    /// Retrieves the expression node associated with the given [`ExprRef`].
    pub fn get_expr(&self, key: ExprRef) -> Expr {
        self.exprs.get(key)
    }

    /// Retrieves the type associated with the given [`TypeRef`].
    pub fn get_type(&self, key: TypeRef) -> Type {
        self.types.get_type(key)
    }

    /// Returns the slice of expression references for the given [`VecRef`].
    pub fn get_vec(&self, key: VecRef) -> &[ExprRef] {
        self.exprs.vec(key)
    }

    /// Returns the slice of record fields for the given [`RecRef`].
    pub fn get_rec(&self, key: RecRef) -> &[Field] {
        self.exprs.rec(key)
    }

    /// Returns the map of type record fields for the given type [`Record`].
    pub fn get_type_rec(&self, key: Record) -> &FxHashMap<StrRef, Type> {
        self.types.get_record(key)
    }

    /// Returns the function argument types for the given [`ArgsRef`].
    pub fn get_args(&self, key: ArgsRef) -> &[Type] {
        self.types.get_args(key)
    }
}

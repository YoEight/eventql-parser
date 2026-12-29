use crate::typing::{ArgsRef, FunArgs, Record, Type, TypeRef};
use crate::{Attrs, ExprKey, ExprPtr, ExprRef, Field, RecRef, StrRef, Value, VecRef};
use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};
use serde::Serialize;
use std::collections::hash_map::Entry;
use std::hash::BuildHasher;
use std::ops::Range;
use unicase::Ascii;

#[derive(Debug, Clone, Serialize)]
pub(crate) struct Slot<T> {
    pub(crate) generation: u32,
    pub(crate) value: T,
}

/// An arena-based allocator for interning strings.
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

    exact_cache: FxHashMap<u64, Vec<StrRef>>,
    nocase_cache: FxHashMap<u64, Vec<StrRef>>,
    slots: Vec<Slot<String>>,
}

impl<H: BuildHasher> StringArena<H> {
    pub fn freeze(&mut self) {
        self.offset = self.slots.len();
        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    pub fn free_space(&mut self) {
        if self.slots.len() > self.offset {
            self.slots.truncate(self.offset);
            let offset = self.offset;

            for bucket in self.exact_cache.values_mut() {
                bucket.retain(|sr| sr.idx < offset);
            }
            self.exact_cache.retain(|_, bucket| !bucket.is_empty());

            for bucket in self.nocase_cache.values_mut() {
                bucket.retain(|sr| sr.idx < offset);
            }
            self.nocase_cache.retain(|_, bucket| !bucket.is_empty());
        }

        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    /// Interns a string with exact case matching and returns its [`StrRef`].
    pub fn alloc(&mut self, value: &str) -> StrRef {
        let exact_hash = self.hasher.hash_one(value);
        if let Some(bucket) = self.exact_cache.get(&exact_hash) {
            for &sr in bucket {
                if self.slots[sr.idx].value == value {
                    return sr;
                }
            }
        }

        let key = StrRef {
            idx: self.slots.len(),
            generation: self.generation,
        };
        self.slots.push(Slot {
            generation: self.generation,
            value: value.to_owned(),
        });
        self.exact_cache.entry(exact_hash).or_default().push(key);

        key
    }

    /// Interns a string using ASCII case-insensitive matching.
    ///
    /// Two strings that differ only in ASCII case resolve to the same [`StrRef`].
    /// The original casing of the first insertion is preserved.
    pub fn alloc_no_case(&mut self, value: &str) -> StrRef {
        let nocase_hash = self.hasher.hash_one(Ascii::new(value));
        if let Some(bucket) = self.nocase_cache.get(&nocase_hash) {
            for &sr in bucket {
                if self.slots[sr.idx].value.eq_ignore_ascii_case(value) {
                    return sr;
                }
            }
        }

        let key = StrRef {
            idx: self.slots.len(),
            generation: self.generation,
        };
        self.slots.push(Slot {
            generation: self.generation,
            value: value.to_owned(),
        });
        self.nocase_cache.entry(nocase_hash).or_default().push(key);

        key
    }

    /// Looks up a previously interned exact-case string (such as a record field name,
    /// string literal, or subject pattern).
    ///
    /// For case-insensitive identifiers (variable bindings, function names, and data sources),
    /// use [`str_ref_no_case`](StringArena::str_ref_no_case).
    pub fn str_ref(&self, value: &str) -> Option<StrRef> {
        let exact_hash = self.hasher.hash_one(value);
        if let Some(bucket) = self.exact_cache.get(&exact_hash) {
            for &sr in bucket {
                if self.slots[sr.idx].value == value {
                    return Some(sr);
                }
            }
        }

        None
    }

    /// Looks up a previously interned string using ASCII case-insensitive matching.
    pub fn str_ref_no_case(&self, value: &str) -> Option<StrRef> {
        let nocase_hash = self.hasher.hash_one(Ascii::new(value));
        if let Some(bucket) = self.nocase_cache.get(&nocase_hash) {
            for &sr in bucket {
                if self.slots[sr.idx].value.eq_ignore_ascii_case(value) {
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
    pub fn get(&self, key: StrRef) -> &str {
        let slot = self
            .slots
            .get(key.idx)
            .expect("invalid StrRef index out of bounds");
        assert_eq!(
            slot.generation, key.generation,
            "stale StrRef from a freed arena generation"
        );
        &slot.value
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

/// An arena-based allocator for EventQL expressions.
#[derive(Default, Serialize)]
pub(crate) struct ExprArena {
    #[serde(skip_serializing)]
    hasher: FxBuildHasher,

    generation: u32,
    expr_offset: usize,
    vec_offset: usize,
    rec_offset: usize,

    exprs: Vec<Slot<Expr>>,
    vecs: Vec<Slot<Vec<ExprRef>>>,
    recs: Vec<Slot<Vec<Field>>>,
}

impl ExprArena {
    pub fn freeze(&mut self) {
        self.expr_offset = self.exprs.len();
        self.vec_offset = self.vecs.len();
        self.rec_offset = self.recs.len();
        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    pub fn free_space(&mut self) {
        self.exprs.truncate(self.expr_offset);
        self.vecs.truncate(self.vec_offset);
        self.recs.truncate(self.rec_offset);
        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    /// Allocates a new expression in the arena.
    pub fn alloc(&mut self, attrs: Attrs, value: Value) -> ExprRef {
        let key = ExprKey(self.hasher.hash_one(value));
        let ptr = ExprPtr {
            idx: self.exprs.len(),
            generation: self.generation,
        };
        self.exprs.push(Slot {
            generation: self.generation,
            value: Expr { attrs, value },
        });

        ExprRef { key, ptr }
    }

    /// Retrieves a node from the arena using an [`ExprRef`].
    ///
    /// # Panics
    ///
    /// Panics if the [`ExprRef`] is out of bounds or belongs to a freed arena generation.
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
    pub fn alloc_vec(&mut self, values: Vec<ExprRef>) -> VecRef {
        let key = VecRef {
            idx: self.vecs.len(),
            generation: self.generation,
        };
        self.vecs.push(Slot {
            generation: self.generation,
            value: values,
        });

        key
    }

    /// Allocates a vector of record fields and returns a [`RecRef`] handle.
    pub fn alloc_rec(&mut self, values: Vec<Field>) -> RecRef {
        let key = RecRef {
            idx: self.recs.len(),
            generation: self.generation,
        };
        self.recs.push(Slot {
            generation: self.generation,
            value: values,
        });

        key
    }

    /// Returns the slice of expression references for the given [`VecRef`].
    pub fn vec(&self, ptr: VecRef) -> &[ExprRef] {
        let slot = self
            .vecs
            .get(ptr.idx)
            .expect("invalid VecRef index out of bounds");
        assert_eq!(
            slot.generation, ptr.generation,
            "stale VecRef from a freed arena generation"
        );
        slot.value.as_slice()
    }

    /// Returns the expression reference at index `idx` within the given [`VecRef`].
    pub fn vec_get(&self, ptr: VecRef, idx: usize) -> ExprRef {
        self.vec(ptr)[idx]
    }

    /// Returns an iterator over valid indices for the given [`VecRef`].
    pub fn vec_idxes(&self, ptr: VecRef) -> Range<usize> {
        0..self.vec(ptr).len()
    }

    /// Returns the slice of fields for the given [`RecRef`].
    pub fn rec(&self, ptr: RecRef) -> &[Field] {
        let slot = self
            .recs
            .get(ptr.idx)
            .expect("invalid RecRef index out of bounds");
        assert_eq!(
            slot.generation, ptr.generation,
            "stale RecRef from a freed arena generation"
        );
        slot.value.as_slice()
    }

    /// Returns the field at index `idx` within the given [`RecRef`].
    pub fn rec_get(&self, ptr: RecRef, idx: usize) -> Field {
        self.rec(ptr)[idx]
    }

    /// Returns an iterator over valid indices for the given [`RecRef`].
    pub fn rec_idxes(&self, ptr: RecRef) -> Range<usize> {
        0..self.rec(ptr).len()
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

    dedup_types: FxHashMap<Type, TypeRef>,
    dedup_args: FxHashMap<u64, Vec<ArgsRef>>,
    types: Vec<Slot<Type>>,
    pub(crate) records: Vec<Slot<RecordSlot>>,
    pub(crate) args: Vec<Slot<Vec<Type>>>,
    pub(crate) null_record_fields: rustc_hash::FxHashSet<(usize, StrRef)>,
    pub(crate) null_array_types: rustc_hash::FxHashSet<usize>,
    null_array_ref: Option<TypeRef>,
    #[serde(skip_serializing)]
    pub(crate) dirty_records: Vec<usize>,
}

impl<H: BuildHasher> TypeArena<H> {
    /// Marks the current allocation state as the baseline.
    pub fn freeze(&mut self) {
        self.rec_offset = self.records.len();
        self.type_offset = self.types.len();
        self.args_offset = self.args.len();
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

        self.records.truncate(self.rec_offset);
        self.dirty_records.clear();
        let rec_offset = self.rec_offset;
        self.null_record_fields
            .retain(|&(rec_id, _)| rec_id < rec_offset);
        self.null_array_types.retain(|&idx| idx < type_offset);
        if self.null_array_ref.is_some_and(|r| r.idx >= type_offset) {
            self.null_array_ref = None;
        }

        if self.args.len() > self.args_offset {
            self.args.truncate(self.args_offset);
            let args_offset = self.args_offset;
            for bucket in self.dedup_args.values_mut() {
                bucket.retain(|ar| ar.idx < args_offset);
            }
            self.dedup_args.retain(|_, bucket| !bucket.is_empty());
        }

        self.generation = self
            .generation
            .checked_add(1)
            .expect("arena generation overflow");
    }

    /// Registers a type and returns a deduplicated [`TypeRef`].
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

    pub fn mutation_epoch(&self) -> u64 {
        self.mutation_epoch
    }

    /// Deep-clones `tpe` only if it references any frozen baseline `Record` (`id < rec_offset`).
    pub fn ensure_mutable_type(&mut self, tpe: Type) -> Type {
        if self.has_frozen_record(tpe) {
            self.alloc_type(tpe)
        } else {
            tpe
        }
    }

    fn has_frozen_record(&self, root: Type) -> bool {
        let mut visited = FxHashSet::default();
        let mut stack = vec![root];
        while let Some(tpe) = stack.pop() {
            match tpe {
                Type::Record(rec) => {
                    if rec.id < self.rec_offset {
                        return true;
                    }
                    if visited.insert(rec.id) {
                        stack.extend(self.get_record(rec).values().copied());
                    }
                }
                Type::Array(elem) => stack.push(self.get_type(elem)),
                Type::App { args, result, .. } => {
                    stack.extend(self.get_args(args.values).iter().copied());
                    stack.push(self.get_type(result));
                }
                _ => {}
            }
        }
        false
    }

    /// Returns `true` if `root` equals or transitively contains `Record` with `target_id` (iterative DAG occurs-check).
    pub fn type_references_record(&self, root: Type, target_id: usize) -> bool {
        let mut visited = FxHashSet::default();
        let mut stack = vec![root];
        while let Some(tpe) = stack.pop() {
            match tpe {
                Type::Record(rec) => {
                    if rec.id == target_id {
                        return true;
                    }
                    if visited.insert(rec.id) {
                        stack.extend(self.get_record(rec).values().copied());
                    }
                }
                Type::Array(elem) => stack.push(self.get_type(elem)),
                Type::App { args, result, .. } => {
                    stack.extend(self.get_args(args.values).iter().copied());
                    stack.push(self.get_type(result));
                }
                _ => {}
            }
        }
        false
    }

    /// Allocates a deep, independent copy of a type (preserving internal `Record` DAG sharing)
    /// so per-query type inference cannot mutate baseline or sibling record definitions.
    pub fn alloc_type(&mut self, tpe: Type) -> Type {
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
                let fields: Vec<(StrRef, Type)> =
                    self.get_record(rec).iter().map(|(&k, &v)| (k, v)).collect();

                let mut cloned_map =
                    FxHashMap::with_capacity_and_hasher(fields.len(), FxBuildHasher);
                let mut null_keys = Vec::new();
                for (k, v) in fields {
                    if self.null_record_fields.contains(&(rec.id, k)) {
                        null_keys.push(k);
                    }
                    cloned_map.insert(k, self.alloc_type_inner(v, memo));
                }

                let new_id = self.records.len();
                let key = Record {
                    id: new_id,
                    generation: self.generation,
                    open: is_open,
                };
                let child_vals: Vec<Type> = cloned_map.values().copied().collect();
                self.records.push(Slot {
                    generation: self.generation,
                    value: RecordSlot {
                        fields: cloned_map,
                        open: is_open,
                        parents: Vec::new(),
                    },
                });
                for val in child_vals {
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
        if parent_id < self.rec_offset {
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
                Type::Array(elem) => stack.push(self.get_type(elem)),
                Type::App { args, result, .. } => {
                    stack.extend(self.get_args(args.values).iter().copied());
                    stack.push(self.get_type(result));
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
        let child_vals: Vec<Type> = record.values().copied().collect();
        self.records.push(Slot {
            generation: self.generation,
            value: RecordSlot {
                fields: record,
                open: false,
                parents: Vec::new(),
            },
        });
        for val in child_vals {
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
        let child_vals: Vec<Type> = record.values().copied().collect();
        self.records.push(Slot {
            generation: self.generation,
            value: RecordSlot {
                fields: record,
                open: true,
                parents: Vec::new(),
            },
        });
        for val in child_vals {
            self.link_child_records(new_id, val);
        }
        key
    }

    /// Allocates a collision-checked deduplicated list of function argument types.
    pub fn alloc_args(&mut self, args: &[Type]) -> ArgsRef {
        let hash = self.args_hasher.hash_one(args);
        if let Some(bucket) = self.dedup_args.get(&hash) {
            for &ar in bucket {
                if self.args[ar.idx].value == args {
                    return ar;
                }
            }
        }

        let key = ArgsRef {
            idx: self.args.len(),
            generation: self.generation,
        };
        self.args.push(Slot {
            generation: self.generation,
            value: args.to_vec(),
        });
        self.dedup_args.entry(hash).or_default().push(key);

        key
    }

    /// Retrieves the type for the given [`TypeRef`].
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
    pub fn get_args(&self, key: ArgsRef) -> &[Type] {
        let slot = self
            .args
            .get(key.idx)
            .expect("invalid ArgsRef index out of bounds");
        assert_eq!(
            slot.generation, key.generation,
            "stale ArgsRef from a freed arena generation"
        );
        slot.value.as_slice()
    }

    /// Returns an iterator over valid indices for the given [`ArgsRef`].
    pub fn args_idxes(&self, key: ArgsRef) -> Range<usize> {
        0..self.get_args(key).len()
    }

    /// Returns the argument type at index `idx` for the given [`ArgsRef`].
    pub fn args_get(&self, key: ArgsRef, idx: usize) -> Type {
        self.get_args(key)[idx]
    }

    /// Returns the type of a field in the given record, or `None` if the field doesn't exist.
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

    /// Creates an empty open record type.
    pub fn instantiate_open_record(&mut self) -> Record {
        self.alloc_open_record(FxHashMap::default())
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
            if !matches!(value, Type::Unspecified) {
                self.null_record_fields.remove(&(record.id, field));
            }
            self.mutation_epoch += 1;
            if matches!(value, Type::Record(_) | Type::Array(_) | Type::App { .. }) {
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
            .get(record.id)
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

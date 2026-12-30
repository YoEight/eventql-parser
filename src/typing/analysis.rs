use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};
use serde::Serialize;
use std::mem;

use crate::arena::Arena;
use crate::typing::{FunArgs, Record, Type};
use crate::{
    Access, App, Attrs, Binary, ExprRef, GroupBy, Index, OrderBy, Pos, Query, Raw, RecRef, Source,
    SourceKind, StrRef, Unary, Value, VecRef, error::AnalysisError, token::Operator,
};

const MAX_RECURSION_DEPTH: usize = 320;
const MAX_TYPE_DEPTH: usize = 64;
const MAX_FIXPOINT_PASSES: usize = 64;
const MAX_DISPLAY_TYPE_BYTES: usize = 4096;

/// Represents the state of a query that has been statically analyzed.
#[derive(Debug, Clone, Serialize)]
pub struct Typed {
    /// The inferred type of the query's projection (`PROJECT INTO` clause).
    pub project: Type,

    /// The variable scope after static analysis.
    #[serde(skip)]
    pub scope: Scope,

    /// Indicates if the query uses aggregate functions.
    pub aggregate: bool,
}

/// Result type for static analysis operations.
pub type AnalysisResult<A> = Result<A, AnalysisError>;

/// Configuration options for static analysis.
#[derive(Default)]
pub struct AnalysisOptions {
    /// The default scope containing built-in functions and their type signatures.
    pub default_scope: Scope,
    /// Type information for event records being queried.
    pub default_event_type: Type,
    /// Per-data-source type overrides (keys are case-insensitive data source names).
    pub data_sources: FxHashMap<StrRef, Type>,
}

/// Represents a variable scope during static analysis.
#[derive(Default, Clone, Serialize, Debug)]
pub struct Scope {
    #[serde(skip_serializing)]
    pub(crate) entries: FxHashMap<StrRef, Type>,
    #[serde(skip_serializing)]
    pub(crate) null_bindings: FxHashSet<StrRef>,
    #[serde(skip_serializing)]
    pub(crate) project_is_null: bool,
    #[serde(skip_serializing)]
    pub(crate) globals_snapshot: FxHashMap<StrRef, Type>,
    #[serde(skip_serializing)]
    pub(crate) has_wrapped_binding: bool,
    #[serde(skip_serializing)]
    pub(crate) subquery_id: usize,
}

impl Scope {
    pub(crate) fn reserve(&mut self, additional: usize) {
        self.entries.reserve(additional);
    }

    /// Checks if the scope contains no entries.
    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// Declares a new variable binding in this scope.
    ///
    /// Returns `true` if newly inserted, or `false` if an existing binding was replaced.
    pub fn declare(&mut self, name: StrRef, tpe: Type) -> bool {
        self.has_wrapped_binding |= matches!(tpe, Type::Array(_) | Type::App { .. });
        self.entries.insert(name, tpe).is_none()
    }

    pub(crate) fn update_changed(&mut self, name: StrRef, tpe: Type) -> bool {
        self.has_wrapped_binding |= matches!(tpe, Type::Array(_) | Type::App { .. });
        self.entries.insert(name, tpe) != Some(tpe)
    }

    /// Looks up the type of a variable by name.
    pub fn get(&self, name: StrRef) -> Option<Type> {
        self.entries.get(&name).copied()
    }

    /// Returns a mutable reference to the type of a variable, allowing in-place updates.
    pub fn get_mut(&mut self, name: StrRef) -> Option<&mut Type> {
        self.has_wrapped_binding = true;
        self.entries.get_mut(&name)
    }

    /// Returns `true` if a variable with the given name is declared in this scope.
    pub fn exists(&self, name: StrRef) -> bool {
        self.entries.contains_key(&name)
    }
}

#[derive(Default)]
struct CheckContext {
    use_agg_func: bool,
    saw_agg_func: bool,
    use_source_based: bool,
}

#[derive(Default)]
struct HavingCheck {
    has_agg: bool,
    unaggregated_src_pos: Option<Pos>,
}

#[derive(Copy, Clone)]
struct BindingParent {
    record: Record,
    field: Option<StrRef>,
}

struct BindingDef {
    root_id: StrRef,
    parent: BindingParent,
    tpe: Type,
}

#[derive(Copy, Clone)]
struct CachedExpr {
    tpe: Type,
    uses_agg: bool,
    is_null: bool,
    epoch: u64,
}

#[derive(Copy, Clone)]
struct ClauseSpec {
    query_pos: Pos,
    predicate: Option<ExprRef>,
    group_by: Option<GroupBy>,
    order_by: Option<OrderBy>,
    skip: Option<ExprRef>,
    top: Option<ExprRef>,
    projection: ExprRef,
    expected_projection: Option<Type>,
}

struct SavedScope {
    scope: Scope,
    expr_types: FxHashMap<usize, CachedExpr>,
    null_exprs: FxHashSet<usize>,
    scope_epoch: u64,
}

struct SubqueryVerifyState {
    working_scope: Scope,
    last_project: Type,
    last_is_null: bool,
    last_globals: FxHashMap<StrRef, Type>,
}

/// Context for controlling analysis behavior.
#[derive(Default)]
pub struct AnalysisContext {
    /// Controls whether aggregate functions (like `COUNT`, `SUM`, `AVG`) are allowed.
    pub allow_agg_func: bool,

    /// Indicates if the query uses aggregate functions.
    pub use_agg_funcs: bool,
}

/// A type checker and static analyzer for EventQL expressions.
pub struct Analysis<'a> {
    arena: &'a mut Arena,
    options: &'a AnalysisOptions,
    prev_scopes: Vec<SavedScope>,
    scope: Scope,
    local_globals: Scope,
    subquery_states: FxHashMap<usize, SubqueryVerifyState>,
    next_subquery_id: usize,
    expr_types: FxHashMap<usize, CachedExpr>,
    null_exprs: FxHashSet<usize>,
    scope_epoch: u64,
    depth: usize,
}

impl<'a> Analysis<'a> {
    /// Creates a new analysis instance with the given options.
    pub fn new(arena: &'a mut Arena, options: &'a AnalysisOptions) -> Self {
        Self {
            arena,
            options,
            prev_scopes: Vec::new(),
            scope: Scope::default(),
            local_globals: Scope::default(),
            subquery_states: FxHashMap::default(),
            next_subquery_id: 1,
            expr_types: FxHashMap::default(),
            null_exprs: FxHashSet::default(),
            scope_epoch: 0,
            depth: 0,
        }
    }

    /// Returns a reference to the current local variable scope.
    pub fn scope(&self) -> &Scope {
        &self.scope
    }

    fn enter_scope(&mut self) {
        let saved = SavedScope {
            scope: mem::take(&mut self.scope),
            expr_types: mem::take(&mut self.expr_types),
            null_exprs: mem::take(&mut self.null_exprs),
            scope_epoch: self.scope_epoch,
        };
        self.scope_epoch = 0;
        self.prev_scopes.push(saved);
    }

    fn exit_scope(&mut self) -> Scope {
        if let Some(saved) = self.prev_scopes.pop() {
            self.expr_types = saved.expr_types;
            self.null_exprs = saved.null_exprs;
            self.scope_epoch = saved.scope_epoch;
            mem::replace(&mut self.scope, saved.scope)
        } else {
            self.expr_types.clear();
            self.null_exprs.clear();
            self.scope_epoch = 0;
            mem::take(&mut self.scope)
        }
    }

    fn snapshot_local_globals(&mut self) -> FxHashMap<StrRef, Type> {
        if self.local_globals.is_empty() {
            return FxHashMap::default();
        }
        let mut snap =
            FxHashMap::with_capacity_and_hasher(self.local_globals.entries.len(), FxBuildHasher);
        for (&name, &tpe) in &self.local_globals.entries {
            snap.insert(name, self.arena.types.alloc_type(tpe));
        }
        snap
    }

    fn has_global_refinement(&self, before: &FxHashMap<StrRef, Type>) -> bool {
        if self.local_globals.is_empty() {
            return false;
        }
        if self.local_globals.entries.len() > before.len() {
            return true;
        }
        for (&name, &cur_tpe) in &self.local_globals.entries {
            match before.get(&name) {
                None => return true,
                Some(&prev_tpe) if self.arena.has_new_refinement(prev_tpe, cur_tpe) => return true,
                _ => {}
            }
        }
        false
    }

    fn subquery_globals_refined(&self, sub_snapshot: &FxHashMap<StrRef, Type>) -> bool {
        for (&name, &snap_tpe) in sub_snapshot {
            if let Some(cur_tpe) = self.local_globals.get(name)
                && self.arena.has_new_refinement(snap_tpe, cur_tpe)
            {
                return true;
            }
        }
        false
    }

    fn combined_epoch(&self) -> u64 {
        self.arena
            .types
            .mutation_epoch()
            .wrapping_add(self.scope_epoch)
    }

    fn enter_recursion(&mut self, pos: Pos) -> AnalysisResult<()> {
        if self.depth >= MAX_RECURSION_DEPTH {
            return Err(AnalysisError::RecursionLimitExceeded(pos.line, pos.col));
        }
        self.depth += 1;
        Ok(())
    }

    fn check_depth(depth: usize, pos: Pos) -> AnalysisResult<()> {
        if depth >= MAX_RECURSION_DEPTH {
            return Err(AnalysisError::RecursionLimitExceeded(pos.line, pos.col));
        }
        Ok(())
    }

    #[cfg(test)]
    pub fn test_declare(&mut self, name: &str, tpe: Type) -> bool {
        let name = self.arena.strings.alloc_no_case(name);
        self.scope.declare(name, tpe)
    }

    /// Performs static analysis on a parsed query.
    ///
    /// # Example
    ///
    /// ```rust
    /// use eventql_parser::Session;
    ///
    /// let mut session = Session::builder().build();
    /// let query = session.parse("FROM e IN events WHERE [1,2,3] CONTAINS e.data.price PROJECT INTO e").unwrap();
    ///
    /// let typed_query = session.run_static_analysis(query);
    /// assert!(typed_query.is_ok());
    /// ```
    pub fn analyze_query(&mut self, query: Query<Raw>) -> AnalysisResult<Query<Typed>> {
        let is_top_level = self.depth == 0;
        if is_top_level {
            self.local_globals = Scope::default();
            self.subquery_states.clear();
        }
        self.enter_recursion(query.attrs.pos)?;
        self.enter_scope();
        let res = self.analyze_query_inner(query);
        let mut scope = self.exit_scope();
        self.depth -= 1;
        if is_top_level {
            self.local_globals = Scope::default();
            self.subquery_states.clear();
        }

        let subquery_id = self.next_subquery_id;
        self.next_subquery_id += 1;

        res.map(|(mut typed, project_is_null, globals_snapshot)| {
            scope.project_is_null = project_is_null;
            scope.globals_snapshot = globals_snapshot;
            scope.subquery_id = subquery_id;
            typed.meta.scope = scope;
            typed
        })
    }

    fn analyze_query_inner(
        &mut self,
        mut query: Query<Raw>,
    ) -> AnalysisResult<(Query<Typed>, bool, FxHashMap<StrRef, Type>)> {
        let raw_sources = mem::take(&mut query.sources);
        let mut sources = Vec::with_capacity(raw_sources.len());

        for source in raw_sources {
            sources.push(self.analyze_source(source)?);
        }

        let mut project = Type::Unspecified;
        let mut use_agg_funcs = false;
        let mut project_is_null = false;

        for outer_pass in 0..MAX_FIXPOINT_PASSES {
            (project, use_agg_funcs) = self.run_clause_fixpoint(ClauseSpec {
                query_pos: query.attrs.pos,
                predicate: query.predicate,
                group_by: query.group_by,
                order_by: query.order_by,
                skip: query.skip,
                top: query.top,
                projection: query.projection,
                expected_projection: None,
            })?;
            project_is_null = self.is_expr_known_null(query.projection)?;

            let globals_before = self.snapshot_local_globals();
            let bindings_refined = self.reverify_source_subqueries(&sources)?;

            if !bindings_refined && !self.has_global_refinement(&globals_before) {
                break;
            }
            if outer_pass + 1 == MAX_FIXPOINT_PASSES {
                return Err(AnalysisError::RecursionLimitExceeded(
                    query.attrs.pos.line,
                    query.attrs.pos.col,
                ));
            }
        }

        self.arena.check_type_depth(project, query.attrs.pos)?;
        let globals_snapshot = self.snapshot_local_globals();

        Ok((
            Query {
                attrs: query.attrs,
                sources,
                predicate: query.predicate,
                group_by: query.group_by,
                order_by: query.order_by,
                skip: query.skip,
                top: query.top,
                projection: query.projection,
                distinct: query.distinct,
                meta: Typed {
                    project,
                    scope: Scope::default(),
                    aggregate: use_agg_funcs,
                },
            },
            project_is_null,
            globals_snapshot,
        ))
    }

    fn reverify_source_subqueries(&mut self, sources: &[Source<Typed>]) -> AnalysisResult<bool> {
        let mut any_outer_refined = false;
        for src in sources {
            if let SourceKind::Subquery(typed_sub) = &src.kind {
                let sub_id = typed_sub.meta.scope.subquery_id;
                let outer_tpe = self
                    .scope
                    .get(src.binding.name)
                    .unwrap_or(typed_sub.meta.project);
                let (known_proj, known_is_null, globals_refined) =
                    if let Some(state) = self.subquery_states.get(&sub_id) {
                        (
                            state.last_project,
                            state.last_is_null,
                            self.subquery_globals_refined(&state.last_globals),
                        )
                    } else {
                        (
                            typed_sub.meta.project,
                            typed_sub.meta.scope.project_is_null,
                            self.subquery_globals_refined(&typed_sub.meta.scope.globals_snapshot),
                        )
                    };

                if known_is_null && !matches!(outer_tpe, Type::Unspecified) {
                    return Err(AnalysisError::TypeMismatch(
                        src.binding.pos.line,
                        src.binding.pos.col,
                        display_type(self.arena, outer_tpe),
                        "Null".to_owned(),
                    ));
                }

                let proj_refined = self.arena.has_new_refinement(known_proj, outer_tpe);
                if proj_refined || globals_refined {
                    let expected = self.arena.types.alloc_type(outer_tpe);
                    let (sub_proj, sub_is_null) =
                        self.reverify_typed_subquery(typed_sub, expected)?;
                    let binding_attrs = Attrs::new(src.binding.pos);
                    if sub_is_null {
                        if !matches!(outer_tpe, Type::Unspecified) {
                            return Err(AnalysisError::TypeMismatch(
                                src.binding.pos.line,
                                src.binding.pos.col,
                                display_type(self.arena, outer_tpe),
                                "Null".to_owned(),
                            ));
                        }
                        if self.scope.null_bindings.insert(src.binding.name) {
                            self.scope_epoch += 1;
                            any_outer_refined = true;
                        }
                    } else if self.arena.has_new_refinement(outer_tpe, sub_proj) {
                        let sub_proj_copy = self.arena.types.alloc_type(sub_proj);
                        let resolved =
                            self.arena
                                .type_check(binding_attrs, outer_tpe, sub_proj_copy)?;
                        let refined = self.arena.refine_type(binding_attrs, outer_tpe, resolved)?;
                        self.arena.check_type_depth(refined, src.binding.pos)?;
                        if self.scope.update_changed(src.binding.name, refined) {
                            self.scope_epoch += 1;
                        }
                        any_outer_refined = true;
                    }
                }
            }
        }
        Ok(any_outer_refined)
    }

    fn reverify_typed_subquery(
        &mut self,
        typed_sub: &Query<Typed>,
        outer_tpe: Type,
    ) -> AnalysisResult<(Type, bool)> {
        let sub_id = typed_sub.meta.scope.subquery_id;
        self.enter_recursion(typed_sub.attrs.pos)?;
        self.enter_scope();
        if let Some(prev_state) = self.subquery_states.remove(&sub_id) {
            self.scope = prev_state.working_scope;
        } else {
            for (&name, &tpe) in &typed_sub.meta.scope.entries {
                let cloned = self.arena.types.alloc_type(tpe);
                self.scope.declare(name, cloned);
            }
            self.scope.null_bindings = typed_sub.meta.scope.null_bindings.clone();
        }
        let res = self.reverify_typed_subquery_inner(typed_sub, outer_tpe);
        let working_scope = self.exit_scope();
        self.depth -= 1;

        if let Ok((last_project, last_is_null)) = res {
            let last_globals = self.snapshot_local_globals();
            self.subquery_states.insert(
                sub_id,
                SubqueryVerifyState {
                    working_scope,
                    last_project,
                    last_is_null,
                    last_globals,
                },
            );
        }

        res
    }

    fn reverify_typed_subquery_inner(
        &mut self,
        typed_sub: &Query<Typed>,
        outer_tpe: Type,
    ) -> AnalysisResult<(Type, bool)> {
        let mut last_proj = Type::Unspecified;
        let mut last_is_null = false;

        for outer_pass in 0..MAX_FIXPOINT_PASSES {
            (last_proj, _) = self.run_clause_fixpoint(ClauseSpec {
                query_pos: typed_sub.attrs.pos,
                predicate: typed_sub.predicate,
                group_by: typed_sub.group_by,
                order_by: typed_sub.order_by,
                skip: typed_sub.skip,
                top: typed_sub.top,
                projection: typed_sub.projection,
                expected_projection: Some(outer_tpe),
            })?;
            last_is_null = self.is_expr_known_null(typed_sub.projection)?;

            let globals_before = self.snapshot_local_globals();
            let bindings_refined = self.reverify_source_subqueries(&typed_sub.sources)?;

            if !bindings_refined && !self.has_global_refinement(&globals_before) {
                return Ok((last_proj, last_is_null));
            }
            if outer_pass + 1 == MAX_FIXPOINT_PASSES {
                return Err(AnalysisError::RecursionLimitExceeded(
                    typed_sub.attrs.pos.line,
                    typed_sub.attrs.pos.col,
                ));
            }
        }

        Ok((last_proj, last_is_null))
    }

    fn run_clause_fixpoint(&mut self, spec: ClauseSpec) -> AnalysisResult<(Type, bool)> {
        let mut last_project = Type::Unspecified;
        let mut last_agg = false;

        for pass in 0..MAX_FIXPOINT_PASSES {
            self.expr_types.clear();
            self.null_exprs.clear();
            let epoch_before = self.combined_epoch();
            let mut ctx = AnalysisContext::default();

            if let Some(expr) = spec.predicate {
                self.analyze_expr(&mut ctx, expr, Type::Bool)?;
            }

            if let Some(gb) = &spec.group_by {
                let node = self.arena.exprs.get(gb.expr);
                if !self.is_field_or_id_chain(gb.expr, 0)? {
                    return Err(AnalysisError::ExpectFieldLiteral(
                        node.attrs.pos.line,
                        node.attrs.pos.col,
                    ));
                }

                self.analyze_expr(&mut ctx, gb.expr, Type::Unspecified)?;

                if let Some(expr) = gb.predicate {
                    ctx.allow_agg_func = true;
                    ctx.use_agg_funcs = true;

                    self.analyze_expr(&mut ctx, expr, Type::Bool)?;
                    self.validate_having_expr(expr)?;
                }

                ctx.allow_agg_func = true;
                ctx.use_agg_funcs = true;
            }

            let inferred_proj = self.analyze_projection(&mut ctx, spec.projection, 0)?;
            let mut project = inferred_proj;

            if let Some(expected_proj) = spec.expected_projection {
                let mut expect_ctx = AnalysisContext {
                    allow_agg_func: ctx.allow_agg_func,
                    use_agg_funcs: ctx.use_agg_funcs,
                };
                let checked_proj =
                    self.analyze_expr(&mut expect_ctx, spec.projection, expected_proj)?;
                project = self.arena.pure_refine_type(
                    Attrs::new(spec.query_pos),
                    inferred_proj,
                    checked_proj,
                )?;
            }

            if let Some(ob) = &spec.order_by {
                self.analyze_order_by(&mut ctx, ob.expr, spec.group_by.is_some())?;
            }

            if let Some(skip_expr) = spec.skip {
                self.analyze_query_level_number_expr(skip_expr)?;
            }

            if let Some(top_expr) = spec.top {
                self.analyze_query_level_number_expr(top_expr)?;
            }

            last_project = project;
            last_agg = ctx.use_agg_funcs;

            if self.combined_epoch() == epoch_before {
                return Ok((last_project, last_agg));
            }
            if pass + 1 == MAX_FIXPOINT_PASSES {
                return Err(AnalysisError::RecursionLimitExceeded(
                    spec.query_pos.line,
                    spec.query_pos.col,
                ));
            }
        }

        Ok((last_project, last_agg))
    }

    fn analyze_order_by(
        &mut self,
        ctx: &mut AnalysisContext,
        order_expr: ExprRef,
        has_group_by: bool,
    ) -> AnalysisResult<()> {
        let requires_agg = has_group_by || ctx.use_agg_funcs;
        let mut order_ctx = AnalysisContext {
            allow_agg_func: requires_agg,
            use_agg_funcs: ctx.use_agg_funcs,
        };
        let order_tpe = self.analyze_expr(&mut order_ctx, order_expr, Type::Unspecified)?;
        ctx.use_agg_funcs |= order_ctx.use_agg_funcs;

        let node = self.arena.exprs.get(order_expr);
        if !requires_agg {
            if !self.is_field_or_id_chain(order_expr, 0)? {
                return Err(AnalysisError::ExpectFieldLiteral(
                    node.attrs.pos.line,
                    node.attrs.pos.col,
                ));
            }
        } else {
            self.expect_agg_func(order_expr, 0)?;
        }

        if self.is_expr_known_null(order_expr)? {
            return Err(AnalysisError::TypeMismatch(
                node.attrs.pos.line,
                node.attrs.pos.col,
                "ordered scalar".to_owned(),
                "Null".to_owned(),
            ));
        }

        if !is_orderable_type(order_tpe) {
            return Err(AnalysisError::TypeMismatch(
                node.attrs.pos.line,
                node.attrs.pos.col,
                "ordered scalar".to_owned(),
                display_type(self.arena, order_tpe),
            ));
        }

        Ok(())
    }

    fn analyze_query_level_number_expr(&mut self, expr: ExprRef) -> AnalysisResult<()> {
        let saved_scope = mem::take(&mut self.scope);
        let saved_cache = mem::take(&mut self.expr_types);
        let saved_nulls = mem::take(&mut self.null_exprs);
        let mut limit_ctx = AnalysisContext::default();
        let res = self.analyze_expr(&mut limit_ctx, expr, Type::Number);
        self.scope = saved_scope;
        self.expr_types = saved_cache;
        self.null_exprs = saved_nulls;
        res?;
        Ok(())
    }

    fn is_non_function_global(&self, id: StrRef) -> bool {
        self.local_globals.exists(id)
            || self
                .options
                .default_scope
                .get(id)
                .is_some_and(|tpe| !matches!(tpe, Type::App { .. }))
    }

    fn is_field_or_id_chain(&self, expr: ExprRef, depth: usize) -> AnalysisResult<bool> {
        let node = self.arena.exprs.get(expr);
        Self::check_depth(depth, node.attrs.pos)?;
        match node.value {
            Value::Id(id) => Ok(self.scope.exists(id) || !self.is_non_function_global(id)),
            Value::Access(access) => self.is_field_or_id_chain(access.target, depth + 1),
            Value::Group(inner) => self.is_field_or_id_chain(inner, depth + 1),
            _ => Ok(false),
        }
    }

    fn analyze_source(&mut self, source: Source<Raw>) -> AnalysisResult<Source<Typed>> {
        let kind = match source.kind {
            SourceKind::Name(n) => SourceKind::Name(n),
            SourceKind::Subject(s) => SourceKind::Subject(s),
            SourceKind::Subquery(query) => {
                let query = self.analyze_query(*query)?;
                SourceKind::Subquery(Box::new(query))
            }
        };

        let tpe = match &kind {
            SourceKind::Name(name) => {
                let base = self
                    .options
                    .data_sources
                    .get(name)
                    .copied()
                    .unwrap_or(self.options.default_event_type);

                self.arena.check_type_depth(base, source.binding.pos)?;
                self.arena.types.alloc_type(base)
            }
            SourceKind::Subject(_) => {
                self.arena
                    .check_type_depth(self.options.default_event_type, source.binding.pos)?;
                self.arena.types.alloc_type(self.options.default_event_type)
            }
            SourceKind::Subquery(query) => {
                self.arena
                    .check_type_depth(query.meta.project, source.binding.pos)?;
                self.arena.types.alloc_type(query.meta.project)
            }
        };

        if !self.scope.declare(source.binding.name, tpe) {
            return Err(AnalysisError::BindingAlreadyExists(
                source.binding.pos.line,
                source.binding.pos.col,
                self.arena.strings.get(source.binding.name).to_owned(),
            ));
        }

        if let SourceKind::Subquery(query) = &kind
            && query.meta.scope.project_is_null
        {
            self.scope.null_bindings.insert(source.binding.name);
        }

        Ok(Source {
            binding: source.binding,
            kind,
        })
    }

    fn analyze_projection(
        &mut self,
        ctx: &mut AnalysisContext,
        expr: ExprRef,
        depth: usize,
    ) -> AnalysisResult<Type> {
        let node = self.arena.exprs.get(expr);
        Self::check_depth(depth, node.attrs.pos)?;

        let query_required_agg = ctx.use_agg_funcs;

        match node.value {
            Value::Group(inner) => self.analyze_projection(ctx, inner, depth + 1),

            Value::Record(record) => {
                if self.arena.exprs.rec(record).is_empty() {
                    return Err(AnalysisError::EmptyRecord(
                        node.attrs.pos.line,
                        node.attrs.pos.col,
                    ));
                }

                ctx.allow_agg_func = true;
                let tpe = self.analyze_expr(ctx, expr, Type::Unspecified)?;
                let mut chk_ctx = CheckContext {
                    use_agg_func: ctx.use_agg_funcs,
                    ..Default::default()
                };

                self.check_projection_on_record(&mut chk_ctx, record, depth + 1)?;
                if query_required_agg && !chk_ctx.saw_agg_func {
                    return Err(AnalysisError::ExpectAggExpr(
                        node.attrs.pos.line,
                        node.attrs.pos.col,
                    ));
                }
                Ok(tpe)
            }

            Value::App(app) => {
                ctx.allow_agg_func = true;
                let tpe = self.analyze_expr(ctx, expr, Type::Unspecified)?;

                if ctx.use_agg_funcs {
                    let mut chk_ctx = CheckContext {
                        use_agg_func: ctx.use_agg_funcs,
                        ..Default::default()
                    };
                    self.check_projection_on_field_expr(&mut chk_ctx, expr, depth + 1)?;
                    if !chk_ctx.saw_agg_func {
                        return Err(AnalysisError::ExpectAggExpr(
                            node.attrs.pos.line,
                            node.attrs.pos.col,
                        ));
                    }
                } else {
                    self.reject_constant_func(node.attrs, &app, depth + 1)?;
                }

                Ok(tpe)
            }

            Value::Id(_) | Value::Access(_) | Value::Index(_) if ctx.use_agg_funcs => Err(
                AnalysisError::ExpectAggExpr(node.attrs.pos.line, node.attrs.pos.col),
            ),

            Value::Id(id) => {
                if let Some(tpe) = self.scope.get(id) {
                    Ok(tpe)
                } else if self.is_non_function_global(id) {
                    Err(AnalysisError::ConstantExprInProjectIntoClause(
                        node.attrs.pos.line,
                        node.attrs.pos.col,
                    ))
                } else {
                    Err(AnalysisError::VariableUndeclared(
                        node.attrs.pos.line,
                        node.attrs.pos.col,
                        self.arena.strings.get(id).to_owned(),
                    ))
                }
            }

            Value::Access(_) | Value::Index(_) => {
                let tpe = self.analyze_expr(ctx, expr, Type::Unspecified)?;
                self.reject_constant_expr(expr, depth + 1)?;
                Ok(tpe)
            }

            _ => {
                let tpe = self.project_type(expr, depth + 1)?;
                Err(AnalysisError::ExpectRecordOrSourcedProperty(
                    node.attrs.pos.line,
                    node.attrs.pos.col,
                    display_type(self.arena, tpe),
                ))
            }
        }
    }

    fn check_projection_on_record(
        &mut self,
        ctx: &mut CheckContext,
        record: RecRef,
        depth: usize,
    ) -> AnalysisResult<()> {
        for idx in 0..self.arena.exprs.rec(record).len() {
            let field = self.arena.exprs.rec_get(record, idx);
            self.check_projection_on_field_expr(ctx, field.expr, depth + 1)?;
        }

        Ok(())
    }

    fn check_projection_on_field_expr(
        &mut self,
        ctx: &mut CheckContext,
        expr: ExprRef,
        depth: usize,
    ) -> AnalysisResult<()> {
        let node = self.arena.exprs.get(expr);
        Self::check_depth(depth, node.attrs.pos)?;

        match node.value {
            Value::Int(_) | Value::Float(_) | Value::String(_) | Value::Bool(_) | Value::Null => {
                Ok(())
            }

            Value::Id(id) => {
                if self.scope.exists(id) {
                    if ctx.use_agg_func {
                        return Err(AnalysisError::UnallowedAggFuncUsageWithSrcField(
                            node.attrs.pos.line,
                            node.attrs.pos.col,
                        ));
                    }
                    ctx.use_source_based = true;
                }

                Ok(())
            }

            Value::Array(exprs) => {
                for idx in self.arena.exprs.vec_idxes(exprs) {
                    let elem = self.arena.exprs.vec_get(exprs, idx);
                    self.check_projection_on_field_expr(ctx, elem, depth + 1)?;
                }

                Ok(())
            }

            Value::Record(fields) => self.check_projection_on_record(ctx, fields, depth + 1),

            Value::Access(access) => {
                self.check_projection_on_field_expr(ctx, access.target, depth + 1)
            }

            Value::Index(index) => {
                self.check_projection_on_field_expr(ctx, index.target, depth + 1)?;
                self.check_projection_on_field_expr(ctx, index.index, depth + 1)
            }

            Value::App(app) => {
                if let Some(Type::App { aggregate, .. }) = self.options.default_scope.get(app.func)
                {
                    ctx.use_agg_func |= aggregate;

                    if ctx.use_agg_func && ctx.use_source_based {
                        return Err(AnalysisError::UnallowedAggFuncUsageWithSrcField(
                            node.attrs.pos.line,
                            node.attrs.pos.col,
                        ));
                    }

                    if aggregate {
                        ctx.saw_agg_func = true;
                        return self.expect_agg_func(expr, depth + 1);
                    }

                    for idx in self.arena.exprs.vec_idxes(app.args) {
                        let arg = self.arena.exprs.vec_get(app.args, idx);
                        self.invalidate_agg_func_usage(arg, depth + 1)?;
                        self.check_projection_on_field_expr(ctx, arg, depth + 1)?;
                    }
                }

                Ok(())
            }

            Value::Binary(binary) => {
                self.check_projection_on_field_expr(ctx, binary.lhs, depth + 1)?;
                if !matches!(binary.operator, Operator::As) {
                    self.check_projection_on_field_expr(ctx, binary.rhs, depth + 1)?;
                }
                Ok(())
            }

            Value::Unary(unary) => self.check_projection_on_field_expr(ctx, unary.expr, depth + 1),
            Value::Group(inner) => self.check_projection_on_field_expr(ctx, inner, depth + 1),
        }
    }

    fn expect_agg_func(&self, expr: ExprRef, depth: usize) -> AnalysisResult<()> {
        let node = self.arena.exprs.get(expr);
        Self::check_depth(depth, node.attrs.pos)?;

        if let Value::Group(inner) = node.value {
            return self.expect_agg_func(inner, depth + 1);
        }

        if let Value::App(app) = node.value
            && let Some(Type::App {
                aggregate: true, ..
            }) = self.options.default_scope.get(app.func)
        {
            for idx in 0..self.arena.exprs.vec(app.args).len() {
                let arg = self.arena.exprs.vec_get(app.args, idx);
                let arg_node = self.arena.exprs.get(arg);

                if !self.is_source_bound_expr(arg, depth + 1)? {
                    return Err(AnalysisError::ExpectSourceBoundProperty(
                        arg_node.attrs.pos.line,
                        arg_node.attrs.pos.col,
                    ));
                }
                self.invalidate_agg_func_usage(arg, depth + 1)?;
            }

            return Ok(());
        }

        Err(AnalysisError::ExpectAggExpr(
            node.attrs.pos.line,
            node.attrs.pos.col,
        ))
    }

    fn validate_having_expr(&self, expr: ExprRef) -> AnalysisResult<()> {
        let node = self.arena.exprs.get(expr);
        let mut check = HavingCheck::default();
        self.scan_having_expr(expr, &mut check, 0)?;

        if !check.has_agg {
            return Err(AnalysisError::ExpectAggExpr(
                node.attrs.pos.line,
                node.attrs.pos.col,
            ));
        }

        if let Some(pos) = check.unaggregated_src_pos {
            return Err(AnalysisError::UnallowedAggFuncUsageWithSrcField(
                pos.line, pos.col,
            ));
        }

        Ok(())
    }

    fn scan_having_expr(
        &self,
        expr: ExprRef,
        check: &mut HavingCheck,
        depth: usize,
    ) -> AnalysisResult<()> {
        let node = self.arena.exprs.get(expr);
        Self::check_depth(depth, node.attrs.pos)?;

        match node.value {
            Value::Id(id) => {
                if self.scope.exists(id) && check.unaggregated_src_pos.is_none() {
                    check.unaggregated_src_pos = Some(node.attrs.pos);
                }
                Ok(())
            }
            Value::Access(access) => self.scan_having_expr(access.target, check, depth + 1),
            Value::Index(index) => {
                self.scan_having_expr(index.target, check, depth + 1)?;
                self.scan_having_expr(index.index, check, depth + 1)
            }
            Value::Group(inner) => self.scan_having_expr(inner, check, depth + 1),
            Value::Unary(unary) => self.scan_having_expr(unary.expr, check, depth + 1),
            Value::Binary(binary) => {
                self.scan_having_expr(binary.lhs, check, depth + 1)?;
                if !matches!(binary.operator, Operator::As) {
                    self.scan_having_expr(binary.rhs, check, depth + 1)?;
                }
                Ok(())
            }
            Value::Array(exprs) => {
                for idx in self.arena.exprs.vec_idxes(exprs) {
                    self.scan_having_expr(self.arena.exprs.vec_get(exprs, idx), check, depth + 1)?;
                }
                Ok(())
            }
            Value::Record(fields) => {
                for idx in self.arena.exprs.rec_idxes(fields) {
                    self.scan_having_expr(
                        self.arena.exprs.rec_get(fields, idx).expr,
                        check,
                        depth + 1,
                    )?;
                }
                Ok(())
            }
            Value::App(app) => {
                if let Some(Type::App {
                    aggregate: true, ..
                }) = self.options.default_scope.get(app.func)
                {
                    self.expect_agg_func(expr, depth + 1)?;
                    check.has_agg = true;
                    return Ok(());
                }

                for idx in self.arena.exprs.vec_idxes(app.args) {
                    let arg = self.arena.exprs.vec_get(app.args, idx);
                    self.invalidate_agg_func_usage(arg, depth + 1)?;
                    self.scan_having_expr(arg, check, depth + 1)?;
                }
                Ok(())
            }
            Value::Int(_) | Value::Float(_) | Value::String(_) | Value::Bool(_) | Value::Null => {
                Ok(())
            }
        }
    }

    fn is_source_bound_expr(&self, expr: ExprRef, depth: usize) -> AnalysisResult<bool> {
        let node = self.arena.exprs.get(expr);
        Self::check_depth(depth, node.attrs.pos)?;

        match node.value {
            Value::Id(id) => Ok(self.scope.exists(id)),
            Value::Access(access) => self.is_source_bound_expr(access.target, depth + 1),
            Value::Index(index) => Ok(self.is_source_bound_expr(index.target, depth + 1)?
                || self.is_source_bound_expr(index.index, depth + 1)?),
            Value::Group(inner) => self.is_source_bound_expr(inner, depth + 1),
            Value::Unary(unary) => self.is_source_bound_expr(unary.expr, depth + 1),
            Value::Binary(binary) => {
                if self.is_source_bound_expr(binary.lhs, depth + 1)? {
                    return Ok(true);
                }
                if matches!(binary.operator, Operator::As) {
                    return Ok(false);
                }
                self.is_source_bound_expr(binary.rhs, depth + 1)
            }
            Value::Array(exprs) => {
                for idx in self.arena.exprs.vec_idxes(exprs) {
                    let elem = self.arena.exprs.vec_get(exprs, idx);
                    if self.is_source_bound_expr(elem, depth + 1)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Value::Record(fields) => {
                for idx in self.arena.exprs.rec_idxes(fields) {
                    let field = self.arena.exprs.rec_get(fields, idx);
                    if self.is_source_bound_expr(field.expr, depth + 1)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Value::App(app) => {
                for idx in self.arena.exprs.vec_idxes(app.args) {
                    let arg = self.arena.exprs.vec_get(app.args, idx);
                    if self.is_source_bound_expr(arg, depth + 1)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Value::Int(_) | Value::Float(_) | Value::String(_) | Value::Bool(_) | Value::Null => {
                Ok(false)
            }
        }
    }

    fn invalidate_agg_func_usage(&self, expr: ExprRef, depth: usize) -> AnalysisResult<()> {
        let node = self.arena.exprs.get(expr);
        Self::check_depth(depth, node.attrs.pos)?;

        match node.value {
            Value::Int(_)
            | Value::Float(_)
            | Value::String(_)
            | Value::Bool(_)
            | Value::Null
            | Value::Id(_) => Ok(()),

            Value::Access(access) => self.invalidate_agg_func_usage(access.target, depth + 1),

            Value::Index(index) => {
                self.invalidate_agg_func_usage(index.target, depth + 1)?;
                self.invalidate_agg_func_usage(index.index, depth + 1)
            }

            Value::Array(exprs) => {
                for idx in 0..self.arena.exprs.vec(exprs).len() {
                    let elem = self.arena.exprs.vec_get(exprs, idx);
                    self.invalidate_agg_func_usage(elem, depth + 1)?;
                }
                Ok(())
            }

            Value::Record(fields) => {
                for idx in 0..self.arena.exprs.rec(fields).len() {
                    let field = self.arena.exprs.rec_get(fields, idx);
                    self.invalidate_agg_func_usage(field.expr, depth + 1)?;
                }
                Ok(())
            }

            Value::App(app) => {
                if let Some(Type::App {
                    aggregate: true, ..
                }) = self.options.default_scope.get(app.func)
                {
                    return Err(AnalysisError::WrongAggFunUsage(
                        node.attrs.pos.line,
                        node.attrs.pos.col,
                        self.arena.strings.get(app.func).to_owned(),
                    ));
                }

                for idx in 0..self.arena.exprs.vec(app.args).len() {
                    let arg = self.arena.exprs.vec_get(app.args, idx);
                    self.invalidate_agg_func_usage(arg, depth + 1)?;
                }
                Ok(())
            }

            Value::Binary(binary) => {
                self.invalidate_agg_func_usage(binary.lhs, depth + 1)?;
                if !matches!(binary.operator, Operator::As) {
                    self.invalidate_agg_func_usage(binary.rhs, depth + 1)?;
                }
                Ok(())
            }

            Value::Unary(unary) => self.invalidate_agg_func_usage(unary.expr, depth + 1),
            Value::Group(inner) => self.invalidate_agg_func_usage(inner, depth + 1),
        }
    }

    fn reject_constant_func(&self, attrs: Attrs, app: &App, depth: usize) -> AnalysisResult<()> {
        Self::check_depth(depth, attrs.pos)?;

        if self.arena.exprs.vec(app.args).is_empty() {
            return Err(AnalysisError::ConstantExprInProjectIntoClause(
                attrs.pos.line,
                attrs.pos.col,
            ));
        }

        let mut first_err = None;
        for idx in 0..self.arena.exprs.vec(app.args).len() {
            let arg = self.arena.exprs.vec_get(app.args, idx);
            match self.reject_constant_expr(arg, depth + 1) {
                Ok(()) => return Ok(()),
                Err(AnalysisError::RecursionLimitExceeded(l, c)) => {
                    return Err(AnalysisError::RecursionLimitExceeded(l, c));
                }
                Err(err) => {
                    if first_err.is_none() {
                        first_err = Some(err);
                    }
                }
            }
        }

        Err(
            first_err.unwrap_or(AnalysisError::ConstantExprInProjectIntoClause(
                attrs.pos.line,
                attrs.pos.col,
            )),
        )
    }

    fn reject_constant_expr(&self, expr: ExprRef, depth: usize) -> AnalysisResult<()> {
        let node = self.arena.exprs.get(expr);
        Self::check_depth(depth, node.attrs.pos)?;

        match node.value {
            Value::Id(id) if self.scope.exists(id) => Ok(()),

            Value::Array(exprs) => {
                let mut first_err = None;
                for idx in 0..self.arena.exprs.vec(exprs).len() {
                    let elem = self.arena.exprs.vec_get(exprs, idx);
                    match self.reject_constant_expr(elem, depth + 1) {
                        Ok(()) => return Ok(()),
                        Err(AnalysisError::RecursionLimitExceeded(l, c)) => {
                            return Err(AnalysisError::RecursionLimitExceeded(l, c));
                        }
                        Err(err) => {
                            if first_err.is_none() {
                                first_err = Some(err);
                            }
                        }
                    }
                }

                Err(
                    first_err.unwrap_or(AnalysisError::ConstantExprInProjectIntoClause(
                        node.attrs.pos.line,
                        node.attrs.pos.col,
                    )),
                )
            }

            Value::Record(fields) => {
                let mut first_err = None;
                for idx in 0..self.arena.exprs.rec(fields).len() {
                    let field = self.arena.exprs.rec_get(fields, idx);
                    match self.reject_constant_expr(field.expr, depth + 1) {
                        Ok(()) => return Ok(()),
                        Err(AnalysisError::RecursionLimitExceeded(l, c)) => {
                            return Err(AnalysisError::RecursionLimitExceeded(l, c));
                        }
                        Err(err) => {
                            if first_err.is_none() {
                                first_err = Some(err);
                            }
                        }
                    }
                }

                Err(
                    first_err.unwrap_or(AnalysisError::ConstantExprInProjectIntoClause(
                        node.attrs.pos.line,
                        node.attrs.pos.col,
                    )),
                )
            }

            Value::Binary(binary) => {
                if matches!(binary.operator, Operator::As) {
                    return self.reject_constant_expr(binary.lhs, depth + 1);
                }
                match self.reject_constant_expr(binary.lhs, depth + 1) {
                    Ok(()) => Ok(()),
                    Err(AnalysisError::RecursionLimitExceeded(l, c)) => {
                        Err(AnalysisError::RecursionLimitExceeded(l, c))
                    }
                    Err(lhs_err) => match self.reject_constant_expr(binary.rhs, depth + 1) {
                        Ok(()) => Ok(()),
                        Err(AnalysisError::RecursionLimitExceeded(l, c)) => {
                            Err(AnalysisError::RecursionLimitExceeded(l, c))
                        }
                        Err(_) => Err(lhs_err),
                    },
                }
            }

            Value::Access(access) => self.reject_constant_expr(access.target, depth + 1),
            Value::Index(index) => match self.reject_constant_expr(index.target, depth + 1) {
                Ok(()) => Ok(()),
                Err(AnalysisError::RecursionLimitExceeded(l, c)) => {
                    Err(AnalysisError::RecursionLimitExceeded(l, c))
                }
                Err(lhs_err) => match self.reject_constant_expr(index.index, depth + 1) {
                    Ok(()) => Ok(()),
                    Err(AnalysisError::RecursionLimitExceeded(l, c)) => {
                        Err(AnalysisError::RecursionLimitExceeded(l, c))
                    }
                    Err(_) => Err(lhs_err),
                },
            },
            Value::App(app) => self.reject_constant_func(node.attrs, &app, depth + 1),
            Value::Unary(unary) => self.reject_constant_expr(unary.expr, depth + 1),
            Value::Group(inner) => self.reject_constant_expr(inner, depth + 1),

            _ => Err(AnalysisError::ConstantExprInProjectIntoClause(
                node.attrs.pos.line,
                node.attrs.pos.col,
            )),
        }
    }

    fn is_null_literal_expr(&self, mut expr: ExprRef) -> AnalysisResult<Option<Pos>> {
        let mut steps = 0usize;
        loop {
            let node = self.arena.exprs.get(expr);
            Self::check_depth(steps, node.attrs.pos)?;
            steps += 1;
            match node.value {
                Value::Null => return Ok(Some(node.attrs.pos)),
                Value::Group(inner) => expr = inner,
                _ => return Ok(None),
            }
        }
    }

    fn is_expr_known_null(&self, mut expr: ExprRef) -> AnalysisResult<bool> {
        let mut steps = 0usize;
        loop {
            if self.null_exprs.contains(&expr.ptr.idx) {
                return Ok(true);
            }
            let node = self.arena.exprs.get(expr);
            Self::check_depth(steps, node.attrs.pos)?;
            steps += 1;
            match node.value {
                Value::Null => return Ok(true),
                Value::Id(id) if self.scope.null_bindings.contains(&id) => return Ok(true),
                Value::Group(inner) => expr = inner,
                _ => return Ok(false),
            }
        }
    }

    fn lookup_or_materialize_variable(
        &mut self,
        id: StrRef,
        pos: Pos,
    ) -> AnalysisResult<Option<(&mut Scope, Type)>> {
        if let Some(tpe) = self.scope.get(id) {
            return Ok(Some((&mut self.scope, tpe)));
        }
        if let Some(tpe) = self.local_globals.get(id) {
            return Ok(Some((&mut self.local_globals, tpe)));
        }
        if let Some(tpe) = self.options.default_scope.get(id)
            && !matches!(tpe, Type::App { .. })
        {
            self.arena.check_type_depth(tpe, pos)?;
            let cloned = self.arena.types.alloc_type(tpe);
            self.local_globals.declare(id, cloned);
            return Ok(Some((&mut self.local_globals, cloned)));
        }
        Ok(None)
    }

    fn flush_dirty_record_depths(&mut self, pos: Pos) -> AnalysisResult<()> {
        if self.arena.types.dirty_records.is_empty() {
            return Ok(());
        }

        let mut stack = mem::take(&mut self.arena.types.dirty_records);
        let mut visited_up = FxHashSet::default();
        let mut root_ids = Vec::new();

        while let Some(rec_id) = stack.pop() {
            if !visited_up.insert(rec_id) {
                continue;
            }
            let parents = &self.arena.types.records[rec_id].value.parents;
            if parents.is_empty() {
                root_ids.push(rec_id);
            } else {
                stack.extend(parents.iter().copied());
            }
        }

        let mut memo = FxHashMap::default();
        for root_id in root_ids {
            let slot = &self.arena.types.records[root_id];
            let rec = Record {
                id: root_id,
                generation: slot.generation,
                open: slot.value.open,
            };
            self.arena
                .check_type_depth_with_memo(Type::Record(rec), pos, &mut memo)?;
        }

        if self.scope.has_wrapped_binding {
            for &tpe in self.scope.entries.values() {
                if matches!(tpe, Type::Array(_) | Type::App { .. }) {
                    self.arena.check_type_depth_with_memo(tpe, pos, &mut memo)?;
                }
            }
        }
        if self.local_globals.has_wrapped_binding {
            for &tpe in self.local_globals.entries.values() {
                if matches!(tpe, Type::Array(_) | Type::App { .. }) {
                    self.arena.check_type_depth_with_memo(tpe, pos, &mut memo)?;
                }
            }
        }

        Ok(())
    }

    /// Analyzes an expression and checks it against an expected type.
    ///
    /// # Example
    ///
    /// ```rust
    /// use eventql_parser::Session;
    ///
    /// let mut session = Session::builder().build();
    /// let query = session.parse("FROM e IN events PROJECT INTO { price: 1 + 2 }").unwrap();
    ///
    /// let result = session.run_static_analysis(query);
    /// assert!(result.is_ok());
    /// ```
    pub fn analyze_expr(
        &mut self,
        ctx: &mut AnalysisContext,
        expr: ExprRef,
        expect: Type,
    ) -> AnalysisResult<Type> {
        if self.depth == 0 {
            let node = self.arena.exprs.get(expr);
            let mut last_tpe = Type::Unspecified;
            let mut any_agg = false;
            for pass in 0..MAX_FIXPOINT_PASSES {
                self.expr_types.clear();
                self.null_exprs.clear();
                let epoch_before = self.combined_epoch();
                let mut pass_ctx = AnalysisContext {
                    allow_agg_func: ctx.allow_agg_func,
                    use_agg_funcs: false,
                };
                last_tpe = self.analyze_expr_step(&mut pass_ctx, expr, expect)?;
                any_agg = pass_ctx.use_agg_funcs;
                if self.combined_epoch() == epoch_before {
                    ctx.use_agg_funcs |= any_agg;
                    return Ok(last_tpe);
                }
                if pass + 1 == MAX_FIXPOINT_PASSES {
                    return Err(AnalysisError::RecursionLimitExceeded(
                        node.attrs.pos.line,
                        node.attrs.pos.col,
                    ));
                }
            }
            ctx.use_agg_funcs |= any_agg;
            return Ok(last_tpe);
        }

        self.analyze_expr_step(ctx, expr, expect)
    }

    fn analyze_expr_step(
        &mut self,
        ctx: &mut AnalysisContext,
        expr: ExprRef,
        expect: Type,
    ) -> AnalysisResult<Type> {
        let node = self.arena.exprs.get(expr);
        self.arena.check_type_depth(expect, node.attrs.pos)?;
        let expect = self.arena.types.ensure_mutable_type(expect);
        let current_epoch = self.combined_epoch();

        if let Some(&cached) = self.expr_types.get(&expr.ptr.idx)
            && cached.epoch == current_epoch
            && !(cached.uses_agg && !ctx.allow_agg_func)
            && !self.arena.has_new_refinement(cached.tpe, expect)
        {
            if cached.uses_agg {
                ctx.use_agg_funcs = true;
            }
            if cached.is_null && !matches!(expect, Type::Unspecified) {
                return Err(AnalysisError::TypeMismatch(
                    node.attrs.pos.line,
                    node.attrs.pos.col,
                    display_type(self.arena, expect),
                    "Null".to_owned(),
                ));
            }
            return self.arena.type_check(node.attrs, cached.tpe, expect);
        }

        self.enter_recursion(node.attrs.pos)?;
        let mut sub_ctx = AnalysisContext {
            allow_agg_func: ctx.allow_agg_func,
            use_agg_funcs: false,
        };
        let res = self.analyze_expr_inner(&mut sub_ctx, expr, node.attrs, node.value, expect);
        self.depth -= 1;

        ctx.use_agg_funcs |= sub_ctx.use_agg_funcs;

        if let Ok(resolved) = res {
            let is_null = self.is_expr_known_null(expr)?;
            if is_null {
                self.null_exprs.insert(expr.ptr.idx);
            }
            self.expr_types.insert(
                expr.ptr.idx,
                CachedExpr {
                    tpe: resolved,
                    uses_agg: sub_ctx.use_agg_funcs,
                    is_null,
                    epoch: self.combined_epoch(),
                },
            );
        }

        res
    }

    fn analyze_expr_inner(
        &mut self,
        ctx: &mut AnalysisContext,
        expr: ExprRef,
        attrs: Attrs,
        value: Value,
        expect: Type,
    ) -> AnalysisResult<Type> {
        match value {
            Value::Int(_) | Value::Float(_) => self.arena.type_check(attrs, expect, Type::Number),
            Value::String(_) => self.arena.type_check(attrs, expect, Type::String),
            Value::Bool(_) => self.arena.type_check(attrs, expect, Type::Bool),
            Value::Null => {
                self.null_exprs.insert(expr.ptr.idx);
                if matches!(expect, Type::Unspecified) {
                    return Ok(Type::Unspecified);
                }
                Err(AnalysisError::TypeMismatch(
                    attrs.pos.line,
                    attrs.pos.col,
                    display_type(self.arena, expect),
                    "Null".to_owned(),
                ))
            }

            Value::Id(id) => {
                if self.scope.null_bindings.contains(&id) {
                    self.null_exprs.insert(expr.ptr.idx);
                    if matches!(expect, Type::Unspecified) {
                        return Ok(Type::Unspecified);
                    }
                    return Err(AnalysisError::TypeMismatch(
                        attrs.pos.line,
                        attrs.pos.col,
                        display_type(self.arena, expect),
                        "Null".to_owned(),
                    ));
                }

                let current_tpe = if let Some(tpe) = self.scope.get(id) {
                    Some((true, tpe))
                } else if let Some(tpe) = self.local_globals.get(id) {
                    Some((false, tpe))
                } else if let Some(tpe) = self.options.default_scope.get(id)
                    && !matches!(tpe, Type::App { .. })
                {
                    self.arena.check_type_depth(tpe, attrs.pos)?;
                    let cloned = self.arena.types.alloc_type(tpe);
                    self.local_globals.declare(id, cloned);
                    Some((false, cloned))
                } else {
                    None
                };

                if let Some((is_local, cur_tpe)) = current_tpe {
                    let resolved = self.arena.type_check(attrs, cur_tpe, expect)?;
                    let refined = self.arena.refine_type(attrs, cur_tpe, resolved)?;
                    self.arena.check_type_depth(refined, attrs.pos)?;
                    let changed = if is_local {
                        self.scope.update_changed(id, refined)
                    } else {
                        self.local_globals.update_changed(id, refined)
                    };
                    if changed {
                        self.scope_epoch += 1;
                    }
                    self.flush_dirty_record_depths(attrs.pos)?;
                    Ok(resolved)
                } else {
                    Err(AnalysisError::VariableUndeclared(
                        attrs.pos.line,
                        attrs.pos.col,
                        self.arena.strings.get(id).to_owned(),
                    ))
                }
            }

            Value::Array(exprs) => self.analyze_array(ctx, expr, attrs, exprs, expect),
            Value::Record(fields) => self.analyze_record(ctx, expr, attrs, fields, expect),
            Value::Access(access) => self.analyze_access(ctx, expr, attrs, access, expect),
            Value::Index(index) => self.analyze_index(ctx, expr, attrs, index, expect),
            Value::App(app) => self.analyze_app(ctx, attrs, app, expect),
            Value::Binary(binary) => self.analyze_binary(ctx, attrs, binary, expect),
            Value::Unary(unary) => self.analyze_unary(ctx, attrs, unary, expect),
            Value::Group(inner) => {
                let res = self.analyze_expr(ctx, inner, expect)?;
                if self.is_expr_known_null(inner)? {
                    self.null_exprs.insert(expr.ptr.idx);
                }
                Ok(res)
            }
        }
    }

    fn analyze_array(
        &mut self,
        ctx: &mut AnalysisContext,
        expr: ExprRef,
        attrs: Attrs,
        exprs: VecRef,
        expect: Type,
    ) -> AnalysisResult<Type> {
        let mut expect_null_array = false;
        let initial_elem_expect = match expect {
            Type::Unspecified => Type::Unspecified,
            Type::Array(inner) => {
                expect_null_array = self.arena.types.null_array_types.contains(&inner.idx);
                self.arena.types.get_type(inner)
            }
            other => {
                let actual = self.project_type(expr, self.depth)?;
                return Err(AnalysisError::TypeMismatch(
                    attrs.pos.line,
                    attrs.pos.col,
                    display_type(self.arena, other),
                    display_type(self.arena, actual),
                ));
            }
        };

        let len = self.arena.exprs.vec(exprs).len();
        let mut elem_types = Vec::with_capacity(len);
        let mut unified_elem = initial_elem_expect;
        let mut has_null = false;
        let mut has_non_null = false;
        for idx in 0..len {
            let elem = self.arena.exprs.vec_get(exprs, idx);
            let inferred = self.analyze_expr(ctx, elem, initial_elem_expect)?;
            let elem_is_null = self.is_expr_known_null(elem)?;
            if expect_null_array && (!elem_is_null || !matches!(inferred, Type::Unspecified)) {
                let actual_arr = self.arena.types.alloc_array_of(inferred);
                return Err(AnalysisError::TypeMismatch(
                    attrs.pos.line,
                    attrs.pos.col,
                    "[]Null".to_owned(),
                    display_type(self.arena, actual_arr),
                ));
            }
            if elem_is_null {
                has_null = true;
            } else {
                has_non_null = true;
            }
            if has_null && has_non_null {
                let actual_arr = self.arena.types.alloc_array_of(inferred);
                return Err(AnalysisError::TypeMismatch(
                    attrs.pos.line,
                    attrs.pos.col,
                    "[]Null".to_owned(),
                    display_type(self.arena, actual_arr),
                ));
            }
            elem_types.push((elem, inferred));
            unified_elem = self.arena.type_check(attrs, unified_elem, inferred)?;
        }

        for (elem, prev_inferred) in elem_types {
            if self.arena.has_new_refinement(prev_inferred, unified_elem) {
                self.analyze_expr(ctx, elem, unified_elem)?;
            }
        }

        let arr_tpe = if has_null && !has_non_null && matches!(unified_elem, Type::Unspecified) {
            self.arena.types.alloc_null_array()
        } else {
            self.arena.types.alloc_array_of(unified_elem)
        };
        self.arena.check_type_depth(arr_tpe, attrs.pos)?;
        Ok(arr_tpe)
    }

    fn analyze_record(
        &mut self,
        ctx: &mut AnalysisContext,
        expr: ExprRef,
        attrs: Attrs,
        fields: RecRef,
        expect: Type,
    ) -> AnalysisResult<Type> {
        let mut seen =
            FxHashSet::with_capacity_and_hasher(self.arena.exprs.rec(fields).len(), FxBuildHasher);
        for idx in self.arena.exprs.rec_idxes(fields) {
            let field = self.arena.exprs.rec_get(fields, idx);
            if !seen.insert(field.name) {
                return Err(AnalysisError::DuplicateField(
                    field.attrs.pos.line,
                    field.attrs.pos.col,
                    self.arena.strings.get(field.name).to_owned(),
                ));
            }
        }

        if matches!(expect, Type::Unspecified) {
            let field_count = self.arena.exprs.rec(fields).len();
            let mut record = self.arena.types.take_record_map(field_count);
            let mut null_keys = Vec::new();
            for idx in 0..field_count {
                let field = self.arena.exprs.rec_get(fields, idx);
                let field_tpe = self.analyze_expr(ctx, field.expr, Type::Unspecified)?;
                if matches!(field_tpe, Type::Unspecified) && self.is_expr_known_null(field.expr)? {
                    null_keys.push(field.name);
                }
                record.insert(field.name, field_tpe);
            }
            let rec_handle = self.arena.types.alloc_record(record);
            for k in null_keys {
                self.arena
                    .types
                    .null_record_fields
                    .insert((rec_handle.id, k));
            }
            let rec_tpe = Type::Record(rec_handle);
            self.arena.check_type_depth(rec_tpe, attrs.pos)?;
            return Ok(rec_tpe);
        }

        if let Type::Record(rec) = expect
            && let Some(closed_rec) =
                self.analyze_record_against_expected(ctx, attrs, fields, rec, &seen)?
        {
            return Ok(closed_rec);
        }

        let actual = self.project_type(expr, self.depth)?;
        Err(AnalysisError::TypeMismatch(
            attrs.pos.line,
            attrs.pos.col,
            display_type(self.arena, expect),
            display_type(self.arena, actual),
        ))
    }

    fn record_matches_key_set(&self, rec: Record, seen: &FxHashSet<StrRef>) -> bool {
        if self.arena.types.is_record_open(rec) {
            self.arena
                .types
                .get_record(rec)
                .keys()
                .all(|k| seen.contains(k))
        } else {
            self.arena.types.record_len(rec) == seen.len()
        }
    }

    fn analyze_record_against_expected(
        &mut self,
        ctx: &mut AnalysisContext,
        attrs: Attrs,
        fields: RecRef,
        rec: Record,
        seen: &FxHashSet<StrRef>,
    ) -> AnalysisResult<Option<Type>> {
        if !self.record_matches_key_set(rec, seen) {
            return Ok(None);
        }

        let rec_is_open = self.arena.types.is_record_open(rec);
        let mut result_fields =
            FxHashMap::with_capacity_and_hasher(self.arena.exprs.rec(fields).len(), FxBuildHasher);
        let mut null_keys = Vec::new();

        for idx in self.arena.exprs.rec_idxes(fields) {
            let field = self.arena.exprs.rec_get(fields, idx);
            let initial_expect = self.arena.types.record_get(rec, field.name);
            if initial_expect.is_none() && !rec_is_open {
                return Err(AnalysisError::FieldUndeclared(
                    field.attrs.pos.line,
                    field.attrs.pos.col,
                    self.arena.strings.get(field.name).to_owned(),
                ));
            }

            let resolved =
                self.analyze_expr(ctx, field.expr, initial_expect.unwrap_or(Type::Unspecified))?;

            let field_is_null = self.is_expr_known_null(field.expr)?;
            if self
                .arena
                .types
                .null_record_fields
                .contains(&(rec.id, field.name))
                && (!field_is_null || !matches!(resolved, Type::Unspecified))
            {
                return Err(AnalysisError::TypeMismatch(
                    field.attrs.pos.line,
                    field.attrs.pos.col,
                    "Null".to_owned(),
                    display_type(self.arena, resolved),
                ));
            }

            let unified = match self.arena.types.record_get(rec, field.name) {
                Some(cur_in_rec) => self.arena.type_check(field.attrs, cur_in_rec, resolved)?,
                None => resolved,
            };
            if matches!(unified, Type::Unspecified) && field_is_null {
                null_keys.push(field.name);
            }
            result_fields.insert(field.name, unified);
        }

        if !self.record_matches_key_set(rec, seen) {
            return Ok(None);
        }

        let rec_handle = self.arena.types.alloc_record(result_fields);
        for k in null_keys {
            self.arena
                .types
                .null_record_fields
                .insert((rec_handle.id, k));
        }
        let closed_rec = Type::Record(rec_handle);
        self.arena.check_type_depth(closed_rec, attrs.pos)?;
        Ok(Some(closed_rec))
    }

    fn analyze_app(
        &mut self,
        ctx: &mut AnalysisContext,
        attrs: Attrs,
        app: App,
        expect: Type,
    ) -> AnalysisResult<Type> {
        let Some(Type::App {
            args,
            result,
            aggregate,
        }) = self.options.default_scope.get(app.func)
        else {
            return Err(AnalysisError::FuncUndeclared(
                attrs.pos.line,
                attrs.pos.col,
                self.arena.strings.get(app.func).to_owned(),
            ));
        };

        let args_actual_len = self.arena.exprs.vec(app.args).len();
        let args_decl_len = self.arena.types.get_args(args.values).len();

        if !(args_actual_len >= args.needed && args_actual_len <= args_decl_len) {
            return Err(AnalysisError::FunWrongArgumentCount(
                attrs.pos.line,
                attrs.pos.col,
                self.arena.strings.get(app.func).to_owned(),
            ));
        }

        if aggregate && !ctx.allow_agg_func {
            return Err(AnalysisError::WrongAggFunUsage(
                attrs.pos.line,
                attrs.pos.col,
                self.arena.strings.get(app.func).to_owned(),
            ));
        }

        if aggregate {
            ctx.use_agg_funcs = true;
        }

        let arg_types = self.arena.types.args_idxes(args.values);
        let args_idxes = self.arena.exprs.vec_idxes(app.args);
        for (val_idx, tpe_idx) in args_idxes.zip(arg_types) {
            let arg = self.arena.exprs.vec_get(app.args, val_idx);
            let raw_tpe = self.arena.types.args_get(args.values, tpe_idx);
            self.arena.check_type_depth(raw_tpe, attrs.pos)?;
            let expected_arg_tpe = self.arena.types.alloc_type(raw_tpe);
            let mut arg_ctx = AnalysisContext {
                allow_agg_func: false,
                use_agg_funcs: false,
            };
            self.analyze_expr(&mut arg_ctx, arg, expected_arg_tpe)?;
        }

        let raw_return_tpe = self.arena.types.get_type(result);
        self.arena.check_type_depth(raw_return_tpe, attrs.pos)?;
        let return_tpe = self.arena.types.alloc_type(raw_return_tpe);
        self.arena.type_check(attrs, expect, return_tpe)
    }

    fn analyze_binary(
        &mut self,
        ctx: &mut AnalysisContext,
        attrs: Attrs,
        binary: Binary,
        expect: Type,
    ) -> AnalysisResult<Type> {
        match binary.operator {
            Operator::Add | Operator::Sub | Operator::Mul | Operator::Div | Operator::Mod => {
                self.analyze_expr(ctx, binary.lhs, Type::Number)?;
                self.analyze_expr(ctx, binary.rhs, Type::Number)?;
                self.arena.type_check(attrs, expect, Type::Number)
            }

            Operator::Eq | Operator::Neq => {
                self.analyze_comparison(ctx, attrs, binary, expect, false)
            }

            Operator::Lt | Operator::Lte | Operator::Gt | Operator::Gte => {
                self.analyze_comparison(ctx, attrs, binary, expect, true)
            }

            Operator::Contains => self.analyze_contains(ctx, attrs, binary, expect),

            Operator::And | Operator::Or | Operator::Xor => {
                self.analyze_expr(ctx, binary.lhs, Type::Bool)?;
                self.analyze_expr(ctx, binary.rhs, Type::Bool)?;
                self.arena.type_check(attrs, expect, Type::Bool)
            }

            Operator::As => {
                self.analyze_expr(ctx, binary.lhs, Type::Unspecified)?;
                let rhs = self.arena.exprs.get(binary.rhs);
                if let Value::Id(name) = rhs.value {
                    if let Some(tpe) = resolve_type(self.arena, name) {
                        return self.arena.type_check(attrs, expect, tpe);
                    }
                    return Err(AnalysisError::UnknownType(
                        rhs.attrs.pos.line,
                        rhs.attrs.pos.col,
                        self.arena.strings.get(name).to_owned(),
                    ));
                }

                Err(AnalysisError::UnknownType(
                    rhs.attrs.pos.line,
                    rhs.attrs.pos.col,
                    "<invalid>".to_owned(),
                ))
            }

            Operator::Not => Err(AnalysisError::TypeMismatch(
                attrs.pos.line,
                attrs.pos.col,
                display_type(self.arena, expect),
                "NOT".to_owned(),
            )),
        }
    }

    fn analyze_contains(
        &mut self,
        ctx: &mut AnalysisContext,
        attrs: Attrs,
        binary: Binary,
        expect: Type,
    ) -> AnalysisResult<Type> {
        if let Some(null_pos) = self.is_null_literal_expr(binary.lhs)? {
            return Err(AnalysisError::ExpectArray(
                null_pos.line,
                null_pos.col,
                "Null".to_owned(),
            ));
        }
        if self.is_expr_known_null(binary.lhs)? {
            return Err(AnalysisError::ExpectArray(
                attrs.pos.line,
                attrs.pos.col,
                "Null".to_owned(),
            ));
        }

        let any_arr = self.arena.types.alloc_array_of(Type::Unspecified);
        let lhs_tpe = self.analyze_expr(ctx, binary.lhs, any_arr)?;

        let (lhs_is_null_arr, lhs_elem) = match lhs_tpe {
            Type::Array(inner) => (
                self.arena.types.null_array_types.contains(&inner.idx),
                self.arena.types.get_type(inner),
            ),
            other => {
                return Err(AnalysisError::ExpectArray(
                    attrs.pos.line,
                    attrs.pos.col,
                    display_type(self.arena, other),
                ));
            }
        };

        let rhs_tpe = self.analyze_expr(ctx, binary.rhs, lhs_elem)?;
        let rhs_is_null = self.is_expr_known_null(binary.rhs)?;
        if lhs_is_null_arr && (!rhs_is_null || !matches!(rhs_tpe, Type::Unspecified)) {
            return Err(AnalysisError::TypeMismatch(
                attrs.pos.line,
                attrs.pos.col,
                "Null".to_owned(),
                display_type(self.arena, rhs_tpe),
            ));
        }

        if rhs_is_null && !lhs_is_null_arr {
            let null_arr = self.arena.types.alloc_null_array();
            self.analyze_expr(ctx, binary.lhs, null_arr)?;
        } else if self.arena.has_new_refinement(lhs_elem, rhs_tpe) {
            let concrete_arr = self.arena.types.alloc_array_of(rhs_tpe);
            self.analyze_expr(ctx, binary.lhs, concrete_arr)?;
        }

        self.arena.type_check(attrs, expect, Type::Bool)
    }

    fn analyze_comparison(
        &mut self,
        ctx: &mut AnalysisContext,
        attrs: Attrs,
        binary: Binary,
        expect: Type,
        require_ordered: bool,
    ) -> AnalysisResult<Type> {
        let lhs_lit_null = self.is_null_literal_expr(binary.lhs)?;
        let rhs_lit_null = self.is_null_literal_expr(binary.rhs)?;

        if require_ordered {
            if let Some(pos) = lhs_lit_null.or(rhs_lit_null) {
                return Err(AnalysisError::TypeMismatch(
                    pos.line,
                    pos.col,
                    "ordered scalar".to_owned(),
                    "Null".to_owned(),
                ));
            }
        } else if lhs_lit_null.is_some() || rhs_lit_null.is_some() {
            if lhs_lit_null.is_none() {
                let lhs_tpe = self.analyze_expr(ctx, binary.lhs, Type::Unspecified)?;
                if matches!(lhs_tpe, Type::App { .. }) {
                    return Err(AnalysisError::TypeMismatch(
                        attrs.pos.line,
                        attrs.pos.col,
                        "comparable value".to_owned(),
                        display_type(self.arena, lhs_tpe),
                    ));
                }
            }
            if rhs_lit_null.is_none() {
                let rhs_tpe = self.analyze_expr(ctx, binary.rhs, Type::Unspecified)?;
                if matches!(rhs_tpe, Type::App { .. }) {
                    return Err(AnalysisError::TypeMismatch(
                        attrs.pos.line,
                        attrs.pos.col,
                        "comparable value".to_owned(),
                        display_type(self.arena, rhs_tpe),
                    ));
                }
            }
            return self.arena.type_check(attrs, expect, Type::Bool);
        }

        let check_allowed = |arena: &Arena, tpe: Type| -> AnalysisResult<()> {
            if require_ordered && !is_orderable_type(tpe) {
                return Err(AnalysisError::TypeMismatch(
                    attrs.pos.line,
                    attrs.pos.col,
                    "ordered scalar".to_owned(),
                    display_type(arena, tpe),
                ));
            }
            if !require_ordered && matches!(tpe, Type::App { .. }) {
                return Err(AnalysisError::TypeMismatch(
                    attrs.pos.line,
                    attrs.pos.col,
                    "comparable value".to_owned(),
                    display_type(arena, tpe),
                ));
            }
            Ok(())
        };

        let lhs_tpe = self.analyze_expr(ctx, binary.lhs, Type::Unspecified)?;
        if require_ordered && self.is_expr_known_null(binary.lhs)? {
            return Err(AnalysisError::TypeMismatch(
                attrs.pos.line,
                attrs.pos.col,
                "ordered scalar".to_owned(),
                "Null".to_owned(),
            ));
        }
        check_allowed(self.arena, lhs_tpe)?;

        let rhs_expect = if !require_ordered && self.is_expr_known_null(binary.lhs)? {
            Type::Unspecified
        } else {
            lhs_tpe
        };
        let rhs_tpe = self.analyze_expr(ctx, binary.rhs, rhs_expect)?;
        if require_ordered && self.is_expr_known_null(binary.rhs)? {
            return Err(AnalysisError::TypeMismatch(
                attrs.pos.line,
                attrs.pos.col,
                "ordered scalar".to_owned(),
                "Null".to_owned(),
            ));
        }
        check_allowed(self.arena, rhs_tpe)?;

        if !self.is_expr_known_null(binary.rhs)? && self.arena.has_new_refinement(lhs_tpe, rhs_tpe)
        {
            self.analyze_expr(ctx, binary.lhs, rhs_tpe)?;
        }

        self.arena.type_check(attrs, expect, Type::Bool)
    }

    fn analyze_unary(
        &mut self,
        ctx: &mut AnalysisContext,
        attrs: Attrs,
        unary: Unary,
        expect: Type,
    ) -> AnalysisResult<Type> {
        match unary.operator {
            Operator::Add | Operator::Sub => {
                self.analyze_expr(ctx, unary.expr, Type::Number)?;
                self.arena.type_check(attrs, expect, Type::Number)
            }
            Operator::Not => {
                self.analyze_expr(ctx, unary.expr, Type::Bool)?;
                self.arena.type_check(attrs, expect, Type::Bool)
            }
            other => Err(AnalysisError::TypeMismatch(
                attrs.pos.line,
                attrs.pos.col,
                display_type(self.arena, expect),
                other.to_string(),
            )),
        }
    }

    fn analyze_index(
        &mut self,
        ctx: &mut AnalysisContext,
        expr: ExprRef,
        attrs: Attrs,
        index: Index,
        expect: Type,
    ) -> AnalysisResult<Type> {
        self.analyze_expr(ctx, index.index, Type::Number)?;
        if let Some(null_pos) = self.is_null_literal_expr(index.target)? {
            return Err(AnalysisError::ExpectArray(
                null_pos.line,
                null_pos.col,
                "Null".to_owned(),
            ));
        }

        let target_tpe = self.analyze_expr(ctx, index.target, Type::Unspecified)?;
        if self.is_expr_known_null(index.target)? {
            return Err(AnalysisError::ExpectArray(
                attrs.pos.line,
                attrs.pos.col,
                "Null".to_owned(),
            ));
        }

        match target_tpe {
            Type::Unspecified => {
                let arr_tpe = self.arena.types.alloc_array_of(expect);
                self.arena.check_type_depth(arr_tpe, attrs.pos)?;
                self.analyze_expr(ctx, index.target, arr_tpe)?;
                Ok(expect)
            }
            Type::Array(elem_ref) => {
                if self.arena.types.null_array_types.contains(&elem_ref.idx) {
                    self.null_exprs.insert(expr.ptr.idx);
                    if !matches!(expect, Type::Unspecified) {
                        return Err(AnalysisError::TypeMismatch(
                            attrs.pos.line,
                            attrs.pos.col,
                            display_type(self.arena, expect),
                            "Null".to_owned(),
                        ));
                    }
                    return Ok(Type::Unspecified);
                }

                let elem_tpe = self.arena.types.get_type(elem_ref);
                let resolved = self.arena.type_check(attrs, elem_tpe, expect)?;
                let refined_elem = self.arena.pure_refine_type(attrs, elem_tpe, resolved)?;
                if self.arena.has_new_refinement(elem_tpe, refined_elem) {
                    let arr_tpe = self.arena.types.alloc_array_of(refined_elem);
                    self.arena.check_type_depth(arr_tpe, attrs.pos)?;
                    self.analyze_expr(ctx, index.target, arr_tpe)?;
                }
                self.arena.check_type_depth(resolved, attrs.pos)?;
                Ok(resolved)
            }
            other => Err(AnalysisError::ExpectArray(
                attrs.pos.line,
                attrs.pos.col,
                display_type(self.arena, other),
            )),
        }
    }

    fn analyze_access(
        &mut self,
        ctx: &mut AnalysisContext,
        expr: ExprRef,
        attrs: Attrs,
        access: Access,
        expect: Type,
    ) -> AnalysisResult<Type> {
        if let Some(null_pos) = self.is_null_literal_expr(access.target)? {
            return Err(AnalysisError::ExpectRecord(
                null_pos.line,
                null_pos.col,
                "Null".to_owned(),
            ));
        }

        if let Some(res) = self.try_analyze_binding_access(expr, attrs, access, expect) {
            return res;
        }

        let target_tpe = self.analyze_expr(ctx, access.target, Type::Unspecified)?;
        if self.is_expr_known_null(access.target)? {
            return Err(AnalysisError::ExpectRecord(
                attrs.pos.line,
                attrs.pos.col,
                "Null".to_owned(),
            ));
        }

        match target_tpe {
            Type::Unspecified => {
                let mut expected_map = FxHashMap::with_capacity_and_hasher(1, FxBuildHasher);
                expected_map.insert(access.field, expect);
                let open_rec = self.arena.types.alloc_open_record(expected_map);
                self.arena
                    .check_type_depth(Type::Record(open_rec), attrs.pos)?;
                self.analyze_expr(ctx, access.target, Type::Record(open_rec))?;
                Ok(expect)
            }
            Type::Record(record) => {
                let is_open = self.arena.types.is_record_open(record);
                if let Some(field_tpe) = self.arena.types.record_get(record, access.field) {
                    if self
                        .arena
                        .types
                        .null_record_fields
                        .contains(&(record.id, access.field))
                    {
                        self.null_exprs.insert(expr.ptr.idx);
                        if !matches!(expect, Type::Unspecified) {
                            return Err(AnalysisError::TypeMismatch(
                                attrs.pos.line,
                                attrs.pos.col,
                                display_type(self.arena, expect),
                                "Null".to_owned(),
                            ));
                        }
                        return Ok(Type::Unspecified);
                    }

                    let resolved = self.arena.type_check(attrs, field_tpe, expect)?;
                    let refined = self.arena.pure_refine_type(attrs, field_tpe, resolved)?;
                    if self.arena.has_new_refinement(field_tpe, refined) {
                        let mut expected_map = self.arena.types.get_record(record).clone();
                        expected_map.insert(access.field, refined);
                        let expected_rec = if is_open {
                            self.arena.types.alloc_open_record(expected_map)
                        } else {
                            self.arena.types.alloc_record(expected_map)
                        };
                        self.arena
                            .check_type_depth(Type::Record(expected_rec), attrs.pos)?;
                        self.analyze_expr(ctx, access.target, Type::Record(expected_rec))?;
                    }
                    self.arena.check_type_depth(resolved, attrs.pos)?;
                    Ok(resolved)
                } else if is_open {
                    let mut expected_map = self.arena.types.get_record(record).clone();
                    expected_map.insert(access.field, expect);
                    let expected_rec = self.arena.types.alloc_open_record(expected_map);
                    self.arena
                        .check_type_depth(Type::Record(expected_rec), attrs.pos)?;
                    self.analyze_expr(ctx, access.target, Type::Record(expected_rec))?;
                    Ok(expect)
                } else {
                    Err(AnalysisError::FieldUndeclared(
                        attrs.pos.line,
                        attrs.pos.col,
                        self.arena.strings.get(access.field).to_owned(),
                    ))
                }
            }
            other => Err(AnalysisError::ExpectRecord(
                attrs.pos.line,
                attrs.pos.col,
                display_type(self.arena, other),
            )),
        }
    }

    fn try_analyze_binding_access(
        &mut self,
        expr: ExprRef,
        attrs: Attrs,
        access: Access,
        expect: Type,
    ) -> Option<AnalysisResult<Type>> {
        let def = match self.resolve_binding_chain(attrs, access, self.depth)? {
            Ok(def) => def,
            Err(err) => return Some(Err(err)),
        };
        if let Err(e) = self.flush_dirty_record_depths(attrs.pos) {
            return Some(Err(e));
        }

        if let Some(field) = def.parent.field
            && self
                .arena
                .types
                .null_record_fields
                .contains(&(def.parent.record.id, field))
        {
            self.null_exprs.insert(expr.ptr.idx);
            if !matches!(expect, Type::Unspecified) {
                return Some(Err(AnalysisError::TypeMismatch(
                    attrs.pos.line,
                    attrs.pos.col,
                    display_type(self.arena, expect),
                    "Null".to_owned(),
                )));
            }
            return Some(Ok(Type::Unspecified));
        }

        let resolved = match self.arena.type_check(attrs, def.tpe, expect) {
            Ok(t) => t,
            Err(e) => return Some(Err(e)),
        };

        if let Some(field) = def.parent.field {
            let refined = match self.arena.refine_type(attrs, def.tpe, resolved) {
                Ok(r) => r,
                Err(e) => return Some(Err(e)),
            };
            if refined != def.tpe {
                if let Err(e) = self
                    .arena
                    .ensure_no_record_cycle(attrs, def.parent.record, refined)
                {
                    return Some(Err(e));
                }
                self.arena
                    .types
                    .record_set(def.parent.record, field, refined);
            }
        }

        if let Err(e) = self.flush_dirty_record_depths(attrs.pos) {
            return Some(Err(e));
        }

        Some(Ok(resolved))
    }

    fn resolve_binding_chain(
        &mut self,
        attrs: Attrs,
        access: Access,
        depth: usize,
    ) -> Option<AnalysisResult<BindingDef>> {
        if depth >= MAX_RECURSION_DEPTH {
            return Some(Err(AnalysisError::RecursionLimitExceeded(
                attrs.pos.line,
                attrs.pos.col,
            )));
        }

        let mut target_expr = access.target;
        let mut cur_depth = depth;
        let mut target_node = self.arena.exprs.get(target_expr);
        while let Value::Group(inner) = target_node.value {
            cur_depth += 1;
            if cur_depth >= MAX_RECURSION_DEPTH {
                return Some(Err(AnalysisError::RecursionLimitExceeded(
                    attrs.pos.line,
                    attrs.pos.col,
                )));
            }
            target_expr = inner;
            target_node = self.arena.exprs.get(target_expr);
        }

        let base_def = match target_node.value {
            Value::Id(id) => match self.resolve_binding_root(target_node.attrs, id) {
                Ok(def) => def,
                Err(err) => return Some(Err(err)),
            },
            Value::Access(inner) => {
                match self.resolve_binding_chain(target_node.attrs, inner, cur_depth + 1)? {
                    Ok(def) => def,
                    Err(err) => return Some(Err(err)),
                }
            }
            _ => return None,
        };

        Some(self.step_binding_field(attrs, base_def, access.field))
    }

    fn resolve_binding_root(&mut self, attrs: Attrs, id: StrRef) -> AnalysisResult<BindingDef> {
        if self.scope.null_bindings.contains(&id) {
            return Err(AnalysisError::ExpectRecord(
                attrs.pos.line,
                attrs.pos.col,
                "Null".to_owned(),
            ));
        }

        let mut instantiated_record = None;
        if matches!(
            self.lookup_or_materialize_variable(id, attrs.pos)?,
            Some((_, Type::Unspecified))
        ) {
            instantiated_record = Some(self.arena.types.instantiate_open_record());
        }

        if let Some((target_scope, cur_tpe)) = self.lookup_or_materialize_variable(id, attrs.pos)? {
            if let Some(record) = instantiated_record {
                target_scope.update_changed(id, Type::Record(record));
                self.scope_epoch += 1;
                return Ok(BindingDef {
                    root_id: id,
                    parent: BindingParent {
                        record,
                        field: None,
                    },
                    tpe: Type::Record(record),
                });
            }
            if let Type::Record(record) = cur_tpe {
                return Ok(BindingDef {
                    root_id: id,
                    parent: BindingParent {
                        record,
                        field: None,
                    },
                    tpe: cur_tpe,
                });
            }
            return Err(AnalysisError::ExpectRecord(
                attrs.pos.line,
                attrs.pos.col,
                display_type(self.arena, cur_tpe),
            ));
        }

        Err(AnalysisError::VariableUndeclared(
            attrs.pos.line,
            attrs.pos.col,
            self.arena.strings.get(id).to_owned(),
        ))
    }

    fn step_binding_field(
        &mut self,
        attrs: Attrs,
        base_def: BindingDef,
        field: StrRef,
    ) -> AnalysisResult<BindingDef> {
        let root_id = base_def.root_id;
        let parent = base_def.parent;
        let tpe = base_def.tpe;

        if matches!(tpe, Type::Unspecified) {
            if let Some(parent_field) = parent.field
                && self
                    .arena
                    .types
                    .null_record_fields
                    .contains(&(parent.record.id, parent_field))
            {
                return Err(AnalysisError::ExpectRecord(
                    attrs.pos.line,
                    attrs.pos.col,
                    "Null".to_owned(),
                ));
            }

            let mut fields_map = FxHashMap::with_capacity_and_hasher(1, FxBuildHasher);
            fields_map.insert(field, Type::Unspecified);
            let record = self.arena.types.alloc_open_record(fields_map);
            if let Some(parent_field) = parent.field {
                self.arena
                    .ensure_no_record_cycle(attrs, parent.record, Type::Record(record))?;
                self.arena
                    .types
                    .record_set(parent.record, parent_field, Type::Record(record));
            }
            return Ok(BindingDef {
                root_id,
                parent: BindingParent {
                    record,
                    field: Some(field),
                },
                tpe: Type::Unspecified,
            });
        }

        if let Type::Record(record) = tpe {
            if let Some(field_tpe) = self.arena.types.record_get(record, field) {
                return Ok(BindingDef {
                    root_id,
                    parent: BindingParent {
                        record,
                        field: Some(field),
                    },
                    tpe: field_tpe,
                });
            }
            if self.arena.types.is_record_open(record) {
                self.arena
                    .types
                    .record_set(record, field, Type::Unspecified);
                return Ok(BindingDef {
                    root_id,
                    parent: BindingParent {
                        record,
                        field: Some(field),
                    },
                    tpe: Type::Unspecified,
                });
            }
            return Err(AnalysisError::FieldUndeclared(
                attrs.pos.line,
                attrs.pos.col,
                self.arena.strings.get(field).to_owned(),
            ));
        }

        Err(AnalysisError::ExpectRecord(
            attrs.pos.line,
            attrs.pos.col,
            display_type(self.arena, tpe),
        ))
    }

    fn project_type(&mut self, node: ExprRef, depth: usize) -> AnalysisResult<Type> {
        let expr_node = self.arena.exprs.get(node);
        Self::check_depth(depth, expr_node.attrs.pos)?;

        let tpe = match expr_node.value {
            Value::Int(_) | Value::Float(_) => Type::Number,
            Value::String(_) => Type::String,
            Value::Bool(_) => Type::Bool,
            Value::Null => Type::Unspecified,
            Value::Id(id) => {
                if let Some(tpe) = self.scope.get(id) {
                    tpe
                } else if let Some(tpe) = self.local_globals.get(id) {
                    tpe
                } else if let Some(tpe) = self.options.default_scope.get(id)
                    && !matches!(tpe, Type::App { .. })
                {
                    tpe
                } else {
                    Type::Unspecified
                }
            }
            Value::Array(exprs) => {
                let mut project = Type::Unspecified;
                for idx in self.arena.exprs.vec_idxes(exprs) {
                    let expr = self.arena.exprs.vec_get(exprs, idx);
                    let tmp = self.project_type(expr, depth + 1)?;
                    if !matches!(tmp, Type::Unspecified) {
                        project = tmp;
                        break;
                    }
                }
                self.arena.types.alloc_array_of(project)
            }
            Value::Record(fields) => {
                let field_count = self.arena.exprs.rec(fields).len();
                let mut props = self.arena.types.take_record_map(field_count);
                for idx in 0..field_count {
                    let field = self.arena.exprs.rec_get(fields, idx);
                    let tpe = self.project_type(field.expr, depth + 1)?;
                    props.insert(field.name, tpe);
                }
                Type::Record(self.arena.types.alloc_record(props))
            }
            Value::Access(access) => {
                let tpe = self.project_type(access.target, depth + 1)?;
                if let Type::Record(record) = tpe {
                    self.arena
                        .types
                        .record_get(record, access.field)
                        .unwrap_or_default()
                } else {
                    Type::Unspecified
                }
            }
            Value::Index(index) => {
                let tpe = self.project_type(index.target, depth + 1)?;
                if let Type::Array(elem_ref) = tpe {
                    self.arena.types.get_type(elem_ref)
                } else {
                    Type::Unspecified
                }
            }
            Value::App(app) => match self.options.default_scope.get(app.func) {
                Some(Type::App { result, .. }) => self.arena.types.get_type(result),
                Some(other) => other,
                None => Type::Unspecified,
            },
            Value::Binary(binary) => match binary.operator {
                Operator::Add | Operator::Sub | Operator::Mul | Operator::Div | Operator::Mod => {
                    Type::Number
                }
                Operator::As => {
                    if let Value::Id(n) = self.arena.exprs.get(binary.rhs).value
                        && let Some(tpe) = resolve_type(self.arena, n)
                    {
                        tpe
                    } else {
                        Type::Unspecified
                    }
                }
                Operator::Eq
                | Operator::Neq
                | Operator::Lt
                | Operator::Lte
                | Operator::Gt
                | Operator::Gte
                | Operator::And
                | Operator::Or
                | Operator::Xor
                | Operator::Contains
                | Operator::Not => Type::Bool,
            },
            Value::Unary(unary) => match unary.operator {
                Operator::Add | Operator::Sub => Type::Number,
                Operator::Not => Type::Bool,
                _ => Type::Unspecified,
            },
            Value::Group(inner) => self.project_type(inner, depth + 1)?,
        };

        Ok(tpe)
    }
}

fn is_orderable_type(tpe: Type) -> bool {
    matches!(
        tpe,
        Type::Unspecified
            | Type::Number
            | Type::String
            | Type::Subject
            | Type::Date
            | Type::Time
            | Type::DateTime
    )
}

impl Arena {
    fn ensure_no_record_cycle(
        &self,
        attrs: Attrs,
        target: Record,
        value: Type,
    ) -> AnalysisResult<()> {
        if self.types.type_references_record(value, target.id) {
            return Err(AnalysisError::TypeMismatch(
                attrs.pos.line,
                attrs.pos.col,
                display_type(self, Type::Record(target)),
                "cyclic record".to_owned(),
            ));
        }
        Ok(())
    }

    /// Checks that `tpe`'s structural nesting depth does not exceed `MAX_TYPE_DEPTH`
    /// using pre-order depth bounding and DAG memoization over `Record` IDs.
    pub(crate) fn check_type_depth(&self, tpe: Type, pos: Pos) -> AnalysisResult<()> {
        let mut memo = FxHashMap::default();
        self.check_type_depth_with_memo(tpe, pos, &mut memo)
    }

    pub(crate) fn check_type_depth_with_memo(
        &self,
        tpe: Type,
        pos: Pos,
        memo: &mut FxHashMap<usize, usize>,
    ) -> AnalysisResult<()> {
        fn height(
            arena: &Arena,
            tpe: Type,
            depth: usize,
            memo: &mut FxHashMap<usize, usize>,
            pos: Pos,
        ) -> AnalysisResult<usize> {
            if depth >= MAX_TYPE_DEPTH {
                return Err(AnalysisError::RecursionLimitExceeded(pos.line, pos.col));
            }
            let h = match tpe {
                Type::Array(elem) => {
                    height(arena, arena.types.get_type(elem), depth + 1, memo, pos)? + 1
                }
                Type::Record(rec) => {
                    if let Some(&cached) = memo.get(&rec.id) {
                        if depth + cached >= MAX_TYPE_DEPTH {
                            return Err(AnalysisError::RecursionLimitExceeded(pos.line, pos.col));
                        }
                        return Ok(cached);
                    }
                    let mut max_child = 0usize;
                    for &val in arena.types.get_record(rec).values() {
                        max_child = max_child.max(height(arena, val, depth + 1, memo, pos)?);
                    }
                    let h = max_child + 1;
                    if depth + h >= MAX_TYPE_DEPTH {
                        return Err(AnalysisError::RecursionLimitExceeded(pos.line, pos.col));
                    }
                    memo.insert(rec.id, h);
                    return Ok(h);
                }
                Type::App { args, result, .. } => {
                    let mut max_child =
                        height(arena, arena.types.get_type(result), depth + 1, memo, pos)?;
                    for &arg in arena.types.get_args(args.values) {
                        max_child = max_child.max(height(arena, arg, depth + 1, memo, pos)?);
                    }
                    max_child + 1
                }
                _ => 0,
            };
            if depth + h >= MAX_TYPE_DEPTH {
                return Err(AnalysisError::RecursionLimitExceeded(pos.line, pos.col));
            }
            Ok(h)
        }

        height(self, tpe, 0, memo, pos)?;
        Ok(())
    }

    /// Returns `true` if `after` supplies strictly more concrete type information than `before`
    /// (such as filling an `Unspecified` slot, adding fields to an open record, or closing an open record).
    pub(crate) fn has_new_refinement(&self, before: Type, after: Type) -> bool {
        let mut visited = FxHashSet::default();
        self.has_new_refinement_inner(before, after, &mut visited)
    }

    fn has_new_refinement_inner(
        &self,
        before: Type,
        after: Type,
        visited: &mut FxHashSet<(usize, usize)>,
    ) -> bool {
        match (before, after) {
            (Type::Unspecified, after) => !matches!(after, Type::Unspecified),
            (Type::Array(a), Type::Array(b)) => {
                let a_null = self.types.null_array_types.contains(&a.idx);
                let b_null = self.types.null_array_types.contains(&b.idx);
                if !a_null && b_null {
                    return true;
                }
                self.has_new_refinement_inner(
                    self.types.get_type(a),
                    self.types.get_type(b),
                    visited,
                )
            }
            (Type::Record(a), Type::Record(b)) => {
                if a.id == b.id || !visited.insert((a.id, b.id)) {
                    return false;
                }
                let a_open = self.types.is_record_open(a);
                let b_open = self.types.is_record_open(b);
                if a_open && !b_open {
                    return true;
                }
                let map_a = self.types.get_record(a);
                let map_b = self.types.get_record(b);
                for (k, &bv) in map_b {
                    let b_null = self.types.null_record_fields.contains(&(b.id, *k));
                    match map_a.get(k) {
                        None if a_open => return true,
                        Some(&av) => {
                            let a_null = self.types.null_record_fields.contains(&(a.id, *k));
                            if (!a_null && b_null) || self.has_new_refinement_inner(av, bv, visited)
                            {
                                return true;
                            }
                        }
                        _ => {}
                    }
                }
                false
            }
            _ => false,
        }
    }

    /// Pure counterpart of [`refine_type`](Arena::refine_type) that computes a refined type
    /// without mutating any existing [`Record`] in-place (preserving `expr_types` cache comparison).
    fn pure_refine_type(
        &mut self,
        attrs: Attrs,
        current: Type,
        resolved: Type,
    ) -> AnalysisResult<Type> {
        let mut memo = FxHashMap::default();
        self.pure_refine_type_inner(attrs, current, resolved, &mut memo)
    }

    fn pure_refine_type_inner(
        &mut self,
        attrs: Attrs,
        current: Type,
        resolved: Type,
        memo: &mut FxHashMap<(usize, usize), Type>,
    ) -> AnalysisResult<Type> {
        match (current, resolved) {
            (Type::Unspecified, other) => Ok(other),
            (Type::Array(cur_elem), Type::Array(res_elem)) => {
                if self.types.null_array_types.contains(&cur_elem.idx)
                    && !matches!(self.types.get_type(res_elem), Type::Unspecified)
                {
                    return Err(AnalysisError::TypeMismatch(
                        attrs.pos.line,
                        attrs.pos.col,
                        display_type(self, resolved),
                        "[]Null".to_owned(),
                    ));
                }
                let cur = self.types.get_type(cur_elem);
                let res = self.types.get_type(res_elem);
                let refined = self.pure_refine_type_inner(attrs, cur, res, memo)?;
                if self.types.null_array_types.contains(&res_elem.idx)
                    && matches!(refined, Type::Unspecified)
                {
                    return Ok(Type::Array(res_elem));
                }
                Ok(self.types.alloc_array_of(refined))
            }
            (Type::Record(cur_rec), Type::Record(res_rec)) => {
                if cur_rec.id == res_rec.id {
                    return Ok(Type::Record(Record {
                        open: self.types.is_record_open(cur_rec),
                        ..cur_rec
                    }));
                }
                if let Some(&cached) = memo.get(&(cur_rec.id, res_rec.id)) {
                    return Ok(cached);
                }
                let cur_open = self.types.is_record_open(cur_rec);
                let res_open = self.types.is_record_open(res_rec);
                let mut new_fields = self.types.get_record(cur_rec).clone();
                let mut null_keys: Vec<StrRef> = new_fields
                    .keys()
                    .copied()
                    .filter(|&k| self.types.null_record_fields.contains(&(cur_rec.id, k)))
                    .collect();

                let res_entries: Vec<(StrRef, Type)> = self
                    .types
                    .get_record(res_rec)
                    .iter()
                    .map(|(&k, &v)| (k, v))
                    .collect();

                for (k, res_v) in res_entries {
                    let res_is_null = self.types.null_record_fields.contains(&(res_rec.id, k));
                    match new_fields.get(&k).copied() {
                        Some(cur_v) => {
                            if self.types.null_record_fields.contains(&(cur_rec.id, k))
                                && !matches!(res_v, Type::Unspecified)
                            {
                                return Err(AnalysisError::TypeMismatch(
                                    attrs.pos.line,
                                    attrs.pos.col,
                                    display_type(self, res_v),
                                    "Null".to_owned(),
                                ));
                            }
                            let refined = self.pure_refine_type_inner(attrs, cur_v, res_v, memo)?;
                            if !matches!(refined, Type::Unspecified) {
                                null_keys.retain(|&nk| nk != k);
                            } else if res_is_null && !null_keys.contains(&k) {
                                null_keys.push(k);
                            }
                            new_fields.insert(k, refined);
                        }
                        None if cur_open => {
                            new_fields.insert(k, res_v);
                            if res_is_null && matches!(res_v, Type::Unspecified) {
                                null_keys.push(k);
                            }
                        }
                        None => {}
                    }
                }

                let rec_handle = if cur_open && res_open {
                    self.types.alloc_open_record(new_fields)
                } else {
                    self.types.alloc_record(new_fields)
                };
                for k in null_keys {
                    self.types.null_record_fields.insert((rec_handle.id, k));
                }
                let out = Type::Record(rec_handle);
                memo.insert((cur_rec.id, res_rec.id), out);
                Ok(out)
            }
            (concrete, _) => Ok(concrete),
        }
    }

    /// Refines `current` using `resolved` without demoting concrete supertypes
    /// (such as `DateTime` → `Date`/`Time` or `Subject` → `String`).
    fn refine_type(&mut self, attrs: Attrs, current: Type, resolved: Type) -> AnalysisResult<Type> {
        let mut visited = FxHashSet::default();
        self.refine_type_inner(attrs, current, resolved, &mut visited)
    }

    fn refine_type_inner(
        &mut self,
        attrs: Attrs,
        current: Type,
        resolved: Type,
        visited: &mut FxHashSet<(usize, usize)>,
    ) -> AnalysisResult<Type> {
        match (current, resolved) {
            (Type::Unspecified, other) => Ok(other),
            (Type::Array(cur_elem), Type::Array(res_elem)) => {
                if self.types.null_array_types.contains(&cur_elem.idx)
                    && !matches!(self.types.get_type(res_elem), Type::Unspecified)
                {
                    return Err(AnalysisError::TypeMismatch(
                        attrs.pos.line,
                        attrs.pos.col,
                        display_type(self, resolved),
                        "[]Null".to_owned(),
                    ));
                }
                let cur = self.types.get_type(cur_elem);
                let res = self.types.get_type(res_elem);
                let refined = self.refine_type_inner(attrs, cur, res, visited)?;
                if self.types.null_array_types.contains(&res_elem.idx)
                    && matches!(refined, Type::Unspecified)
                {
                    return Ok(Type::Array(res_elem));
                }
                Ok(self.types.alloc_array_of(refined))
            }
            (Type::Record(cur_rec), Type::Record(res_rec)) => {
                let cur_open = self.types.is_record_open(cur_rec);
                let res_open = self.types.is_record_open(res_rec);

                if cur_rec.id != res_rec.id && visited.insert((cur_rec.id, res_rec.id)) {
                    let keys: Vec<(StrRef, Type)> = self
                        .types
                        .get_record(res_rec)
                        .iter()
                        .map(|(&k, &v)| (k, v))
                        .collect();
                    for (k, res_v) in keys {
                        let res_is_null = self.types.null_record_fields.contains(&(res_rec.id, k));
                        match self.types.record_get(cur_rec, k) {
                            Some(cur_v) => {
                                if self.types.null_record_fields.contains(&(cur_rec.id, k))
                                    && !matches!(res_v, Type::Unspecified)
                                {
                                    return Err(AnalysisError::TypeMismatch(
                                        attrs.pos.line,
                                        attrs.pos.col,
                                        display_type(self, res_v),
                                        "Null".to_owned(),
                                    ));
                                }
                                let refined =
                                    self.refine_type_inner(attrs, cur_v, res_v, visited)?;
                                if refined != cur_v {
                                    self.ensure_no_record_cycle(attrs, cur_rec, refined)?;
                                    self.types.record_set(cur_rec, k, refined);
                                }
                                if res_is_null && matches!(refined, Type::Unspecified) {
                                    self.types.mark_record_field_null(cur_rec, k);
                                }
                            }
                            None if cur_open => {
                                self.ensure_no_record_cycle(attrs, cur_rec, res_v)?;
                                self.types.record_set(cur_rec, k, res_v);
                                if res_is_null && matches!(res_v, Type::Unspecified) {
                                    self.types.mark_record_field_null(cur_rec, k);
                                }
                            }
                            None => {}
                        }
                    }
                }

                if cur_open && !res_open {
                    self.types.close_record(cur_rec);
                }

                Ok(Type::Record(Record {
                    open: self.types.is_record_open(cur_rec),
                    ..cur_rec
                }))
            }
            (concrete, _) => Ok(concrete),
        }
    }

    /// Purely checks if two types are compatible and returns their unified supertype
    /// without mutating either input record in-place.
    fn type_check(&mut self, attrs: Attrs, this: Type, other: Type) -> Result<Type, AnalysisError> {
        let mut memo = FxHashMap::default();
        self.type_check_inner(attrs, this, other, &mut memo)
    }

    fn type_check_inner(
        &mut self,
        attrs: Attrs,
        this: Type,
        other: Type,
        memo: &mut FxHashMap<(usize, usize), Type>,
    ) -> Result<Type, AnalysisError> {
        match (this, other) {
            (Type::Unspecified, other) => Ok(other),
            (this, Type::Unspecified) => Ok(this),
            (Type::Subject, Type::Subject) => Ok(Type::Subject),

            (Type::Subject, Type::String) | (Type::String, Type::Subject) => Ok(Type::String),

            (Type::Number, Type::Number) => Ok(Type::Number),
            (Type::String, Type::String) => Ok(Type::String),
            (Type::Bool, Type::Bool) => Ok(Type::Bool),
            (Type::Date, Type::Date) => Ok(Type::Date),
            (Type::Time, Type::Time) => Ok(Type::Time),
            (Type::DateTime, Type::DateTime) => Ok(Type::DateTime),

            (Type::DateTime, Type::Date) | (Type::Date, Type::DateTime) => Ok(Type::Date),
            (Type::DateTime, Type::Time) | (Type::Time, Type::DateTime) => Ok(Type::Time),

            (Type::Array(a), Type::Array(b)) => {
                let a_is_null = self.types.null_array_types.contains(&a.idx);
                let b_is_null = self.types.null_array_types.contains(&b.idx);
                let elem_a = self.types.get_type(a);
                let elem_b = self.types.get_type(b);
                if a_is_null && !matches!(elem_b, Type::Unspecified) {
                    return Err(AnalysisError::TypeMismatch(
                        attrs.pos.line,
                        attrs.pos.col,
                        display_type(self, Type::Array(b)),
                        "[]Null".to_owned(),
                    ));
                }
                if b_is_null && !matches!(elem_a, Type::Unspecified) {
                    return Err(AnalysisError::TypeMismatch(
                        attrs.pos.line,
                        attrs.pos.col,
                        display_type(self, Type::Array(a)),
                        "[]Null".to_owned(),
                    ));
                }
                let tpe = self.type_check_inner(attrs, elem_a, elem_b, memo)?;

                if (a_is_null || b_is_null) && matches!(tpe, Type::Unspecified) {
                    return Ok(self.types.alloc_null_array());
                }
                Ok(self.types.alloc_array_of(tpe))
            }

            (Type::Record(a), Type::Record(b)) if a.id == b.id => Ok(Type::Record(Record {
                open: self.types.is_record_open(a),
                ..a
            })),

            (Type::Record(a), Type::Record(b)) if self.can_unify_records(a, b) => {
                self.unify_records(attrs, a, b, memo)
            }

            (
                Type::App {
                    args: a_args,
                    result: a_res,
                    aggregate: a_agg,
                },
                Type::App {
                    args: b_args,
                    result: b_res,
                    aggregate: b_agg,
                },
            ) if self.types.get_args(a_args.values).len()
                == self.types.get_args(b_args.values).len()
                && a_args.needed == b_args.needed
                && a_agg == b_agg =>
            {
                let vec_a = self.types.get_args(a_args.values).to_vec();
                let vec_b = self.types.get_args(b_args.values).to_vec();

                let mut new_args = Vec::with_capacity(vec_a.len());
                for (a_arg, b_arg) in vec_a.into_iter().zip(vec_b) {
                    new_args.push(self.type_check_inner(attrs, a_arg, b_arg, memo)?);
                }

                let res_a = self.types.get_type(a_res);
                let res_b = self.types.get_type(b_res);
                let new_res = self.type_check_inner(attrs, res_a, res_b, memo)?;

                Ok(Type::App {
                    args: FunArgs {
                        values: self.types.alloc_args(&new_args),
                        needed: a_args.needed,
                    },
                    result: self.types.register_type(new_res),
                    aggregate: a_agg,
                })
            }

            (this, other) => Err(AnalysisError::TypeMismatch(
                attrs.pos.line,
                attrs.pos.col,
                display_type(self, this),
                display_type(self, other),
            )),
        }
    }

    fn can_unify_records(&self, a: Record, b: Record) -> bool {
        let map_a = self.types.get_record(a);
        let map_b = self.types.get_record(b);
        let a_open = self.types.is_record_open(a);
        let b_open = self.types.is_record_open(b);

        match (a_open, b_open) {
            (false, false) => self.types.records_have_same_keys(a, b),
            (true, false) => map_a.keys().all(|k| map_b.contains_key(k)),
            (false, true) => map_b.keys().all(|k| map_a.contains_key(k)),
            (true, true) => true,
        }
    }

    fn unify_records(
        &mut self,
        attrs: Attrs,
        a: Record,
        b: Record,
        memo: &mut FxHashMap<(usize, usize), Type>,
    ) -> Result<Type, AnalysisError> {
        if let Some(&cached) = memo.get(&(a.id, b.id)) {
            return Ok(cached);
        }

        let a_open = self.types.is_record_open(a);
        let b_open = self.types.is_record_open(b);
        let mut all_keys: FxHashSet<StrRef> = self.types.get_record(a).keys().copied().collect();
        all_keys.extend(self.types.get_record(b).keys().copied());

        let mut unified_map = FxHashMap::with_capacity_and_hasher(all_keys.len(), FxBuildHasher);
        let mut null_keys = Vec::new();

        for k in all_keys {
            let a_null = self.types.null_record_fields.contains(&(a.id, k));
            let b_null = self.types.null_record_fields.contains(&(b.id, k));
            match (self.types.record_get(a, k), self.types.record_get(b, k)) {
                (Some(av), Some(bv)) => {
                    if a_null && !matches!(bv, Type::Unspecified) {
                        return Err(AnalysisError::TypeMismatch(
                            attrs.pos.line,
                            attrs.pos.col,
                            display_type(self, bv),
                            "Null".to_owned(),
                        ));
                    }
                    if b_null && !matches!(av, Type::Unspecified) {
                        return Err(AnalysisError::TypeMismatch(
                            attrs.pos.line,
                            attrs.pos.col,
                            display_type(self, av),
                            "Null".to_owned(),
                        ));
                    }
                    let resolved = self.type_check_inner(attrs, av, bv, memo)?;
                    self.ensure_no_record_cycle(attrs, a, resolved)?;
                    self.ensure_no_record_cycle(attrs, b, resolved)?;
                    if (a_null || b_null) && matches!(resolved, Type::Unspecified) {
                        null_keys.push(k);
                    }
                    unified_map.insert(k, resolved);
                }
                (None, Some(bv)) if a_open => {
                    self.ensure_no_record_cycle(attrs, a, bv)?;
                    if b_null && matches!(bv, Type::Unspecified) {
                        null_keys.push(k);
                    }
                    unified_map.insert(k, bv);
                }
                (Some(av), None) if b_open => {
                    self.ensure_no_record_cycle(attrs, b, av)?;
                    if a_null && matches!(av, Type::Unspecified) {
                        null_keys.push(k);
                    }
                    unified_map.insert(k, av);
                }
                _ => unreachable!("can_unify_records verified key compatibility"),
            }
        }

        let unified_rec = if a_open && b_open {
            self.types.alloc_open_record(unified_map)
        } else {
            self.types.alloc_record(unified_map)
        };
        for k in null_keys {
            self.types.null_record_fields.insert((unified_rec.id, k));
        }

        let res = Type::Record(unified_rec);
        self.check_type_depth(res, attrs.pos)?;
        memo.insert((a.id, b.id), res);
        Ok(res)
    }
}

/// Converts a type name string to its corresponding [`Type`] variant (case-insensitive).
pub(crate) fn resolve_type_from_str(name: &str) -> Option<Type> {
    if name.eq_ignore_ascii_case("string") {
        Some(Type::String)
    } else if name.eq_ignore_ascii_case("int")
        || name.eq_ignore_ascii_case("float64")
        || name.eq_ignore_ascii_case("number")
    {
        Some(Type::Number)
    } else if name.eq_ignore_ascii_case("boolean") || name.eq_ignore_ascii_case("bool") {
        Some(Type::Bool)
    } else if name.eq_ignore_ascii_case("date") {
        Some(Type::Date)
    } else if name.eq_ignore_ascii_case("time") {
        Some(Type::Time)
    } else if name.eq_ignore_ascii_case("datetime") {
        Some(Type::DateTime)
    } else {
        None
    }
}

pub(crate) fn resolve_type(arena: &Arena, name_ref: StrRef) -> Option<Type> {
    let name = arena.strings.get(name_ref);
    resolve_type_from_str(name)
}

pub(crate) fn display_type(arena: &Arena, tpe: Type) -> String {
    fn go(buffer: &mut String, truncated: &mut bool, depth: usize, arena: &Arena, tpe: Type) {
        if *truncated {
            return;
        }
        if buffer.len() >= MAX_DISPLAY_TYPE_BYTES || depth > MAX_TYPE_DEPTH * 2 {
            buffer.push_str("...");
            *truncated = true;
            return;
        }

        match tpe {
            Type::Unspecified => buffer.push_str("Any"),
            Type::Number => buffer.push_str("Number"),
            Type::String => buffer.push_str("String"),
            Type::Bool => buffer.push_str("Bool"),
            Type::Subject => buffer.push_str("Subject"),
            Type::Date => buffer.push_str("Date"),
            Type::Time => buffer.push_str("Time"),
            Type::DateTime => buffer.push_str("DateTime"),

            Type::Array(tpe) => {
                buffer.push_str("[]");
                go(
                    buffer,
                    truncated,
                    depth + 1,
                    arena,
                    arena.types.get_type(tpe),
                );
            }

            Type::Record(map) => {
                let map = arena.types.get_record(map);
                let mut entries: Vec<(&str, Type)> = map
                    .iter()
                    .map(|(name, value)| (arena.strings.get(*name), *value))
                    .collect();
                entries.sort_unstable_by_key(|(name, _)| *name);

                buffer.push_str("{ ");

                for (idx, (name, value)) in entries.into_iter().enumerate() {
                    if *truncated {
                        break;
                    }
                    if idx != 0 {
                        buffer.push_str(", ");
                    }

                    buffer.push_str(name);
                    buffer.push_str(": ");
                    go(buffer, truncated, depth + 1, arena, value);
                }

                buffer.push_str(" }");
            }

            Type::App {
                args,
                result,
                aggregate,
            } => {
                let fun_args = arena.types.get_args(args.values);
                buffer.push('(');

                for (idx, arg) in fun_args.iter().copied().enumerate() {
                    if *truncated {
                        break;
                    }
                    if idx != 0 {
                        buffer.push_str(", ");
                    }

                    go(buffer, truncated, depth + 1, arena, arg);

                    if idx + 1 > args.needed {
                        buffer.push('?');
                    }
                }

                buffer.push(')');

                if aggregate {
                    buffer.push_str(" => ");
                } else {
                    buffer.push_str(" -> ");
                }

                go(
                    buffer,
                    truncated,
                    depth + 1,
                    arena,
                    arena.types.get_type(result),
                );
            }
        }
    }

    let mut buffer = String::new();
    let mut truncated = false;
    go(&mut buffer, &mut truncated, 0, arena, tpe);
    buffer
}

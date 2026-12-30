#![allow(dead_code)]

use eventql_parser::Session;

/// A named EventQL query workload used across both wall-clock and allocation benchmarks.
#[derive(Debug, Clone, Copy)]
pub struct Workload {
    pub id: &'static str,
    pub category: &'static str,
    pub description: &'static str,
    pub query: &'static str,
}

/// An isolated expression workload for benchmarking `Parser::parse_expr` without lexer overhead.
#[derive(Debug, Clone, Copy)]
pub struct ExprWorkload {
    pub id: &'static str,
    pub description: &'static str,
    pub expr: &'static str,
}

/// An intentionally invalid query workload to benchmark error paths across stages.
#[derive(Debug, Clone, Copy)]
pub struct ErrorWorkload {
    pub id: &'static str,
    pub stage: ErrorStage,
    pub description: &'static str,
    pub query: &'static str,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ErrorStage {
    Lexer,
    Parser,
    Analysis,
}

/// Representative, statically valid EventQL queries covering all language features.
pub const WORKLOADS: &[Workload] = &[
    Workload {
        id: "minimal",
        category: "baseline",
        description: "Smallest valid query (FROM + identity PROJECT INTO)",
        query: "FROM e IN events PROJECT INTO e",
    },
    Workload {
        id: "simple_filter",
        category: "typical",
        description: "Typical WHERE filter, ORDER BY, TOP, and record projection",
        query: concat!(
            "FROM e IN events ",
            "WHERE e.type == \"io.eventsourcingdb.library.book-acquired\" ",
            "AND e.data.price > 25.5 ",
            "ORDER BY e.time DESC ",
            "TOP 10 ",
            "PROJECT INTO { id: e.id, title: e.data.title, price: e.data.price }"
        ),
    },
    Workload {
        id: "nested_fields_and_casts",
        category: "type_inference",
        description: "Deep nested open-record access, AS casts, stdlib calls, CONTAINS, and boolean logic",
        query: concat!(
            "FROM e IN events ",
            "WHERE (e.data.order.customer.address.country == \"DE\" ",
            "OR e.data.order.customer.address.country == \"FR\") ",
            "AND NOT (e.data.order.cancelled == true) ",
            "AND [\"gold\", \"platinum\", \"enterprise\"] CONTAINS LOWER(TRIM(e.data.order.tier)) ",
            "AND YEAR(e.time) >= 2025 ",
            "AND (e.data.order.total * 1.19 - e.data.order.discount) > 100.0 ",
            "ORDER BY e.time DESC ",
            "TOP 50 ",
            "PROJECT INTO { ",
            "id: e.id, ",
            "customer: e.data.order.customer.name, ",
            "city: e.data.order.customer.address.city, ",
            "createdAt: e.data.order.createdAt AS DATETIME, ",
            "amount: e.data.order.total AS FLOAT64, ",
            "normalizedTier: UPPER(e.data.order.tier) ",
            "}"
        ),
    },
    Workload {
        id: "aggregation_group_having",
        category: "aggregation",
        description: "GROUP BY, HAVING, aggregate ORDER BY, and multi-aggregate record projection",
        query: concat!(
            "FROM e IN events ",
            "WHERE e.type == \"io.eventsourcingdb.orders.completed\" ",
            "AND e.data.total >= 10 ",
            "GROUP BY e.data.department ",
            "HAVING SUM(e.data.total) > 1000 AND COUNT() >= 5 ",
            "ORDER BY AVG(e.data.total) DESC ",
            "PROJECT INTO { ",
            "totalRevenue: SUM(e.data.total), ",
            "averageOrder: AVG(e.data.total), ",
            "orderCount: COUNT(), ",
            "minOrder: MIN(e.data.total), ",
            "maxOrder: MAX(e.data.total) ",
            "}"
        ),
    },
    Workload {
        id: "nested_subqueries",
        category: "subqueries",
        description: "3-level nested subqueries exercising scope stacks and projection type propagation",
        query: concat!(
            "FROM summary IN (",
            "  FROM enriched IN (",
            "    FROM e IN events ",
            "    WHERE e.type == \"io.eventsourcingdb.orders.placed\" AND e.data.amount > 0 ",
            "    PROJECT INTO { ",
            "      orderId: e.id, ",
            "      subject: e.subject, ",
            "      amount: e.data.amount, ",
            "      region: e.data.region, ",
            "      occurredAt: e.time ",
            "    }",
            "  ) ",
            "  WHERE enriched.amount >= 50 AND enriched.region != \"test\" ",
            "  ORDER BY enriched.occurredAt DESC ",
            "  PROJECT INTO DISTINCT { ",
            "    orderId: enriched.orderId, ",
            "    amount: enriched.amount, ",
            "    region: enriched.region ",
            "  }",
            ") ",
            "WHERE summary.amount < 10000 ",
            "TOP 25 ",
            "PROJECT INTO summary"
        ),
    },
    Workload {
        id: "heavy_comments_whitespace",
        category: "lexer_stress",
        description: "Realistic multi-line query densely annotated with // comments and indentation",
        query: concat!(
            "// Audit report query for high-value library acquisitions\n",
            "// Maintained by the analytics team — exercises lexer comment/whitespace handling\n",
            "\n",
            "FROM e IN events\n",
            "// Filter to acquisition events within the active catalog\n",
            "WHERE\n",
            "    // Only consider primary book acquisitions\n",
            "    e.type == \"io.eventsourcingdb.library.book-acquired\"\n",
            "    // Exclude test subjects and zero-cost transfers\n",
            "    AND e.subject != \"/books/test\"\n",
            "    AND e.data.price > 15.0\n",
            "    // Check currency allow-list\n",
            "    AND [\"EUR\", \"USD\", \"GBP\"] CONTAINS e.data.currency\n",
            "// Sort newest first\n",
            "ORDER BY e.time DESC\n",
            "// Limit page size for dashboard rendering\n",
            "TOP 100\n",
            "// Project flattened summary record\n",
            "PROJECT INTO {\n",
            "    // CloudEvent envelope fields\n",
            "    id: e.id,\n",
            "    time: e.time,\n",
            "    subject: e.subject,\n",
            "    // Domain payload fields\n",
            "    isbn: e.data.isbn,\n",
            "    title: e.data.title,\n",
            "    price: e.data.price\n",
            "}\n"
        ),
    },
    Workload {
        id: "large_analytics_query",
        category: "complex",
        description: "Large multi-source analytics query with subquery, rich predicates, and 20-field projection",
        query: concat!(
            "FROM ord IN (",
            "  FROM raw IN events ",
            "  WHERE raw.type == \"io.eventsourcingdb.commerce.order-settled\" ",
            "    AND raw.data.status == \"settled\" ",
            "    AND raw.data.subtotal > 0 ",
            "  PROJECT INTO { ",
            "    orderId: raw.id, ",
            "    subject: raw.subject, ",
            "    time: raw.time, ",
            "    source: raw.source, ",
            "    customerId: raw.data.customer.id, ",
            "    customerTier: raw.data.customer.tier, ",
            "    country: raw.data.shipping.country, ",
            "    city: raw.data.shipping.city, ",
            "    postalCode: raw.data.shipping.postalCode, ",
            "    subtotal: raw.data.subtotal, ",
            "    tax: raw.data.tax, ",
            "    discount: raw.data.discount, ",
            "    shippingCost: raw.data.shippingCost, ",
            "    currency: raw.data.currency, ",
            "    channel: raw.data.channel, ",
            "    paymentMethod: raw.data.payment.method, ",
            "    riskScore: raw.data.risk.score, ",
            "    couponCode: raw.data.coupon.code, ",
            "    warehouse: raw.data.fulfillment.warehouse, ",
            "    priority: raw.data.fulfillment.priority ",
            "  }",
            ") ",
            "FROM meta IN \"/tenants/prod\" ",
            "WHERE (ord.subtotal + ord.tax + ord.shippingCost - ord.discount) >= 50.0 ",
            "  AND [\"EUR\", \"USD\", \"GBP\", \"CHF\"] CONTAINS ord.currency ",
            "  AND [\"web\", \"mobile\", \"partner\"] CONTAINS LOWER(ord.channel) ",
            "  AND ord.riskScore < 0.75 ",
            "  AND NOT (ord.country == \"XX\") ",
            "  AND (ord.customerTier == \"enterprise\" OR ord.subtotal > 250.0) ",
            "  AND YEAR(ord.time) >= 2024 ",
            "  AND meta.type == \"io.eventsourcingdb.tenant.config\" ",
            "ORDER BY ord.time DESC ",
            "TOP 200 ",
            "PROJECT INTO DISTINCT { ",
            "  orderId: ord.orderId, ",
            "  tenantSource: meta.source, ",
            "  subject: ord.subject, ",
            "  timestamp: ord.time, ",
            "  customerId: ord.customerId, ",
            "  customerTier: UPPER(ord.customerTier), ",
            "  country: ord.country, ",
            "  city: TRIM(ord.city), ",
            "  postalCode: ord.postalCode, ",
            "  subtotal: ord.subtotal, ",
            "  tax: ord.tax, ",
            "  discount: ord.discount, ",
            "  shippingCost: ord.shippingCost, ",
            "  grandTotal: ROUND(ord.subtotal + ord.tax + ord.shippingCost - ord.discount), ",
            "  currency: ord.currency, ",
            "  channel: LOWER(ord.channel), ",
            "  paymentMethod: ord.paymentMethod, ",
            "  riskScore: ord.riskScore, ",
            "  couponCode: ord.couponCode, ",
            "  warehouse: ord.warehouse, ",
            "  priority: ord.priority ",
            "}"
        ),
    },
];

/// Isolated expression workloads for `Parser::parse_expr`.
pub const EXPR_WORKLOADS: &[ExprWorkload] = &[
    ExprWorkload {
        id: "arithmetic_chain",
        description: "Mixed-precedence arithmetic expression chain exercising Pratt binding powers",
        expr: "(a + b * c - d / e) * (f + g * 2.5 - h / 4.0) + (i * j - k) / (l + m * n - 1.0) + ABS(x - y) * SQRT(z + 1)",
    },
    ExprWorkload {
        id: "boolean_logic",
        description: "Nested boolean, comparison, unary NOT, and CONTAINS predicates",
        expr: "((a == 1 AND b != 2) OR (c >= 10 AND d <= 20)) XOR NOT ([\"x\", \"y\", \"z\"] CONTAINS LOWER(e.data.tag) AND e.data.active == true)",
    },
    ExprWorkload {
        id: "nested_record_array",
        description: "Nested record and array literals with function applications and type casts",
        expr: "{ id: e.id, tags: [\"a\", \"b\", \"c\", LOWER(e.data.kind)], metrics: { score: ROUND(e.data.a * 0.4 + e.data.b * 0.6), count: LEN(e.data.label), ts: e.data.created AS DATETIME } }",
    },
];

/// Error-path workloads to ensure fast and consistent error handling.
pub const ERROR_WORKLOADS: &[ErrorWorkload] = &[
    ErrorWorkload {
        id: "lexer_invalid_char",
        stage: ErrorStage::Lexer,
        description: "Invalid character encountered mid-query during tokenization",
        query: "FROM e IN events WHERE e.id == \"123\" && e.data.price > 10 PROJECT INTO e",
    },
    ErrorWorkload {
        id: "parser_syntax_error",
        stage: ErrorStage::Parser,
        description: "Missing PROJECT INTO clause caught during syntax parsing",
        query: "FROM e IN events WHERE e.type == \"orders.created\" AND e.data.total > 50 ORDER BY e.time DESC",
    },
    ErrorWorkload {
        id: "analysis_type_mismatch",
        stage: ErrorStage::Analysis,
        description: "Type mismatch in WHERE clause caught during static analysis",
        query: "FROM e IN events WHERE e.data.price > 10 AND e.data.price == \"expensive\" PROJECT INTO e",
    },
    ErrorWorkload {
        id: "analysis_agg_in_where",
        stage: ErrorStage::Analysis,
        description: "Disallowed aggregate function in WHERE clause caught during static analysis",
        query: "FROM e IN events WHERE COUNT() > 5 PROJECT INTO e",
    },
];

pub const SCALE_WHERE_SIZES: &[usize] = &[4, 16, 64, 128];
pub const SCALE_PROJECTION_SIZES: &[usize] = &[4, 16, 64, 128];
pub const SCALE_ACCESS_DEPTHS: &[usize] = &[2, 8, 24];
pub const SCALE_SUBQUERY_DEPTHS: &[usize] = &[1, 3, 6];

/// Generates a query with `n` conjunctive predicates in the WHERE clause.
pub fn gen_where_predicates(n: usize) -> String {
    let mut out = String::with_capacity(64 + n * 24);
    out.push_str("FROM e IN events WHERE ");
    for i in 0..n {
        if i > 0 {
            out.push_str(" AND ");
        }
        out.push_str(&format!("e.data.field_{i} == {i}"));
    }
    out.push_str(" PROJECT INTO e");
    out
}

/// Generates a query projecting a record with `n` fields.
pub fn gen_projection_fields(n: usize) -> String {
    let mut out = String::with_capacity(64 + n * 28);
    out.push_str("FROM e IN events PROJECT INTO { ");
    for i in 0..n {
        if i > 0 {
            out.push_str(", ");
        }
        out.push_str(&format!("f_{i}: e.data.field_{i}"));
    }
    out.push_str(" }");
    out
}

/// Generates a query with a nested dot-access chain of depth `depth` under `e.data`.
pub fn gen_access_depth(depth: usize) -> String {
    let mut path = String::from("e.data");
    for i in 0..depth {
        path.push_str(&format!(".lvl_{i}"));
    }
    format!("FROM e IN events WHERE {path} == 42 PROJECT INTO {{ value: {path} }}")
}

/// Generates a query with `depth` levels of nested subqueries.
pub fn gen_subquery_depth(depth: usize) -> String {
    let mut query = String::from(
        "FROM e0 IN events WHERE e0.data.value > 0 PROJECT INTO { id: e0.id, value: e0.data.value }",
    );
    for level in 1..=depth {
        query = format!(
            "FROM e{level} IN ({query}) WHERE e{level}.value > {level} PROJECT INTO {{ id: e{level}.id, value: e{level}.value }}"
        );
    }
    query
}

/// Builds a fresh `Session` pre-populated with the standard library.
pub fn build_stdlib_session() -> Session {
    Session::builder().use_stdlib().build()
}

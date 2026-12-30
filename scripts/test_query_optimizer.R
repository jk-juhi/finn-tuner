# ══════════════════════════════════════════════════════════════════════════════
# test_query_optimizer.R — checks for the built-in SQL analyzer
# ══════════════════════════════════════════════════════════════════════════════
#
# WHAT IT DOES
#   Feeds small SQL snippets to analyze_sql() and checks what comes back: which
#   rules fire, which stay quiet, and what the revised SQL looks like.
#   It stops with an error if any check fails, so it can sit in CI later.
#
# WHAT IT READS / WRITES
#   Reads:  R/7_SQL_Analyzer.R (and nothing else; no Snowflake, no packages)
#   Writes: nothing, only prints to the console.
#
# HOW TO RUN (from the project root, like every script here)
#   Rscript --no-init-file scripts/test_query_optimizer.R

source("R/7_SQL_Analyzer.R")

# ── a tiny test helper ───────────────────────────────────────────────────────
# check("what is being tested", TRUE or FALSE). A failure is remembered and
# reported at the end, so one bad check does not hide the others.
checks_run    <- 0
checks_failed <- character(0)

check <- function(label, ok) {
  checks_run <<- checks_run + 1
  if (!isTRUE(ok)) {
    checks_failed <<- c(checks_failed, label)
    cat("FAIL:", label, "\n")
  }
}

# The ids of all findings in a result, e.g. c("equals_null").
ids_of <- function(result) {
  ids <- character(0)
  for (finding in result$findings) ids <- c(ids, finding$id)
  ids
}


# ── tokenizer ────────────────────────────────────────────────────────────────
tok <- sql_tokenize("SELECT 'it''s' AS \"My Col\", 12.5 FROM t -- note")$tokens
check("tokenizer: a string with '' inside stays one token", "'it''s'" %in% tok$text)
check("tokenizer: a quoted name stays one token", "\"My Col\"" %in% tok$text)
check("tokenizer: 12.5 is one number", "12.5" %in% tok$text && tok$type[tok$text == "12.5"] == "number")
check("tokenizer: the trailing comment is a comment token", tok$type[nrow(tok)] == "comment")
check("tokenizer: words get an upper-case copy", tok$upper[1] == "SELECT")
check("tokenizer: strings get no upper-case copy", tok$upper[tok$text == "'it''s'"] == "")

check("tokenizer: <> is one symbol", "<>" %in% sql_tokenize("a <> b")$tokens$text)
check("tokenizer: :: is one symbol", "::" %in% sql_tokenize("a::date")$tokens$text)

multi <- sql_tokenize("SELECT a\nFROM t\nWHERE b = 1")$tokens
check("tokenizer: line numbers", multi$line[multi$text == "WHERE"] == 3)

check("tokenizer: unterminated string is reported",
      nrow(sql_tokenize("SELECT 'abc")$problems) == 1)
check("tokenizer: unterminated block comment is reported",
      nrow(sql_tokenize("SELECT 1 /* oops")$problems) == 1)
check("tokenizer: a closed string and comment give no problem",
      nrow(sql_tokenize("SELECT 'a' /* b */ -- c")$problems) == 0)
check("tokenizer: empty text gives no tokens", nrow(sql_tokenize("")$tokens) == 0)
check("tokenizer: a $$ string is one token",
      "$$a 'b' c$$" %in% sql_tokenize("SELECT $$a 'b' c$$")$tokens$text)


# ── brackets and blocks ──────────────────────────────────────────────────────
p <- sql_parse("SELECT a FROM (SELECT b FROM t) x WHERE a IN (1, 2)")
check("parse: well-formed SQL is ok", p$ok)
check("parse: two SELECT blocks", length(p$blocks) == 2)
check("parse: the subquery is one level deep", p$blocks[[2]]$depth == 1)
check("parse: outer block has FROM and WHERE", p$blocks[[1]]$from_i > 0 && p$blocks[[1]]$where_i > 0)
check("parse: inner block has FROM but no WHERE", p$blocks[[2]]$from_i > 0 && p$blocks[[2]]$where_i == 0)

p <- sql_parse("WITH a AS (SELECT 1 AS x), b AS (SELECT 2 AS x) SELECT * FROM a")
check("parse: a CTE query has three blocks", length(p$blocks) == 3)
check("parse: the final SELECT is at depth 0", p$blocks[[3]]$depth == 0)

p <- sql_parse("SELECT a FROM t UNION ALL SELECT a FROM u")
check("parse: UNION splits two blocks", length(p$blocks) == 2)
check("parse: the first block stops before UNION",
      p$code$upper[p$blocks[[1]]$end_i + 1L] == "UNION")

p <- sql_parse("SELECT ROW_NUMBER() OVER (ORDER BY a) AS n FROM t")
check("parse: ORDER BY inside OVER is not the block's ORDER BY", p$blocks[[1]]$order_i == 0)

p <- sql_parse("SELECT EXTRACT(year FROM d) FROM t")
check("parse: FROM inside EXTRACT is not the block's FROM",
      p$code$upper[p$blocks[[1]]$from_i] == "FROM" && p$code$depth[p$blocks[[1]]$from_i] == 0)

p <- sql_parse("SELECT a FROM t WHERE x IS DISTINCT FROM y")
check("parse: IS DISTINCT FROM does not count as a FROM clause",
      p$code$upper[p$blocks[[1]]$from_i - 1L] == "A")

p <- sql_parse("SELECT TOP 5 a FROM t")
check("parse: SELECT TOP is noticed", p$blocks[[1]]$has_top)

check("parse: a missing ) is reported", !sql_parse("SELECT (1 + 2 FROM t")$ok)
check("parse: an extra ) is reported", !sql_parse("SELECT 1) FROM t")$ok)
check("parse: a ; inside a string is not a statement end",
      !sql_parse("SELECT ';' FROM t")$extra_statements)

p <- sql_parse("SELECT a FROM t; SELECT b FROM u;")
check("parse: a second statement is noticed", p$extra_statements)
check("parse: only the first statement is kept", p$statement_sql == "SELECT a FROM t")


# ── rule: x = NULL ───────────────────────────────────────────────────────────
r <- analyze_sql("SELECT a FROM t WHERE b = NULL")
check("equals_null: found", "equals_null" %in% ids_of(r))
check("equals_null: it is tagged as a bug", r$findings[[1]]$kind == "bug")
check("equals_null: reported on the right line",
      analyze_sql("SELECT a\nFROM t\nWHERE b = NULL")$findings[[1]]$line == 3)
check("equals_null: <> NULL found", "equals_null" %in% ids_of(analyze_sql("SELECT a FROM t WHERE b <> NULL")))
check("equals_null: != NULL found", "equals_null" %in% ids_of(analyze_sql("SELECT a FROM t WHERE b != NULL")))
check("equals_null: IS NULL is fine", !("equals_null" %in% ids_of(analyze_sql("SELECT a FROM t WHERE b IS NULL"))))
check("equals_null: = NULL inside a string is ignored",
      !("equals_null" %in% ids_of(analyze_sql("SELECT 'x = NULL' FROM t"))))
check("equals_null: = NULL inside a comment is ignored",
      !("equals_null" %in% ids_of(analyze_sql("SELECT a FROM t -- WHERE b = NULL"))))
check("equals_null: UPDATE ... SET c = NULL is a normal assignment",
      !("equals_null" %in% ids_of(analyze_sql("UPDATE t SET c = NULL WHERE id = 1"))))
check("equals_null: CASE WHEN x = NULL is caught",
      "equals_null" %in% ids_of(analyze_sql("SELECT CASE WHEN a = NULL THEN 1 ELSE 0 END FROM t")))

# What each goal does with that edit.
sql_in <- "SELECT a FROM t WHERE b = NULL"
check("goal identical: the = NULL fix is NOT applied (it changes output)",
      analyze_sql(sql_in, goal = "identical")$revised_sql == sql_in)
check("goal identical: ...but the finding is still shown",
      "equals_null" %in% ids_of(analyze_sql(sql_in, goal = "identical")))
check("goal may_change: the = NULL fix is applied",
      analyze_sql(sql_in, goal = "may_change")$revised_sql == "SELECT a FROM t WHERE b IS NULL")
check("goal may_change: the finding is marked applied",
      analyze_sql(sql_in, goal = "may_change")$findings[[1]]$applied)
check("goal check_only: nothing is changed",
      analyze_sql(sql_in, goal = "check_only")$revised_sql == sql_in)
check("goal shrink: the = NULL fix is NOT applied",
      analyze_sql(sql_in, goal = "shrink")$revised_sql == sql_in)
check("edit: x=NULL with no spaces becomes x IS NULL",
      analyze_sql("SELECT a FROM t WHERE b=NULL", goal = "may_change")$revised_sql ==
        "SELECT a FROM t WHERE b IS NULL")
check("edit: <> NULL becomes IS NOT NULL",
      analyze_sql("SELECT a FROM t WHERE b <> NULL", goal = "may_change")$revised_sql ==
        "SELECT a FROM t WHERE b IS NOT NULL")
check("edit: two edits in one query both land",
      analyze_sql("SELECT a FROM t WHERE b = NULL AND c <> NULL", goal = "may_change")$revised_sql ==
        "SELECT a FROM t WHERE b IS NULL AND c IS NOT NULL")
check("edit: comments and layout are kept",
      analyze_sql("SELECT a -- keep me\nFROM t\nWHERE b = NULL", goal = "may_change")$revised_sql ==
        "SELECT a -- keep me\nFROM t\nWHERE b IS NULL")
check("bug checkbox off: the bug finding is hidden",
      length(analyze_sql(sql_in, check_bugs = FALSE)$findings) == 0)


# ── syntax problems and odd input ────────────────────────────────────────────
r <- analyze_sql("SELECT a FROM t WHERE b = 'oops")
check("syntax: an unterminated string is a finding", "unterminated_string" %in% ids_of(r))
check("syntax: the other rules are skipped", !r$parse_ok && !("equals_null" %in% ids_of(r)))
check("syntax: an unclosed bracket is a finding",
      "unclosed_bracket" %in% ids_of(analyze_sql("SELECT (1 + 2 FROM t")))

check("input: empty text is flagged empty", analyze_sql("")$is_empty)
check("input: only spaces is flagged empty", analyze_sql("   \n  ")$is_empty)
check("input: NULL does not crash", analyze_sql(NULL)$is_empty)
check("input: Windows line endings are normalised",
      !grepl("\r", analyze_sql("SELECT a\r\nFROM t")$original_sql, fixed = TRUE))
check("input: text after the first ; is left alone",
      analyze_sql("SELECT a FROM t WHERE b = NULL; SELECT 1", goal = "may_change")$revised_sql ==
        "SELECT a FROM t WHERE b IS NULL; SELECT 1")


# A shortcut used below: does this SQL trigger this rule?
fires <- function(sql, id, goal = "identical") id %in% ids_of(analyze_sql(sql, goal = goal))


# ── the FROM / JOIN reader ───────────────────────────────────────────────────
p <- sql_parse(paste("SELECT * FROM db.s.orders o",
                     "LEFT JOIN customers AS c ON c.id = o.cid,",
                     "(SELECT 1 AS k) q"))
refs <- table_references(p, p$blocks[[1]])
check("refs: three tables are found", length(refs) == 3)
check("refs: aliases are read (dotted name, AS, subquery)",
      identical(vapply(refs, function(r) r$alias, character(1)), c("O", "C", "Q")))
check("refs: kinds are FROM, JOIN, COMMA",
      identical(vapply(refs, function(r) r$kind, character(1)), c("FROM", "JOIN", "COMMA")))
check("refs: the join type is LEFT", refs[[2]]$join_type == "LEFT")
check("refs: the ON clause is found", refs[[2]]$on_i > 0 && refs[[1]]$on_i == 0)
check("refs: a table with no alias is known by its own name",
      table_references(sql_parse("SELECT * FROM db.s.orders"),
                       sql_parse("SELECT * FROM db.s.orders")$blocks[[1]])[[1]]$alias == "ORDERS")
check("refs: LEFT(...) the function is not a LEFT JOIN",
      length(table_references(sql_parse("SELECT * FROM a JOIN b ON LEFT(a.x, 2) = b.y"),
                              sql_parse("SELECT * FROM a JOIN b ON LEFT(a.x, 2) = b.y")$blocks[[1]])) == 2)


# ── rule: NOT IN (subquery) ──────────────────────────────────────────────────
check("not_in: found", fires("SELECT a FROM t WHERE a NOT IN (SELECT b FROM u)", "not_in_subquery"))
check("not_in: NOT IN a literal list is fine", !fires("SELECT a FROM t WHERE a NOT IN (1, 2, 3)", "not_in_subquery"))
check("not_in: IN (subquery) is fine", !fires("SELECT a FROM t WHERE a IN (SELECT b FROM u)", "not_in_subquery"))
check("not_in: inside a string is ignored", !fires("SELECT 'a NOT IN (SELECT 1)' FROM t", "not_in_subquery"))


# ── rule: LEFT JOIN that the WHERE turns into an INNER JOIN ──────────────────
lj <- "SELECT a.id FROM a LEFT JOIN b ON b.id = a.id WHERE b.status = 'X'"
check("left_join: found", fires(lj, "left_join_filtered"))
check("left_join: safe edit applied even when output must stay identical",
      analyze_sql(lj, goal = "identical")$revised_sql ==
        "SELECT a.id FROM a INNER JOIN b ON b.id = a.id WHERE b.status = 'X'")
check("left_join: LEFT OUTER JOIN is replaced whole",
      analyze_sql("SELECT 1 FROM a LEFT OUTER JOIN b ON b.id = a.id WHERE b.x = 1")$revised_sql ==
        "SELECT 1 FROM a INNER JOIN b ON b.id = a.id WHERE b.x = 1")
check("left_join: check_only changes nothing",
      analyze_sql(lj, goal = "check_only")$revised_sql == lj)
check("left_join: found behind an AND",
      fires("SELECT 1 FROM a LEFT JOIN b ON b.id = a.id WHERE a.x = 1 AND b.y > 5", "left_join_filtered"))
check("left_join: IS NOT NULL on the joined table counts",
      fires("SELECT 1 FROM a LEFT JOIN b ON b.id = a.id WHERE b.id IS NOT NULL", "left_join_filtered"))
check("left_join: a table with no alias is matched by name",
      fires("SELECT 1 FROM a LEFT JOIN db.s.orders ON orders.id = a.id WHERE orders.x = 1", "left_join_filtered"))
check("left_join: NOT IN (list) on the joined table counts",
      fires("SELECT 1 FROM a LEFT JOIN b ON b.id = a.id WHERE b.role NOT IN ('x', 'y')", "left_join_filtered"))
check("left_join: IS NULL (anti-join) is fine",
      !fires("SELECT 1 FROM a LEFT JOIN b ON b.id = a.id WHERE b.id IS NULL", "left_join_filtered"))
check("left_join: IS NOT DISTINCT FROM is fine",
      !fires("SELECT 1 FROM a LEFT JOIN b ON b.id = a.id WHERE b.id IS NOT DISTINCT FROM 1", "left_join_filtered"))
check("left_join: a filter on the left table is fine",
      !fires("SELECT 1 FROM a LEFT JOIN b ON b.id = a.id WHERE a.x = 1", "left_join_filtered"))
check("left_join: a condition in ON is fine",
      !fires("SELECT 1 FROM a LEFT JOIN b ON b.id = a.id AND b.status = 'X'", "left_join_filtered"))
check("left_join: an OR in the WHERE is skipped",
      !fires("SELECT 1 FROM a LEFT JOIN b ON b.id = a.id WHERE b.x = 1 OR b.id IS NULL", "left_join_filtered"))
check("left_join: INNER JOIN is fine",
      !fires("SELECT 1 FROM a JOIN b ON b.id = a.id WHERE b.x = 1", "left_join_filtered"))
check("left_join: wrapped in a function (COALESCE) is fine",
      !fires("SELECT 1 FROM a LEFT JOIN b ON b.id = a.id WHERE COALESCE(b.x, 0) = 0", "left_join_filtered"))


# ── rule: join with no condition ─────────────────────────────────────────────
check("cartesian: JOIN with no ON", fires("SELECT * FROM a JOIN b", "cartesian_join"))
check("cartesian: comma join with no =", fires("SELECT * FROM a, b", "cartesian_join"))
check("cartesian: comma join with a WHERE that has no =",
      fires("SELECT * FROM a, b WHERE a.x > 1", "cartesian_join"))
check("cartesian: only the third table is reported",
      sum(ids_of(analyze_sql("SELECT * FROM a JOIN b ON a.id = b.id JOIN c")) == "cartesian_join") == 1)
check("cartesian: JOIN ... ON is fine", !fires("SELECT * FROM a JOIN b ON a.id = b.id", "cartesian_join"))
check("cartesian: JOIN ... USING is fine", !fires("SELECT * FROM a JOIN b USING (id)", "cartesian_join"))
check("cartesian: CROSS JOIN is deliberate", !fires("SELECT * FROM a CROSS JOIN b", "cartesian_join"))
check("cartesian: NATURAL JOIN is fine", !fires("SELECT * FROM a NATURAL JOIN b", "cartesian_join"))
check("cartesian: comma join tied by = in WHERE is fine",
      !fires("SELECT * FROM a, b WHERE a.id = b.id", "cartesian_join"))
check("cartesian: LATERAL FLATTEN needs no ON",
      !fires("SELECT * FROM t, LATERAL FLATTEN(input => t.arr) f", "cartesian_join"))
check("cartesian: a single table is fine", !fires("SELECT * FROM a", "cartesian_join"))


# ── rule: LIMIT without ORDER BY ─────────────────────────────────────────────
check("limit: LIMIT with a WHERE and no ORDER BY",
      fires("SELECT a FROM t WHERE x = 1 LIMIT 10", "limit_without_order"))
check("limit: TOP with a WHERE and no ORDER BY",
      fires("SELECT TOP 5 a FROM t WHERE x = 1", "limit_without_order"))
check("limit: inside a subquery", fires("SELECT a FROM (SELECT a FROM t WHERE x = 1 LIMIT 5) s", "limit_without_order"))
check("limit: a plain preview is fine", !fires("SELECT a FROM t LIMIT 10", "limit_without_order"))
check("limit: with ORDER BY is fine", !fires("SELECT a FROM t WHERE x = 1 ORDER BY a LIMIT 10", "limit_without_order"))
check("limit: LIMIT 0 is fine", !fires("SELECT a FROM t WHERE x = 1 LIMIT 0", "limit_without_order"))
check("limit: one aggregate row is fine", !fires("SELECT MAX(a) FROM t WHERE x = 1 LIMIT 1", "limit_without_order"))


# ── rule: aggregate in WHERE ─────────────────────────────────────────────────
check("agg_where: found", fires("SELECT a FROM t WHERE COUNT(*) > 1", "aggregate_in_where"))
check("agg_where: HAVING is fine", !fires("SELECT a FROM t GROUP BY a HAVING COUNT(*) > 1", "aggregate_in_where"))
check("agg_where: inside a subquery is fine",
      !fires("SELECT a FROM t WHERE x > (SELECT MAX(y) FROM u)", "aggregate_in_where"))


# ── rule: column neither grouped nor aggregated ──────────────────────────────
check("not_grouped: found", fires("SELECT a, COUNT(*) FROM t", "column_not_grouped"))
check("not_grouped: found with prefix and alias", fires("SELECT t.a x, SUM(b) FROM t", "column_not_grouped"))
check("not_grouped: GROUP BY is fine", !fires("SELECT a, COUNT(*) FROM t GROUP BY a", "column_not_grouped"))
check("not_grouped: only aggregates is fine", !fires("SELECT COUNT(*), MAX(a) FROM t", "column_not_grouped"))
check("not_grouped: CURRENT_DATE is not a column",
      !fires("SELECT COUNT(*), CURRENT_DATE FROM t", "column_not_grouped"))
check("not_grouped: a window function keeps every row",
      !fires("SELECT a, SUM(b) OVER (PARTITION BY a) FROM t", "column_not_grouped"))
check("not_grouped: an aggregate inside a scalar subquery does not count",
      !fires("SELECT a, (SELECT MAX(x) FROM u) FROM t", "column_not_grouped"))
check("not_grouped: no aggregate at all is fine", !fires("SELECT a, b FROM t", "column_not_grouped"))


# ── rule: duplicate alias ────────────────────────────────────────────────────
check("alias: the same alias twice", fires("SELECT 1 FROM a x JOIN b x ON x.id = x.id", "duplicate_alias"))
check("alias: the same table name twice with no alias",
      fires("SELECT 1 FROM db1.s.t JOIN db2.s.t ON 1 = 1", "duplicate_alias"))
check("alias: a self join with two aliases is fine",
      !fires("SELECT 1 FROM t a JOIN t b ON a.id = b.id", "duplicate_alias"))


# ── rule: SELECT * ───────────────────────────────────────────────────────────
check("star: found", fires("SELECT * FROM orders WHERE x = 1", "select_star"))
check("star: alias.* found", fires("SELECT o.* FROM orders o WHERE x = 1", "select_star"))
check("star: * EXCLUDE (...) found", fires("SELECT * EXCLUDE (a) FROM orders WHERE x = 1", "select_star"))
check("star: named columns are fine", !fires("SELECT a, b FROM orders WHERE x = 1", "select_star"))
check("star: COUNT(*) is fine", !fires("SELECT COUNT(*) FROM orders WHERE x = 1", "select_star"))
check("star: inside EXISTS is fine",
      !fires("SELECT a FROM t WHERE EXISTS (SELECT * FROM u WHERE u.id = t.id)", "select_star"))
check("star: over a CTE is fine",
      !fires("WITH c AS (SELECT a FROM t WHERE x = 1) SELECT * FROM c", "select_star"))
check("star: over a subquery is fine",
      !fires("SELECT * FROM (SELECT a FROM t WHERE x = 1) s", "select_star"))
check("star: over a table function is fine",
      !fires("SELECT * FROM TABLE(my_fn('x'))", "select_star"))
check("star: a CTE is not excused when the name is schema-qualified",
      fires("WITH c AS (SELECT a FROM t WHERE x = 1) SELECT * FROM db.s.c", "select_star"))
check("star: no edit is ever made (no schema to expand it with)",
      analyze_sql("SELECT * FROM orders WHERE x = 1", goal = "may_change")$revised_sql ==
        "SELECT * FROM orders WHERE x = 1")
check("star: a star inside a string is ignored", !fires("SELECT 'select * from t' FROM orders WHERE x = 1", "select_star"))


# ── rule: function around a column in WHERE ──────────────────────────────────
check("fn_col: DATE(col) = ...", fires("SELECT a FROM t WHERE DATE(created) = '2026-01-01'", "function_on_column"))
check("fn_col: UPPER(col)", fires("SELECT a FROM t WHERE UPPER(name) = 'X'", "function_on_column"))
check("fn_col: col::DATE", fires("SELECT a FROM t WHERE created::DATE = '2026-01-01'", "function_on_column"))
check("fn_col: TO_CHAR(t.col, ...)", fires("SELECT a FROM t WHERE TO_CHAR(t.created, 'YYYY') = '2026'", "function_on_column"))
check("fn_col: CAST(col AS DATE)", fires("SELECT a FROM t WHERE CAST(created AS DATE) = '2026-01-01'", "function_on_column"))
check("fn_col: a plain column compared to a function of constants is fine",
      !fires("SELECT a FROM t WHERE created >= DATEADD(day, -30, CURRENT_DATE)", "function_on_column"))
check("fn_col: a function of a literal is fine",
      !fires("SELECT a FROM t WHERE created = TO_DATE('2026-01-01')", "function_on_column"))
check("fn_col: a literal cast is fine", !fires("SELECT a FROM t WHERE created = '2026-01-01'::DATE", "function_on_column"))
check("fn_col: a function in the select list is fine",
      !fires("SELECT UPPER(name) FROM t WHERE x = 1", "function_on_column"))
r <- analyze_sql("SELECT a FROM t WHERE LENGTH(TRIM(name)) > 0")
check("fn_col: nested functions LENGTH(TRIM(col)) are one finding, not two",
      sum(ids_of(r) == "function_on_column") == 1)

# A function inside a subquery's WHERE belongs to the subquery, so it must be
# reported once, not once for the subquery and again for the query around it.
r <- analyze_sql("SELECT a FROM t WHERE x IN (SELECT b FROM u WHERE UPPER(n) = 'X')")
check("fn_col: a function in a subquery is reported exactly once",
      sum(ids_of(r) == "function_on_column") == 1)


# ── rule: leading wildcard ───────────────────────────────────────────────────
check("wildcard: LIKE '%x'", fires("SELECT a FROM t WHERE name LIKE '%smith'", "leading_wildcard"))
check("wildcard: ILIKE '%x%'", fires("SELECT a FROM t WHERE name ILIKE '%smith%'", "leading_wildcard"))
check("wildcard: LIKE 'x%' is fine", !fires("SELECT a FROM t WHERE name LIKE 'smith%'", "leading_wildcard"))


# ── rule: long IN list ───────────────────────────────────────────────────────
long_list <- paste(sprintf("'v%d'", 1:60), collapse = ", ")
check("in_list: 60 values", fires(paste0("SELECT a FROM t WHERE x IN (", long_list, ")"), "long_in_list"))
check("in_list: 3 values is fine", !fires("SELECT a FROM t WHERE x IN ('a', 'b', 'c')", "long_in_list"))
check("in_list: IN (subquery) is fine",
      !fires(paste0("SELECT a FROM t WHERE x IN (SELECT ", long_list, " FROM u)"), "long_in_list"))


# ── rule: ORDER BY inside a subquery ─────────────────────────────────────────
ob <- "WITH c AS (SELECT a FROM t ORDER BY a) SELECT a FROM c"
check("order_by_sub: found", fires(ob, "order_by_in_subquery"))
check("order_by_sub: removed even when output must be identical (it is safe)",
      analyze_sql(ob, goal = "identical")$revised_sql == "WITH c AS (SELECT a FROM t) SELECT a FROM c")
check("order_by_sub: layout is kept when the clause is on its own line",
      analyze_sql("WITH c AS (\n  SELECT a\n  FROM t\n  ORDER BY a\n)\nSELECT a FROM c", goal = "identical")$revised_sql ==
        "WITH c AS (\n  SELECT a\n  FROM t\n)\nSELECT a FROM c")
check("order_by_sub: check_only does not remove it",
      analyze_sql(ob, goal = "check_only")$revised_sql == ob)
check("order_by_sub: the outermost ORDER BY is kept",
      !fires("SELECT a FROM t ORDER BY a", "order_by_in_subquery"))
check("order_by_sub: ORDER BY with LIMIT in the subquery is kept",
      !fires("SELECT a FROM (SELECT a FROM t ORDER BY a LIMIT 5) s", "order_by_in_subquery"))
check("order_by_sub: ORDER BY inside OVER is not touched",
      !fires("SELECT a FROM (SELECT a, ROW_NUMBER() OVER (ORDER BY a) rn FROM t) s", "order_by_in_subquery"))
check("order_by_sub: flagged but NOT removed when an outer LIMIT exists",
      fires("SELECT a FROM (SELECT a FROM t ORDER BY a) s LIMIT 5", "order_by_in_subquery") &&
        analyze_sql("SELECT a FROM (SELECT a FROM t ORDER BY a) s LIMIT 5")$revised_sql ==
        "SELECT a FROM (SELECT a FROM t ORDER BY a) s LIMIT 5")
check("order_by_sub: flagged but NOT removed when ARRAY_AGG is present",
      analyze_sql("SELECT ARRAY_AGG(a) FROM (SELECT a FROM t ORDER BY a) s")$revised_sql ==
        "SELECT ARRAY_AGG(a) FROM (SELECT a FROM t ORDER BY a) s")
check("order_by_sub: INSERT ... SELECT is left alone entirely",
      !fires("INSERT INTO x SELECT a FROM (SELECT a FROM t ORDER BY a) s", "order_by_in_subquery"))


# ── rule: UNION vs UNION ALL ─────────────────────────────────────────────────
check("union: found", fires("SELECT a FROM t UNION SELECT a FROM u", "union_vs_union_all"))
check("union: UNION ALL is fine", !fires("SELECT a FROM t UNION ALL SELECT a FROM u", "union_vs_union_all"))
check("union: UNION DISTINCT is deliberate", !fires("SELECT a FROM t UNION DISTINCT SELECT a FROM u", "union_vs_union_all"))
check("union: NOT changed when output must stay identical",
      analyze_sql("SELECT a FROM t UNION SELECT a FROM u", goal = "identical")$revised_sql ==
        "SELECT a FROM t UNION SELECT a FROM u")
check("union: changed when the output may change",
      analyze_sql("SELECT a FROM t UNION SELECT a FROM u", goal = "may_change")$revised_sql ==
        "SELECT a FROM t UNION ALL SELECT a FROM u")
check("union: the word inside a string is ignored", !fires("SELECT 'a UNION b' FROM t", "union_vs_union_all"))


# ── rule: DISTINCT over a join ───────────────────────────────────────────────
check("distinct_join: found", fires("SELECT DISTINCT a.x FROM a JOIN b ON a.id = b.id", "distinct_with_join"))
check("distinct_join: one table is fine", !fires("SELECT DISTINCT x FROM a", "distinct_with_join"))
check("distinct_join: a join without DISTINCT is fine", !fires("SELECT a.x FROM a JOIN b ON a.id = b.id", "distinct_with_join"))


# ── rule: COUNT(DISTINCT) -> APPROX_COUNT_DISTINCT (only when output may change) ──
cd <- "SELECT COUNT(DISTINCT user_id) FROM t WHERE x = 1"
check("count_distinct: hidden unless the goal allows a changed output", !fires(cd, "count_distinct", goal = "identical"))
check("count_distinct: shown for may_change", fires(cd, "count_distinct", goal = "may_change"))
check("count_distinct: edit gives a clean call",
      analyze_sql(cd, goal = "may_change")$revised_sql ==
        "SELECT APPROX_COUNT_DISTINCT(user_id) FROM t WHERE x = 1")
check("count_distinct: two columns are left alone",
      !fires("SELECT COUNT(DISTINCT a, b) FROM t WHERE x = 1", "count_distinct", goal = "may_change"))
check("count_distinct: plain COUNT(*) is fine", !fires("SELECT COUNT(*) FROM t WHERE x = 1", "count_distinct", goal = "may_change"))


# ── rule: the same subquery twice ────────────────────────────────────────────
sub_text <- "(SELECT study, COUNT(*) AS n FROM big_table WHERE status = 'ACTIVE' GROUP BY study)"
check("repeat: found",
      fires(paste0("SELECT * FROM ", sub_text, " x JOIN ", sub_text, " y ON x.study = y.study"), "repeated_subquery"))
sub_text_respaced <- paste("(select study,   count(*) as n",
                           "  from big_table",
                           "  where status = 'ACTIVE' -- same text, other layout",
                           "  group by study)", sep = "\n")
check("repeat: spacing, keyword case and comments do not matter",
      fires(paste0("SELECT * FROM ", sub_text, " x JOIN ", sub_text_respaced, " y ON x.study = y.study"),
            "repeated_subquery"))
check("repeat: two different subqueries are fine",
      !fires("SELECT 1 FROM (SELECT study, COUNT(*) AS n FROM big_table WHERE status = 'ACTIVE' GROUP BY study) x JOIN (SELECT study, COUNT(*) AS n FROM big_table WHERE status = 'CLOSED' GROUP BY study) y ON 1 = 1",
             "repeated_subquery"))
check("repeat: short subqueries are not compared",
      !fires("SELECT 1 FROM (SELECT 1 AS a) x JOIN (SELECT 1 AS a) y ON 1 = 1", "repeated_subquery"))


# ── rule: no filter at all ───────────────────────────────────────────────────
check("no_filter: found", fires("SELECT a, b FROM orders", "no_filter"))
check("no_filter: a WHERE anywhere is fine", !fires("SELECT a, b FROM orders WHERE a = 1", "no_filter"))
check("no_filter: LIMIT is fine", !fires("SELECT a, b FROM orders LIMIT 10", "no_filter"))
check("no_filter: an aggregate is fine", !fires("SELECT COUNT(*) FROM orders", "no_filter"))
check("no_filter: GROUP BY is fine", !fires("SELECT a, COUNT(*) FROM orders GROUP BY a", "no_filter"))
check("no_filter: a filter inside a CTE is fine",
      !fires("WITH c AS (SELECT a FROM t WHERE x = 1) SELECT a FROM c", "no_filter"))
check("no_filter: a table function alone is not a table scan",
      !fires("SELECT a FROM TABLE(my_fn('x'))", "no_filter"))


# ── the "shrink the result" goal ─────────────────────────────────────────────
shrunk <- function(sql, columns = "", max_rows = "", date_column = "", days = "") {
  analyze_sql(sql, goal = "shrink",
              shrink = list(columns = columns, max_rows = max_rows,
                            date_column = date_column, days = days))
}

check("shrink: * becomes the column list",
      shrunk("SELECT * FROM t WHERE x = 1", columns = "id, name")$revised_sql ==
        "SELECT id, name FROM t WHERE x = 1")
check("shrink: columns are tidied (spaces, no commas left over)",
      shrunk("SELECT * FROM t WHERE x = 1", columns = " id ,name ,, status ")$revised_sql ==
        "SELECT id, name, status FROM t WHERE x = 1")
check("shrink: a table prefix is allowed",
      shrunk("SELECT * FROM t WHERE x = 1", columns = "t.id")$revised_sql ==
        "SELECT t.id FROM t WHERE x = 1")
check("shrink: a column list that looks like SQL is refused",
      shrunk("SELECT * FROM t WHERE x = 1", columns = "id; DROP TABLE t")$revised_sql ==
        "SELECT * FROM t WHERE x = 1")
check("shrink: ...and says why", "shrink_bad_columns" %in% ids_of(shrunk("SELECT * FROM t WHERE x = 1", columns = "id; DROP TABLE t")))
check("shrink: columns are not applied to a SELECT that already names its columns",
      shrunk("SELECT a, b FROM t WHERE x = 1", columns = "a")$revised_sql == "SELECT a, b FROM t WHERE x = 1")
check("shrink: ...and says so", "shrink_columns_not_star" %in% ids_of(shrunk("SELECT a, b FROM t WHERE x = 1", columns = "a")))
check("shrink: LIMIT is added at the end",
      shrunk("SELECT a FROM t WHERE x = 1", max_rows = "100")$revised_sql == "SELECT a FROM t WHERE x = 1 LIMIT 100")
check("shrink: LIMIT goes after ORDER BY, before a trailing comment and ;",
      shrunk("SELECT a FROM t ORDER BY a -- sorted\n;", max_rows = "5")$revised_sql ==
        "SELECT a FROM t ORDER BY a LIMIT 5 -- sorted\n;")
check("shrink: an existing LIMIT is not doubled",
      shrunk("SELECT a FROM t LIMIT 50", max_rows = "10")$revised_sql == "SELECT a FROM t LIMIT 50")
check("shrink: a row limit that is not a number is refused",
      shrunk("SELECT a FROM t", max_rows = "ten")$revised_sql == "SELECT a FROM t")
check("shrink: a zero row limit is refused",
      shrunk("SELECT a FROM t", max_rows = "0")$revised_sql == "SELECT a FROM t")
check("shrink: a date filter is ANDed onto an existing WHERE",
      shrunk("SELECT a FROM t WHERE x = 1", date_column = "created", days = "30")$revised_sql ==
        "SELECT a FROM t WHERE x = 1 AND created >= DATEADD(day, -30, CURRENT_DATE)")
check("shrink: a date filter makes a WHERE when there is none, before ORDER BY",
      shrunk("SELECT a FROM t ORDER BY a", date_column = "created", days = "7")$revised_sql ==
        "SELECT a FROM t WHERE created >= DATEADD(day, -7, CURRENT_DATE) ORDER BY a")
check("shrink: an OR in the WHERE gets brackets so the date filter applies to all of it",
      shrunk("SELECT a FROM t WHERE x = 1 OR y = 2", date_column = "created", days = "30")$revised_sql ==
        "SELECT a FROM t WHERE (x = 1 OR y = 2) AND created >= DATEADD(day, -30, CURRENT_DATE)")
check("shrink: a date filter needs both the column and the days",
      shrunk("SELECT a FROM t", date_column = "created")$revised_sql == "SELECT a FROM t")
check("shrink: columns, rows and date together",
      shrunk("SELECT * FROM t", columns = "x, y", max_rows = "100", date_column = "created", days = "30")$revised_sql ==
        "SELECT x, y FROM t WHERE created >= DATEADD(day, -30, CURRENT_DATE) LIMIT 100")
check("shrink: a UNION is left for the user",
      "shrink_not_single" %in% ids_of(shrunk("SELECT a FROM t UNION ALL SELECT a FROM u", max_rows = "5")))
check("shrink: only the outer query is touched, not a CTE",
      shrunk("WITH c AS (SELECT a FROM t WHERE x = 1) SELECT * FROM c", columns = "a", max_rows = "10")$revised_sql ==
        "WITH c AS (SELECT a FROM t WHERE x = 1) SELECT a FROM c LIMIT 10")
check("shrink: with nothing filled in it says so", "shrink_nothing_asked" %in% ids_of(shrunk("SELECT a FROM t")))
check("shrink: output-changing fixes (= NULL) are NOT made",
      shrunk("SELECT a FROM t WHERE b = NULL", max_rows = "5")$revised_sql ==
        "SELECT a FROM t WHERE b = NULL LIMIT 5")
check("shrink: the safe edits ARE still made (ORDER BY in a CTE)",
      shrunk("WITH c AS (SELECT a FROM t WHERE x = 1 ORDER BY a) SELECT a FROM c", max_rows = "5")$revised_sql ==
        "WITH c AS (SELECT a FROM t WHERE x = 1) SELECT a FROM c LIMIT 5")
check("shrink: the settings are ignored for the other goals",
      analyze_sql("SELECT * FROM t WHERE x = 1", goal = "may_change",
                  shrink = list(columns = "id", max_rows = "5"))$revised_sql == "SELECT * FROM t WHERE x = 1")
r <- shrunk("SELECT * FROM t WHERE x = 1", columns = "id")
shrink_finding <- NULL
for (finding in r$findings) if (finding$id == "shrink_columns") shrink_finding <- finding
check("shrink: the finding is tagged 'changes output' and marked applied",
      !is.null(shrink_finding) && shrink_finding$changes_output == "yes" && shrink_finding$applied)


# ── showing what changed ─────────────────────────────────────────────────────
ten <- paste0("line", 1:10, collapse = "\n")
ten_changed <- sub("line5", "LINE FIVE", ten, fixed = TRUE)
d <- sql_diff_rows(ten, ten_changed, context = 1)
check("diff: nothing changed gives no rows", nrow(sql_diff_rows(ten, ten)) == 0)
check("diff: one changed line, one context line either side, and two gaps",
      identical(d$tag, c("gap", "same", "removed", "added", "same", "gap")))
check("diff: the gaps count the hidden lines", d$text[1] == "3 unchanged line(s)" && d$text[6] == "4 unchanged line(s)")
check("diff: old and new line numbers", d$old_line[3] == 5 && d$new_line[4] == 5)
d <- sql_diff_rows("a\nb\nc", "a\nc")
check("diff: a removed line", identical(d$tag, c("same", "removed", "same")) && d$text[2] == "b")
d <- sql_diff_rows("a\nc", "a\nb\nc")
check("diff: an added line", identical(d$tag, c("same", "added", "same")) && d$text[2] == "b")
d <- sql_diff_rows("a\nb\nc\nd", "a\nX\nY\nd", context = 0)
check("diff: two lines replaced by two lines", identical(d$tag, c("gap", "removed", "removed", "added", "added", "gap")))
check("diff: a changed first and last line", identical(sql_diff_rows("a\nb\nc", "X\nb\nZ", context = 0)$tag,
                                                      c("removed", "added", "gap", "removed", "added")))
check("diff: everything replaced", identical(sql_diff_rows("a\nb", "x\ny")$tag, c("removed", "removed", "added", "added")))
check("diff: from nothing", identical(sql_diff_rows("", "a")$tag, "added"))


# ── the compare-SQL the user runs in Snowflake ───────────────────────────────
cmp <- build_compare_sql("SELECT a FROM t -- note", "SELECT a FROM t WHERE x = 1")
check("compare: identical text gives nothing", is.null(build_compare_sql("SELECT 1", "SELECT 1")))
check("compare: both versions appear in the row-count query",
      grepl("SELECT a FROM t -- note\n)", cmp$row_counts, fixed = TRUE) &&
        grepl("WHERE x = 1\n);", cmp$row_counts, fixed = TRUE))
check("compare: the difference query uses EXCEPT in both directions",
      lengths(regmatches(cmp$differences, gregexpr("EXCEPT", cmp$differences, fixed = TRUE))) == 2)
check("compare: a trailing comment cannot swallow a closing bracket",
      grepl("-- note\n  )", cmp$differences, fixed = TRUE))

r <- analyze_sql("WITH c AS (SELECT a FROM t ORDER BY a) SELECT a FROM c;", goal = "identical")
check("compare: offered once an edit was made", !is.null(r$compare_sql))
check("compare: holds the revised statement without the ;",
      grepl("WITH c AS (SELECT a FROM t) SELECT a FROM c\n)", r$compare_sql$row_counts, fixed = TRUE))
check("compare: not offered when nothing changed", is.null(analyze_sql("SELECT a FROM t WHERE x = 1")$compare_sql))
check("compare: not offered for the shrink goal",
      is.null(shrunk("SELECT * FROM t", columns = "a")$compare_sql))


# ── SQL inside a CREATE FUNCTION body ────────────────────────────────────────
# Every Dolphin function is written  CREATE FUNCTION ... AS ' <sql> '  with each
# quote inside doubled. The analyzer has to look inside.
fn_quoted <- paste0(
  "CREATE OR REPLACE FUNCTION f(\"STNO\" VARCHAR)\n",
  "RETURNS TABLE (\"A\" VARCHAR)\n",
  "LANGUAGE SQL\n",
  "AS '\n",
  "-- a comment\n",
  "SELECT a FROM t\n",
  "WHERE s = STNO AND env = ''prod'' AND b = NULL\n",
  "';")
r <- analyze_sql(fn_quoted, goal = "may_change")
check("function body ('...'): the query inside is analysed", "equals_null" %in% ids_of(r))
check("function body ('...'): the wrapped string is not one big string", r$block_count == 1)
check("function body ('...'): the edit lands in the original text, quotes untouched",
      grepl("env = ''prod'' AND b IS NULL\n';", r$revised_sql, fixed = TRUE))
check("function body ('...'): everything outside the edit is unchanged",
      sub("b IS NULL", "b = NULL", r$revised_sql, fixed = TRUE) == fn_quoted)
check("function body ('...'): the line number is the line in the pasted text",
      r$findings[[1]]$line == 7)
check("function body ('...'): it is reported as a function body", r$body_quote == "'")
check("function body ('...'): no compare-SQL (a definition cannot be wrapped in a SELECT)",
      is.null(r$compare_sql))
check("function body ('...'): ''prod'' is read as 'prod' (a string, not a stray word)",
      "'prod'" %in% sql_tokenize(fn_quoted)$tokens$text)

fn_dollar <- "CREATE FUNCTION f() RETURNS TABLE (a INT) AS $$ SELECT a FROM t WHERE b = NULL $$;"
r <- analyze_sql(fn_dollar, goal = "may_change")
check("function body ($$): the query inside is analysed", "equals_null" %in% ids_of(r))
check("function body ($$): the edit is made",
      r$revised_sql == "CREATE FUNCTION f() RETURNS TABLE (a INT) AS $$ SELECT a FROM t WHERE b IS NULL $$;")

fn_js <- "CREATE FUNCTION f() RETURNS FLOAT LANGUAGE JAVASCRIPT AS $$ return a = NULL; $$;"
check("function body: a JavaScript body is left alone", analyze_sql(fn_js)$block_count == 0)
check("a plain string after AS is not mistaken for a body",
      analyze_sql("SELECT 'select b = NULL' AS x FROM t")$block_count == 1)
check("function body: the header's RETURNS TABLE list raises nothing",
      length(analyze_sql(fn_quoted)$findings) == 1)


# ── the verdict ──────────────────────────────────────────────────────────────
cat("\n", checks_run - length(checks_failed), "of", checks_run, "checks passed\n")
if (length(checks_failed) > 0) {
  stop(length(checks_failed), " check(s) failed:\n  ",
       paste(checks_failed, collapse = "\n  "))
}

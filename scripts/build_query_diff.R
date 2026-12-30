###############################################################################
# build_query_diff.R
#
# WHAT THIS DOES
#   Builds the side-by-side HTML review of the Dolphin query optimization -
#   the old function (production on 1 July) on the left, Juhi's optimized rewrite
#   on the right, with changed lines highlighted and long unchanged runs folded away.
#
# WHAT IT READS
#   sql/before/*.sql   the old function definition (production on 1 July); the old
#                      functions are now stored in PDIL_DEV_DCH04
#   sql/after/*.sql    Juhi's optimized rewrite, same file name on both sides (kept
#                      for reference to track the changes; the optimized versions
#                      are now live in PDIL_PROD)
#
#   The two folders must hold the same file names. A file is matched to its
#   pair purely by name, and the sections come out in sorted file-name order,
#   which is why the names start with 01_, 02_, ... Nothing else is configured.
#
# WHAT IT WRITES
#   Dolphin Optimization Diff.html   (one self-contained file, no assets)
#
# HOW TO RUN IT  (from the project root, like every other script here)
#   Rscript --no-init-file scripts/build_query_diff.R
#
#   Takes about a second for the ten current queries. The line-by-line
#   comparison is a plain dynamic-programming LCS written out below, not a
#   package, so this script needs no libraries at all - base R only.
#
# TO ADD OR CHANGE A QUERY
#   Edit the .sql file, or drop a new pair into sql/before/ and sql/after/,
#   then re-run. There is no list of files to keep in step, and no HTML to
#   hand-edit.
#
# A WARNING ABOUT WORD
#   These .sql files were imported from .docx originals, and Word silently
#   corrupts SQL: it turns a hyphen into an en-dash and straight quotes into
#   curly ones, and it drops leading tab indentation. An en-dash inside a
#   string literal makes the comparison look fine while the deployed function
#   quietly matches nothing. If you ever paste SQL in from Word again, run
#   check_for_word_damage() below over it first.
###############################################################################


# ---------------------------------------------------------------------------
# Settings. Everything adjustable lives here.
# ---------------------------------------------------------------------------

BEFORE_DIR <- "sql/before"
AFTER_DIR  <- "sql/after"
OUTPUT_FILE <- "Dolphin Optimization Diff.html"

# What each side is. Used only for the column captions.
BEFORE_ENV <- "old, 1 July"
AFTER_ENV  <- "optimized by Juhi"

# An unchanged run longer than FOLD_MIN_RUN lines gets collapsed behind a
# "show N unchanged lines" button, keeping FOLD_CONTEXT lines visible either
# side of it so the reader keeps their bearings.
FOLD_MIN_RUN <- 12
FOLD_CONTEXT <- 3


# ---------------------------------------------------------------------------
# Small helpers
# ---------------------------------------------------------------------------

# Read one .sql file into a plain character vector, one element per line.
read_sql_file <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")

  # Strip a UTF-8 byte-order mark if the file has one, otherwise it shows up
  # as rubbish at the start of line 1 of the diff. Written as an escape rather
  # than the character itself, which would be invisible in this file.
  if (length(lines) > 0) {
    lines[1] <- sub("^\ufeff", "", lines[1])
  }

  # Drop trailing blank lines. Word leaves two or three behind on every
  # export and they would otherwise show as inserted/deleted rows.
  while (length(lines) > 0 && !nzchar(trimws(lines[length(lines)]))) {
    lines <- lines[-length(lines)]
  }

  lines
}


# Pull the Snowflake function name out of the CREATE OR REPLACE line, so the
# column captions do not have to be configured by hand. Returns just the bare
# function name, e.g. "DOLPHIN_QUERIES_CACHE_FINAL". Falls back to NA if the
# file does not start the way we expect.
function_name_of <- function(lines) {
  for (one_line in lines) {
    if (grepl("CREATE OR REPLACE FUNCTION", one_line, fixed = TRUE)) {
      # Everything after the last dot of the qualified name, up to the "(".
      after_keyword <- sub(".*CREATE OR REPLACE FUNCTION[[:space:]]+", "", one_line)
      up_to_bracket <- sub("\\(.*$", "", after_keyword)
      parts <- strsplit(up_to_bracket, ".", fixed = TRUE)[[1]]
      return(trimws(parts[length(parts)]))
    }
  }
  NA_character_
}


# Escape the five characters that must not appear raw in HTML text.
# The order matters: "&" has to be done first or it would double-escape the
# entities produced by the later substitutions.
html_escape <- function(x) {
  x <- gsub("&", "&amp;",  x, fixed = TRUE)
  x <- gsub("<", "&lt;",   x, fixed = TRUE)
  x <- gsub(">", "&gt;",   x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&#x27;", x, fixed = TRUE)
  x
}


# Report any character Word is known to substitute into pasted SQL. Not called
# during a normal build - it is here for when someone imports from .docx again.
check_for_word_damage <- function(lines, label = "") {
  # Named by escape code rather than by the character itself, because several
  # of these are invisible or indistinguishable from ASCII in an editor.
  bad_characters <- c(
    "\u2018" = "left single quote",
    "\u2019" = "right single quote",
    "\u201c" = "left double quote",
    "\u201d" = "right double quote",
    "\u2013" = "en-dash",
    "\u2014" = "em-dash",
    "\u00a0" = "non-breaking space"
  )

  found_any <- FALSE
  for (i in seq_along(lines)) {
    for (j in seq_along(bad_characters)) {
      character_to_find <- names(bad_characters)[j]
      if (grepl(character_to_find, lines[i], fixed = TRUE)) {
        cat("  ", label, " line ", i, ": ", bad_characters[j], "\n", sep = "")
        found_any <- TRUE
      }
    }
  }
  invisible(found_any)
}


# ---------------------------------------------------------------------------
# The comparison itself
#
# One longest-common-subsequence routine, used twice: once over the lines of a
# file to lay out the rows, and once over the words of a line to highlight the
# part that actually changed. Written out longhand rather than pulled from a
# package so that it can be read and so the script has no dependencies.
# ---------------------------------------------------------------------------

# Compare two character vectors and return a data frame with one row per
# operation, in order. Columns:
#   tag  "eq" both sides match, "del" only in a, "ins" only in b
#   ai   index into a (NA for "ins")
#   bi   index into b (NA for "del")
diff_ops <- function(a, b) {
  n <- length(a)
  m <- length(b)

  if (n == 0 && m == 0) {
    return(data.frame(tag = character(0), ai = integer(0), bi = integer(0)))
  }

  # lcs[i, j] = length of the longest common subsequence of a[i..n] and b[j..m].
  # Built from the bottom-right corner back, so the forward walk afterwards
  # produces the operations in reading order.
  lcs <- matrix(0L, nrow = n + 1, ncol = m + 1)
  for (i in n:1) {
    for (j in m:1) {
      if (a[i] == b[j]) {
        lcs[i, j] <- lcs[i + 1, j + 1] + 1L
      } else if (lcs[i + 1, j] >= lcs[i, j + 1]) {
        lcs[i, j] <- lcs[i + 1, j]
      } else {
        lcs[i, j] <- lcs[i, j + 1]
      }
    }
  }

  # Walk forward through the table, preferring a match, then whichever of
  # delete/insert the table says keeps the most in common.
  tags <- character(0)
  a_indexes <- integer(0)
  b_indexes <- integer(0)

  i <- 1
  j <- 1
  while (i <= n && j <= m) {
    if (a[i] == b[j]) {
      tags <- c(tags, "eq"); a_indexes <- c(a_indexes, i); b_indexes <- c(b_indexes, j)
      i <- i + 1
      j <- j + 1
    } else if (lcs[i + 1, j] >= lcs[i, j + 1]) {
      tags <- c(tags, "del"); a_indexes <- c(a_indexes, i); b_indexes <- c(b_indexes, NA_integer_)
      i <- i + 1
    } else {
      tags <- c(tags, "ins"); a_indexes <- c(a_indexes, NA_integer_); b_indexes <- c(b_indexes, j)
      j <- j + 1
    }
  }

  # Whatever is left over when one side runs out.
  while (i <= n) {
    tags <- c(tags, "del"); a_indexes <- c(a_indexes, i); b_indexes <- c(b_indexes, NA_integer_)
    i <- i + 1
  }
  while (j <= m) {
    tags <- c(tags, "ins"); a_indexes <- c(a_indexes, NA_integer_); b_indexes <- c(b_indexes, j)
    j <- j + 1
  }

  data.frame(tag = tags, ai = a_indexes, bi = b_indexes, stringsAsFactors = FALSE)
}


# Turn the flat operation list into side-by-side rows. A run of deletes
# immediately followed by a run of inserts is the usual "this line was
# rewritten" case, so pair those up position by position and call them "ch"
# (changed); anything left over stays a one-sided "del" or "ins".
pair_rows <- function(ops) {
  rows <- list()
  k <- 1

  while (k <= nrow(ops)) {
    if (ops$tag[k] == "eq") {
      rows[[length(rows) + 1]] <- list(cls = "eq", ai = ops$ai[k], bi = ops$bi[k])
      k <- k + 1
      next
    }

    # Collect the whole run of deletes, then the whole run of inserts.
    deleted <- integer(0)
    while (k <= nrow(ops) && ops$tag[k] == "del") {
      deleted <- c(deleted, ops$ai[k])
      k <- k + 1
    }
    inserted <- integer(0)
    while (k <= nrow(ops) && ops$tag[k] == "ins") {
      inserted <- c(inserted, ops$bi[k])
      k <- k + 1
    }

    paired_count <- min(length(deleted), length(inserted))
    for (p in seq_len(paired_count)) {
      rows[[length(rows) + 1]] <- list(cls = "ch", ai = deleted[p], bi = inserted[p])
    }
    if (length(deleted) > paired_count) {
      for (p in (paired_count + 1):length(deleted)) {
        rows[[length(rows) + 1]] <- list(cls = "del", ai = deleted[p], bi = NA_integer_)
      }
    }
    if (length(inserted) > paired_count) {
      for (p in (paired_count + 1):length(inserted)) {
        rows[[length(rows) + 1]] <- list(cls = "ins", ai = NA_integer_, bi = inserted[p])
      }
    }
  }

  rows
}


# Split a line into words for the within-line highlight. A "word" is a run of
# letters, digits and underscores; every other character is its own token, so
# punctuation lines up properly. Keeping the tokens whole means the highlight
# marks "PROD" rather than a scatter of single letters.
split_words <- function(one_line) {
  if (!nzchar(one_line)) {
    return(character(0))
  }
  positions <- gregexpr("[A-Za-z0-9_]+|[^A-Za-z0-9_]", one_line)
  regmatches(one_line, positions)[[1]]
}


# Take a list of words, each flagged as changed or unchanged, and return it as
# escaped HTML with the changed stretches wrapped in <span class="w">.
#
# The point of doing it in stretches rather than one span per word is that the
# highlight has a rounded corner, so a run of six separately-wrapped words
# renders as six scalloped blobs instead of one clean band.
wrap_changed_runs <- function(words, changed_flags) {
  pieces <- character(0)

  k <- 1
  while (k <= length(words)) {
    # Walk forward while the words keep the same changed/unchanged status,
    # so k..run_end is one stretch that gets one span between them.
    run_end <- k
    while (run_end < length(words) && changed_flags[run_end + 1] == changed_flags[k]) {
      run_end <- run_end + 1
    }

    run_text <- html_escape(paste(words[k:run_end], collapse = ""))
    if (changed_flags[k]) {
      pieces <- c(pieces, paste0("<span class=\"w\">", run_text, "</span>"))
    } else {
      pieces <- c(pieces, run_text)
    }

    k <- run_end + 1
  }

  paste(pieces, collapse = "")
}


# Compare two versions of one line and return both sides as escaped HTML with
# the differing words wrapped in <span class="w">. Used for "ch" rows only.
highlight_changed_words <- function(left_line, right_line) {
  left_words  <- split_words(left_line)
  right_words <- split_words(right_line)

  # A line that is entirely new or entirely gone needs no word comparison.
  if (length(left_words) == 0 || length(right_words) == 0) {
    return(list(left = html_escape(left_line), right = html_escape(right_line)))
  }

  ops <- diff_ops(left_words, right_words)

  # Walk the operations once and mark, for each word on each side, whether it
  # is part of the change. Inserts say nothing about the left side and deletes
  # say nothing about the right, so each side only looks at what concerns it.
  left_changed  <- rep(FALSE, length(left_words))
  right_changed <- rep(FALSE, length(right_words))

  for (k in seq_len(nrow(ops))) {
    if (ops$tag[k] == "del") {
      left_changed[ops$ai[k]] <- TRUE
    } else if (ops$tag[k] == "ins") {
      right_changed[ops$bi[k]] <- TRUE
    }
  }

  list(left  = wrap_changed_runs(left_words,  left_changed),
       right = wrap_changed_runs(right_words, right_changed))
}


# ---------------------------------------------------------------------------
# Rendering
# ---------------------------------------------------------------------------

# One <tr> of the comparison table.
render_row <- function(cls, left_number, left_html, right_number, right_html, extra_class = "") {
  row_class <- if (nzchar(extra_class)) paste(cls, extra_class) else cls
  paste0(
    "<tr class=\"", row_class, "\">",
    "<td class=\"n\">", left_number, "</td>",
    "<td class=\"l\">", left_html, "</td>",
    "<td class=\"n\">", right_number, "</td>",
    "<td class=\"r\">", right_html, "</td>",
    "</tr>"
  )
}


# Build the whole <section> for one file pair.
render_section <- function(section_number, file_name, before_lines, after_lines) {
  before_name <- function_name_of(before_lines)
  after_name  <- function_name_of(after_lines)
  section_id  <- paste0("f", section_number)

  header <- paste0(
    "<section id=\"", section_id, "\">",
    "<div class=\"fh\"><span>", section_number, ". ", html_escape(file_name), "</span>",
    "<span class=\"meta\">", length(before_lines), " &rarr; ", length(after_lines), " lines"
  )

  columns <- paste0(
    "<div class=\"cols\">",
    "<div>BEFORE &mdash; ", html_escape(before_name), " (", BEFORE_ENV, ")</div>",
    "<div>AFTER &mdash; ", html_escape(after_name), " (", AFTER_ENV, ")</div>",
    "</div>"
  )

  # The easy case: the two sides are the same file, so say so and stop.
  if (identical(before_lines, after_lines)) {
    body <- paste0(
      "<table class=\"d\"><tr><td colspan=\"4\" class=\"same\">",
      "Both sides are byte-identical &mdash; no optimization applied to this function.",
      "</td></tr></table>"
    )
    return(list(
      html = paste0(header, " &nbsp; <span class=\"pill pn\">identical</span></span></div>",
                    columns, body, "</section>"),
      added = 0, removed = 0, identical = TRUE,
      before_name = before_name, after_name = after_name
    ))
  }

  rows <- pair_rows(diff_ops(before_lines, after_lines))

  # Count the changes for the summary table at the top of the page. A "ch" row
  # is one line removed and one added.
  added <- 0
  removed <- 0
  for (row in rows) {
    if (row$cls == "ins") added <- added + 1
    if (row$cls == "del") removed <- removed + 1
    if (row$cls == "ch")  { added <- added + 1; removed <- removed + 1 }
  }

  # Find the unchanged runs that are long enough to fold. Each one is recorded
  # as the range of row positions to hide.
  fold_starts <- integer(0)
  fold_ends   <- integer(0)
  run_start <- NA_integer_
  for (k in seq_along(rows)) {
    is_equal <- rows[[k]]$cls == "eq"
    if (is_equal && is.na(run_start)) {
      run_start <- k
    }
    run_has_ended <- !is_equal || k == length(rows)
    if (run_has_ended && !is.na(run_start)) {
      run_end <- if (is_equal) k else k - 1
      if (run_end - run_start + 1 > FOLD_MIN_RUN) {
        fold_starts <- c(fold_starts, run_start + FOLD_CONTEXT)
        fold_ends   <- c(fold_ends,   run_end  - FOLD_CONTEXT)
      }
      run_start <- NA_integer_
    }
  }

  # Emit the rows, dropping a fold button in front of each hidden block.
  body_parts <- character(0)
  fold_number <- 0

  for (k in seq_along(rows)) {
    row <- rows[[k]]

    # Is this row inside a folded block, and is it the first one?
    hidden_group <- ""
    for (f in seq_along(fold_starts)) {
      if (k >= fold_starts[f] && k <= fold_ends[f]) {
        hidden_group <- paste0("g-", section_id, "-f", f)
        if (k == fold_starts[f]) {
          fold_number <- fold_number + 1
          hidden_count <- fold_ends[f] - fold_starts[f] + 1
          body_parts <- c(body_parts, paste0(
            "<tr class=\"fold\"><td colspan=\"4\">",
            "<button type=\"button\" data-group=\"", hidden_group, "\">",
            "Show ", hidden_count, " unchanged lines",
            "</button></td></tr>"
          ))
        }
        break
      }
    }

    left_number  <- if (is.na(row$ai)) "" else row$ai
    right_number <- if (is.na(row$bi)) "" else row$bi
    left_text    <- if (is.na(row$ai)) "" else before_lines[row$ai]
    right_text   <- if (is.na(row$bi)) "" else after_lines[row$bi]

    if (row$cls == "ch") {
      highlighted <- highlight_changed_words(left_text, right_text)
      left_html  <- highlighted$left
      right_html <- highlighted$right
    } else {
      left_html  <- html_escape(left_text)
      right_html <- html_escape(right_text)
    }

    body_parts <- c(body_parts, render_row(
      row$cls, left_number, left_html, right_number, right_html,
      if (nzchar(hidden_group)) paste(hidden_group, "hide") else ""
    ))
  }

  pills <- paste0(
    " &nbsp; <span class=\"pill pa\">+", added, "</span>",
    " <span class=\"pill pr\">&minus;", removed, "</span>"
  )

  list(
    html = paste0(header, pills, "</span></div>", columns,
                  "<table class=\"d\">", paste(body_parts, collapse = "\n"), "</table>",
                  "</section>"),
    added = added, removed = removed, identical = FALSE,
    before_name = before_name, after_name = after_name
  )
}


# The page stylesheet. Kept as one block so it is easy to find and change.
page_style <- function() {
  css_lines <- c(
    ":root{--bg:#fff;--fg:#1b1f23;--mut:#6a737d;--bd:#d8dee4;",
    "--del:#ffebe9;--delb:#ffc1bd;--ins:#e6ffec;--insb:#aceebb;--w:#ffd8a8;--hd:#f6f8fa}",
    "*{box-sizing:border-box}",
    "body{margin:0;background:var(--bg);color:var(--fg);",
    "font:13px/1.5 -apple-system,Segoe UI,Roboto,Helvetica,Arial,sans-serif}",
    "header{padding:20px 24px;border-bottom:1px solid var(--bd);background:var(--hd)}",
    "h1{margin:0 0 4px;font-size:19px}",
    ".sub{color:var(--mut);font-size:13px}",
    ".wrap{padding:16px 24px 60px}",
    "table.sum{border-collapse:collapse;margin:14px 0 0;font-size:13px}",
    "table.sum th,table.sum td{border:1px solid var(--bd);padding:5px 10px;text-align:left}",
    "table.sum th{background:var(--hd)}",
    ".pill{display:inline-block;padding:1px 7px;border-radius:9px;font-size:11px;font-weight:600}",
    ".pa{background:var(--ins);color:#0a5227}.pr{background:var(--del);color:#8a1c13}",
    ".pn{background:var(--hd);color:var(--mut)}",
    "section{margin:30px 0;border:1px solid var(--bd);border-radius:6px;overflow:hidden}",
    ".fh{background:var(--hd);border-bottom:1px solid var(--bd);padding:9px 14px;",
    "font-weight:600;display:flex;justify-content:space-between;align-items:center;gap:12px}",
    ".fh .meta{font-weight:400;color:var(--mut);font-size:12px}",
    ".cols{display:flex;background:var(--hd);border-bottom:1px solid var(--bd);",
    "font-size:11px;font-weight:600;color:var(--mut);text-transform:uppercase;letter-spacing:.04em}",
    ".cols div{width:50%;padding:5px 14px}",
    ".cols div+div{border-left:1px solid var(--bd)}",
    "table.d{width:100%;border-collapse:collapse;table-layout:fixed;",
    "font:12px/1.45 ui-monospace,SFMono-Regular,Consolas,\"Liberation Mono\",monospace}",
    "table.d td{padding:1px 8px;vertical-align:top;white-space:pre-wrap;overflow-wrap:anywhere}",
    "td.n{width:46px;min-width:46px;text-align:right;color:var(--mut);",
    "background:var(--hd);user-select:none;border-right:1px solid var(--bd)}",
    "td.l,td.r{width:calc(50% - 46px)}",
    "td.same{padding:14px;color:var(--mut)}",
    "tr.del td.l{background:var(--del)}tr.del td.r{background:#fafbfc}",
    "tr.ins td.r{background:var(--ins)}tr.ins td.l{background:#fafbfc}",
    "tr.ch td.l{background:var(--del)}tr.ch td.r{background:var(--ins)}",
    ".w{background:var(--w);border-radius:2px}",
    "tr.ch td.l .w{background:var(--delb)}tr.ch td.r .w{background:var(--insb)}",
    "tr.hide{display:none}",
    "tr.fold td{background:var(--hd);border-top:1px solid var(--bd);",
    "border-bottom:1px solid var(--bd);padding:0}",
    "tr.fold button{width:100%;background:none;border:0;padding:5px 14px;text-align:left;",
    "color:#0969da;cursor:pointer;font:inherit}",
    "tr.fold button:hover{background:#eaeef2}",
    "nav{margin:14px 0 0;display:flex;flex-wrap:wrap;gap:6px}",
    "nav a{font-size:12px;padding:3px 9px;border:1px solid var(--bd);border-radius:12px;",
    "color:#0969da;text-decoration:none;background:#fff}",
    "nav a:hover{background:var(--hd)}",
    ".note{margin-top:14px;padding:10px 14px;border-left:3px solid #d4a72c;",
    "background:#fff8c5;font-size:13px}",
    # Printing expands every fold and lays the pages out landscape, so the
    # PDF is a complete record rather than whatever happened to be open.
    "@media print{",
    "  @page{size:A3 landscape;margin:8mm}",
    "  nav,.note{display:none}",
    "  tr.fold{display:none}",
    "  tr.hide{display:table-row}",
    "  body{font-size:11px}",
    "  table.d{font-size:9.5px;line-height:1.35}",
    "  section{break-before:page;border:0}",
    "  section:first-of-type{break-before:avoid}",
    "  tr{break-inside:avoid}",
    "}"
  )
  paste(css_lines, collapse = "\n")
}


# The fold buttons are the only interactive part of the page, so this is all
# the JavaScript there is: find the rows tagged with the button's group and
# toggle the class that hides them.
page_script <- function() {
  script_lines <- c(
    "document.addEventListener('click', function (event) {",
    "  var button = event.target.closest('tr.fold button');",
    "  if (!button) { return; }",
    "  var group = button.getAttribute('data-group');",
    "  var rows = document.getElementsByClassName(group);",
    "  var nowHidden = false;",
    "  for (var i = 0; i < rows.length; i++) {",
    "    rows[i].classList.toggle('hide');",
    "    nowHidden = rows[i].classList.contains('hide');",
    "  }",
    "  button.textContent = nowHidden",
    "    ? 'Show ' + rows.length + ' unchanged lines'",
    "    : 'Hide ' + rows.length + ' unchanged lines';",
    "});"
  )
  paste(script_lines, collapse = "\n")
}


# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

# Paths are relative to the project root, like every other script in here.
if (!dir.exists(BEFORE_DIR) || !dir.exists(AFTER_DIR)) {
  stop("Cannot find ", BEFORE_DIR, " and ", AFTER_DIR,
       ". Run this from the project root: Rscript --no-init-file scripts/build_query_diff.R")
}

before_files <- sort(list.files(BEFORE_DIR, pattern = "\\.sql$"))
after_files  <- sort(list.files(AFTER_DIR,  pattern = "\\.sql$"))

if (length(before_files) == 0) {
  stop("No .sql files in ", BEFORE_DIR)
}

# Both folders must describe the same set of queries, or a section would be
# silently missing from the review.
only_before <- setdiff(before_files, after_files)
only_after  <- setdiff(after_files, before_files)
if (length(only_before) > 0 || length(only_after) > 0) {
  stop("sql/before and sql/after do not hold the same file names.\n",
       "  only in before: ", paste(only_before, collapse = ", "), "\n",
       "  only in after:  ", paste(only_after,  collapse = ", "))
}

cat("Building", OUTPUT_FILE, "from", length(before_files), "query pairs\n\n")

section_html <- character(0)
summary_rows <- character(0)
nav_links <- character(0)

for (n in seq_along(before_files)) {
  file_name <- before_files[n]

  before_lines <- read_sql_file(file.path(BEFORE_DIR, file_name))
  after_lines  <- read_sql_file(file.path(AFTER_DIR,  file_name))

  section <- render_section(n, file_name, before_lines, after_lines)
  section_html <- c(section_html, section$html)

  if (section$identical) {
    change_cell <- "<span class=\"pill pn\">identical</span>"
  } else {
    change_cell <- paste0("<span class=\"pill pa\">+", section$added, "</span> ",
                          "<span class=\"pill pr\">&minus;", section$removed, "</span>")
  }

  summary_rows <- c(summary_rows, paste0(
    "<tr><td><a href=\"#f", n, "\">", html_escape(file_name), "</a></td>",
    "<td><code>", html_escape(section$before_name), "</code></td>",
    "<td><code>", html_escape(section$after_name), "</code></td>",
    "<td>", change_cell, "</td></tr>"
  ))

  nav_links <- c(nav_links, paste0("<a href=\"#f", n, "\">", n, "</a>"))

  cat(sprintf("  %2d. %-38s %4d -> %4d lines   +%-4d -%-4d\n",
              n, file_name, length(before_lines), length(after_lines),
              section$added, section$removed))
}

page <- paste0(
  "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n",
  "<meta charset=\"utf-8\">\n",
  "<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">\n",
  "<title>Dolphin Query Optimization - Side-by-Side Review</title>\n",
  "<style>\n", page_style(), "\n</style>\n",
  "</head>\n<body>\n",
  "<header><h1>Dolphin Query Optimization - Side-by-Side Review</h1>",
  "<div class=\"sub\">Left: the old queries (production on 1 July), now stored in <code>PDIL_DEV_DCH04</code>. ",
  "Right: Juhi's optimized rewrite (<code>sql/after</code>), kept for reference to track the changes. ",
  "The optimized versions are now live in <code>PDIL_PROD</code>. Changed text within a line is highlighted.</div></header>\n",
  "<div class=\"wrap\">\n",
  "<table class=\"sum\">\n",
  "<tr><th>File</th><th>Before</th><th>After</th><th>Change</th></tr>\n",
  paste(summary_rows, collapse = "\n"), "\n",
  "</table>\n",
  "<nav>", paste(nav_links, collapse = ""), "</nav>\n",
  "<div class=\"note\"><strong>Reviewing:</strong> long unchanged blocks are folded ",
  "&mdash; click any fold to expand it. Printing expands everything.</div>\n",
  paste(section_html, collapse = "\n"), "\n",
  "</div>\n",
  "<script>\n", page_script(), "\n</script>\n",
  "</body>\n</html>\n"
)

# Write LF line endings whatever platform this runs on, to match the other
# generated files in the repo.
output_connection <- file(OUTPUT_FILE, open = "wb")
writeLines(enc2utf8(page), output_connection, sep = "", useBytes = TRUE)
close(output_connection)

cat("\nWrote ", OUTPUT_FILE, " (",
    format(file.info(OUTPUT_FILE)$size / 1024, digits = 1), " KB)\n", sep = "")

#!/usr/bin/env Rscript
# Generate a summary webpage from typing results.
# Usage: Rscript scripts/generate_webpage.R <results_dir> <output.html> [baseline_dir]
#
# When [baseline_dir] is given (and points to a dir with summary.csv +
# functions.csv), the index page also shows progress vs that baseline:
# global Δ cards, per-package Δ-typed column, and was/now status tags
# on per-function rows.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) {
  stop("Usage: Rscript generate_webpage.R <results_dir> <output.html> [baseline_dir]")
}

results_dir <- args[1]
output_file <- args[2]
baseline_dir <- if (length(args) >= 3 && nzchar(args[3]) && tolower(args[3]) != "none") {
  args[3]
} else {
  NULL
}

# Validate baseline (silently disable if csv missing).
if (!is.null(baseline_dir)) {
  b_summary_path  <- file.path(baseline_dir, "summary.csv")
  b_funcs_path    <- file.path(baseline_dir, "functions.csv")
  if (!file.exists(b_summary_path) || !file.exists(b_funcs_path)) {
    message(sprintf("Baseline dir '%s' has no summary.csv/functions.csv; ignoring.", baseline_dir))
    baseline_dir <- NULL
  }
}

summary_df   <- read.csv(file.path(results_dir, "summary.csv"),  stringsAsFactors = FALSE)
functions_df <- read.csv(file.path(results_dir, "functions.csv"), stringsAsFactors = FALSE)
crashes_df   <- read.csv(file.path(results_dir, "crashes.csv"),  stringsAsFactors = FALSE)

b_summary_df   <- if (!is.null(baseline_dir)) read.csv(file.path(baseline_dir, "summary.csv"),  stringsAsFactors = FALSE) else NULL
b_functions_df <- if (!is.null(baseline_dir)) read.csv(file.path(baseline_dir, "functions.csv"), stringsAsFactors = FALSE) else NULL

# Written by the tyr-era parser only; NULL for a NativeSem-era results dir.
read_opt_csv <- function(dir, name) {
  path <- file.path(dir, name)
  if (file.exists(path)) read.csv(path, stringsAsFactors = FALSE) else NULL
}
links_df        <- read_opt_csv(results_dir, "links.csv")
entry_points_df <- read_opt_csv(results_dir, "entry_points.csv")
# Written only by a run with FUZZ=1.
fuzz_df         <- read_opt_csv(results_dir, "fuzz.csv")
fuzz_samples_df <- read_opt_csv(results_dir, "fuzz_samples.csv")

# --- Column aliases ---
# The CSV schema grows additively. NativeSem-era runs carry only the native
# columns; tyr runs keep those names (still meaning native) and add r_*
# (strict) and rg_* (gradual) columns beside them, plus side/mode on
# functions.csv. Everything below reads through these aliases, so one script
# renders either kind of results dir, against a baseline of either kind.
getcol <- function(df, name, default = NA) {
  if (!is.null(df) && name %in% names(df)) df[[name]] else rep(default, NROW(df))
}

native_cols <- function(df) {
  ep_call     <- getcol(df, "ep_call", 0L)
  ep_c        <- getcol(df, "ep_c", 0L)
  ep_fortran  <- getcol(df, "ep_fortran", 0L)
  ep_external <- getcol(df, "ep_external", 0L)
  list(
    n          = getcol(df, "n_functions", 0L),
    typed      = getcol(df, "n_typed", 0L),
    untypeable = getcol(df, "n_untypeable", 0L),
    timeout    = getcol(df, "n_timeout", 0L),
    ep_call = ep_call, ep_c = ep_c, ep_fortran = ep_fortran, ep_external = ep_external,
    # Distinct entry-point symbols. Older runs only have the per-convention
    # counts, whose sum counts a symbol twice when it is reached under two
    # conventions.
    ep         = if (!is.null(df) && "n_ep" %in% names(df)) df$n_ep
                 else ep_call + ep_c + ep_fortran + ep_external,
    ep_typed   = getcol(df, "n_ep_typed", 0L),
    # tyr-era only (NA before).
    ep_reached = getcol(df, "n_ep_reached", NA_integer_),
    ep_linked  = getcol(df, "n_ep_linked", NA_integer_),
    from_c_sig = getcol(df, "n_from_c_sig", NA_integer_),
    n_c_files  = getcol(df, "n_c_files", NA_integer_)
  )
}

# R definitions (r_*: strict run, rg_*: gradual run). All NA on a
# NativeSem-era run, which is what HAVE_R tests.
r_cols <- function(df) {
  list(
    n               = getcol(df, "r_n_defs", NA_integer_),
    typed           = getcol(df, "r_n_typed", NA_integer_),
    untypeable      = getcol(df, "r_n_untypeable", NA_integer_),
    timeout         = getcol(df, "r_n_timeout", NA_integer_),
    skipped         = getcol(df, "r_n_skipped", NA_integer_),
    unknown         = getcol(df, "r_n_unknown", NA_integer_),
    stmts           = getcol(df, "r_n_stmts", NA_integer_),
    unbound_prelude = getcol(df, "r_n_unbound_prelude", NA_integer_),
    unbound_native  = getcol(df, "r_n_unbound_native", NA_integer_),
    files_unparsed  = getcol(df, "r_n_files_unparsed", NA_integer_),
    g_typed         = getcol(df, "rg_n_typed", NA_integer_),
    g_untypeable    = getcol(df, "rg_n_untypeable", NA_integer_),
    g_timeout       = getcol(df, "rg_n_timeout", NA_integer_)
  )
}

# Every pre-tyr function row is a native function from the one (strict) run.
# `degenerate` (result type is `empty`) is NA there: it is then recomputed
# from the type string, which only works for native types.
backfill_functions <- function(df) {
  if (is.null(df)) return(NULL)
  df$side <- getcol(df, "side", "native")
  df$mode <- getcol(df, "mode", "strict")
  df$degenerate <- getcol(df, "degenerate", NA)
  df$any_arg <- getcol(df, "any_arg", NA)
  df$any_args <- getcol(df, "any_args", NA)
  df$anonymous <- getcol(df, "anonymous", FALSE)
  for (col in c("timing_sec", "file", "line", "annotated", "error_name",
                "unbound_kind", "error_line"))
    df[[col]] <- getcol(df, col, NA)
  df
}
functions_df   <- backfill_functions(functions_df)
b_functions_df <- backfill_functions(b_functions_df)

nat   <- native_cols(summary_df)
rs    <- r_cols(summary_df)
b_nat <- if (!is.null(b_summary_df)) native_cols(b_summary_df) else NULL
HAVE_NATIVE <- any(nat$n > 0, na.rm = TRUE)
HAVE_R      <- any(!is.na(rs$n))

# The LLM fallback (tyr's --llm), over both modes: a run without it has no
# llm_* columns, or zeros.
llm_cols <- function(df) {
  both <- function(f) rowSums(cbind(getcol(df, paste0("r_", f), 0), getcol(df, paste0("rg_", f), 0)), na.rm = TRUE)
  model <- getcol(df, "rg_llm_model", NA_character_)
  model[is.na(model)] <- getcol(df, "r_llm_model", NA_character_)[is.na(model)]
  list(model = model, tried = both("n_llm_tried"), typed = both("n_llm_typed"),
       gave_up = both("n_llm_gave_up"), error = both("n_llm_error"),
       input = both("llm_input_tokens"), output = both("llm_output_tokens"),
       cache_read = both("llm_cache_read_tokens"), cache_write = both("llm_cache_write_tokens"),
       sec = both("llm_sec"))
}
llm <- llm_cols(summary_df)
HAVE_LLM <- any(llm$tried > 0, na.rm = TRUE)

# What the LLM fallback cost, from its token counts and llm_prices.csv (USD
# per million tokens, per provider:model). NA for a model with no price there.
LLM_PRICES <- if (file.exists("llm_prices.csv")) read.csv("llm_prices.csv", stringsAsFactors = FALSE) else NULL
llm_cost <- function(model, input, output, cache_read, cache_write) {
  p <- if (is.null(LLM_PRICES)) NULL else LLM_PRICES[match(model, LLM_PRICES$model), , drop = FALSE]
  if (is.null(p)) return(rep(NA_real_, length(model)))
  z <- function(v) ifelse(is.na(v), 0, as.numeric(v))
  (z(input) * p$input + z(output) * p$output +
   z(cache_read) * p$cache_read + z(cache_write) * p$cache_write) / 1e6
}
fmt_usd <- function(x) ifelse(is.na(x), NA_character_,
                              ifelse(x < 0.01, sprintf("$%.4f", x), sprintf("$%.2f", x)))
llm$cost <- llm_cost(llm$model, llm$input, llm$output, llm$cache_read, llm$cache_write)

# Fuzzing of the strict run (fz_*). The counts are NA for a package that was
# not fuzzed, or whose run was killed before the fuzzing reported.
fuzz_cols <- function(df) {
  g <- function(name) getcol(df, paste0("fz_", name), NA_integer_)
  list(fuzzed = getcol(df, "fz_fuzzed", 0L) %in% 1,
       defs = g("n_defs"), ungeneratable = g("n_ungeneratable"), n_in = g("n_in"), n_out = g("n_out"),
       ok = g("n_ok"), unknown = g("n_unknown"), error_pkg = g("n_error_pkg"),
       error_type = g("n_error_type"), unsound = g("n_unsound"),
       unsound_samples = g("n_unsound_samples"), rejected = g("n_rejected"),
       accepted = g("n_accepted"), accepted_samples = g("n_accepted_samples"),
       crash = g("n_crash"), effects = g("n_effects"), not_run = g("n_not_run"))
}
fz   <- fuzz_cols(summary_df)
b_fz <- if (!is.null(b_summary_df)) fuzz_cols(b_summary_df) else NULL
HAVE_FUZZ <- !is.null(fuzz_df) && any(fz$fuzzed)
if (HAVE_FUZZ && is.null(fuzz_samples_df))
  fuzz_samples_df <- as.data.frame(setNames(rep(list(character()), 12L),
    c("package", "def", "kind", "id", "dir", "verdict", "args", "param", "op", "expected",
      "result", "error_message")))

# Baseline matching key: package, side, file, name, occurrence, mode.
# `occurrence` numbers repeated rows in order within a mode (R files hold many
# anonymous statements). `file` only takes part when both runs record it, so
# a NativeSem-era baseline still matches a tyr run. Mode comes last, so a
# strict key turns into its gradual twin by replacing the suffix.
SEP <- "\x1f"
use_file_key <- !is.null(b_functions_df) &&
  any(!is.na(functions_df$file)) && any(!is.na(b_functions_df$file))
function_keys <- function(df) {
  if (nrow(df) == 0L) return(character())
  file <- if (use_file_key) ifelse(is.na(df$file), "", df$file) else ""
  stem <- paste(df$package, df$side, file, df$function_name, sep = SEP)
  occurrence <- ave(seq_along(stem), stem, df$mode, FUN = seq_along)
  paste(stem, occurrence, df$mode, sep = SEP)
}
gradual_key <- function(key) sub(paste0(SEP, "strict$"), paste0(SEP, "gradual"), key)
functions_df$key <- function_keys(functions_df)
if (!is.null(b_functions_df)) b_functions_df$key <- function_keys(b_functions_df)

# Which C functions are analysed is not fixed: tyr keeps those the entry
# points reach, and all of them when it finds no entry point (e.g. the R side
# did not parse). Raw typed counts would then credit or blame functions for
# entering or leaving the count, so native deltas are taken over the functions
# both runs analysed, and the change of scope is reported apart. One row per
# package present in both runs.
native_scope <- NULL
if (!is.null(b_functions_df)) {
  pkg_levels <- union(summary_df$package, b_summary_df$package)
  typed_by_key <- function(df) {
    nd <- df[df$side == "native" & df$mode == "strict", , drop = FALSE]
    split(setNames(nd$status == "typed", nd$key), factor(nd$package, levels = pkg_levels))
  }
  now_t    <- typed_by_key(functions_df)
  before_t <- typed_by_key(b_functions_df)
  pkgs <- intersect(summary_df$package, b_summary_df$package)
  native_scope <- data.frame(package = pkgs,
    added   = vapply(pkgs, function(p) sum(!(names(now_t[[p]]) %in% names(before_t[[p]]))), integer(1)),
    removed = vapply(pkgs, function(p) sum(!(names(before_t[[p]]) %in% names(now_t[[p]]))), integer(1)),
    typed_now = vapply(pkgs, function(p) {
      a <- now_t[[p]]; sum(a[names(a) %in% names(before_t[[p]])]) }, integer(1)),
    typed_before = vapply(pkgs, function(p) {
      b <- before_t[[p]]; sum(b[names(b) %in% names(now_t[[p]])]) }, integer(1)),
    row.names = pkgs, stringsAsFactors = FALSE)
}
scope_moved <- function(pkg) !is.null(native_scope) && pkg %in% native_scope$package &&
  native_scope[pkg, "added"] + native_scope[pkg, "removed"] > 0L

# How much slower or faster a function types than in the baseline: the ratio
# of its typing times, this run's over the baseline's, for the native functions
# and the R definitions (strict mode) both runs typed. A run's total time also
# moves with the functions that start or stop typing or timing out; this
# median does not. A function under RATIO_FLOOR seconds in both runs is left
# out: at that scale the ratio measures the clock. [time_ratios] is NULL
# without a baseline that has the times, otherwise one row per such function.
RATIO_FLOOR <- 0.01
time_ratios <- NULL
if (!is.null(b_functions_df)) {
  typed_times <- function(df) {
    d <- df[df$status == "typed" & !is.na(df$timing_sec) &
            (df$side == "native" | df$mode == "strict"), , drop = FALSE]
    d[, c("package", "side", "key", "timing_sec")]
  }
  m <- merge(typed_times(functions_df), typed_times(b_functions_df)[, c("key", "timing_sec")],
             by = "key", suffixes = c("", "_before"))
  m <- m[pmax(m$timing_sec, m$timing_sec_before) >= RATIO_FLOOR & m$timing_sec_before > 0, , drop = FALSE]
  if (nrow(m) > 0L) time_ratios <- data.frame(package = m$package, side = m$side,
    ratio = m$timing_sec / m$timing_sec_before, stringsAsFactors = FALSE)
}
# The median ratio of [rows] (of [time_ratios]), rendered as "×0.94", coloured
# as [time_change_html] colours a change: grey within 10%. The tooltip gives
# the count and the median of each side.
ratio_html <- function(rows) {
  if (is.null(rows) || nrow(rows) == 0L) return('<span class="na">&mdash;</span>')
  r <- median(rows$ratio)
  cls <- if (abs(r - 1) < 0.1) "delta-zero" else if (r > 1) "delta-bad" else "delta-good"
  side_str <- function(s, what) {
    x <- rows$ratio[rows$side == s]
    if (length(x) == 0L) NULL else sprintf("%s: &times;%.2f over %d", what, median(x), length(x))
  }
  sprintf('<span class="delta %s" title="median of this run&#39;s typing time over the baseline&#39;s, for the %d function%s typed in both runs (%s); those under %g s in both runs are left out">&times;%.2f</span>',
    cls, nrow(rows), if (nrow(rows) == 1L) "" else "s",
    paste(c(side_str("native", "native"), side_str("r", "R strict")), collapse = "; "),
    RATIO_FLOOR, r)
}

raw_dir <- "work/raw_output"
sources_root <- "work/sources"
pkg_dir <- file.path(dirname(output_file), "pkg")
dir.create(pkg_dir, recursive = TRUE, showWarnings = FALSE)

# --- Checker version (captured at typecheck time by record_checker_version.sh) ---
read_one_line <- function(path) {
  if (!file.exists(path)) return(NA_character_)
  v <- tryCatch(readLines(path, n = 1L, warn = FALSE), error = function(e) character())
  if (length(v) == 0L || !nzchar(v[1L])) NA_character_ else v[1L]
}
read_all_lines <- function(path) {
  if (!file.exists(path)) return(character())
  tryCatch(readLines(path, warn = FALSE), error = function(e) character())
}
# The four commits a tyr checker was built from (see
# record_checker_version.sh). NULL for a NativeSem-era results dir.
read_json_file <- function(path) {
  if (!file.exists(path) || !requireNamespace("jsonlite", quietly = TRUE)) return(NULL)
  tryCatch(jsonlite::fromJSON(path), error = function(e) NULL)
}
# Images built before tyr's rename record its commit under "typr".
read_provenance <- function(dir) {
  p <- read_json_file(file.path(dir, "provenance.json"))
  if (!is.null(p) && is.null(p$tyr) && !is.null(p$typr)) p$tyr <- p$typr
  p
}
load_checker_meta <- function(dir) {
  list(
    version = read_one_line(file.path(dir, "checker_version.txt")),
    subject = read_one_line(file.path(dir, "checker_subject.txt")),
    status  = read_all_lines(file.path(dir, "checker_status.txt")),
    prov    = read_provenance(dir),
    runner  = read_json_file(file.path(dir, "runner.json"))
  )
}
# The GitHub Actions run and its runner's CPU (record_runner.sh), as
# " · CI run #238 · AMD EPYC 7763 ...". Empty when runner.json is missing.
run_html <- function(meta) {
  r <- meta$runner
  if (is.null(r)) return("")
  str <- function(x) if (is.null(x) || length(x) != 1L || is.na(x) || !nzchar(x)) NA_character_ else as.character(x)
  url <- str(r$run_url); num <- str(r$run_number); cpu <- str(r$cpu_model)
  label <- if (!is.na(num)) sprintf("CI run #%s", esc(num)) else "CI run"
  parts <- c(
    if (!is.na(url)) sprintf('<a href="%s">%s</a>', esc(url), label),
    if (!is.na(cpu) && cpu != "unknown") {
      mem <- suppressWarnings(as.numeric(str(r$mem_total_kb)))
      tip <- paste(c(if (!is.na(str(r$nproc))) sprintf("%s cores", esc(r$nproc)),
                     if (!is.na(mem)) sprintf("%.0f GB", mem / 1024^2)), collapse = ", ")
      sprintf('<span title="the runner&#39;s CPU%s: timings depend on it">%s</span>',
              if (nzchar(tip)) paste0(" (", tip, ")") else "", esc(cpu))
    })
  if (length(parts) == 0L) "" else paste0(" &middot; ", paste(parts, collapse = " &middot; "))
}
checker_meta  <- load_checker_meta(results_dir)
b_checker_meta <- if (!is.null(baseline_dir)) load_checker_meta(baseline_dir) else NULL

# Vendor Prism (syntax highlighter) assets next to the generated HTML.
# Sourced from assets/ at repo root; script is expected to run with cwd = repo root.
assets_dst <- file.path(dirname(output_file), "assets")
dir.create(assets_dst, recursive = TRUE, showWarnings = FALSE)
prism_assets <- c(
  "prism.css",
  "prism-core.min.js",
  "prism-clike.min.js",
  "prism-c.min.js",
  "prism-r.min.js",
  "tyr-logo.svg"  # tyr's logo (docs/logo.svg there), in the page headers
)
for (f in prism_assets) {
  src <- file.path("assets", f)
  if (file.exists(src)) {
    file.copy(src, file.path(assets_dst, f), overwrite = TRUE)
  } else {
    warning(sprintf("missing dashboard asset %s; syntax highlighting may not work", src))
  }
}

# Asset reference helpers; prefix is "" for index, "../" for per-package pages.
prism_head <- function(prefix = "") sprintf('<link rel="stylesheet" href="%sassets/prism.css">', prefix)
# tyr's logo, linked to its repository, at the start of a page's title.
tyr_logo <- function(prefix = "")
  sprintf('<a class="tyr-logo" href="https://github.com/PRL-PRG/tyr" title="tyr, the type checker"><img src="%sassets/tyr-logo.svg" alt="tyr"></a>', prefix)
prism_script <- function(prefix = "") {
  paste(sprintf(
    '<script src="%sassets/%s" defer></script>',
    prefix,
    c("prism-core.min.js", "prism-clike.min.js", "prism-c.min.js", "prism-r.min.js")
  ), collapse = "")
}

# --- Aggregate stats ---
n_packages    <- nrow(summary_df)
# A package counts as crashed when either of its runs did.
crashed_any   <- getcol(summary_df, "crashed", 0L) %in% 1 | getcol(summary_df, "rg_crashed", 0L) %in% 1
n_crashed     <- sum(crashed_any)
n_ok          <- n_packages - n_crashed

total_functions  <- sum(nat$n, na.rm = TRUE)
total_typed      <- sum(nat$typed, na.rm = TRUE)
total_untypeable <- sum(nat$untypeable, na.rm = TRUE)
total_timeout    <- sum(nat$timeout, na.rm = TRUE)
total_ep_call    <- sum(nat$ep_call,     na.rm = TRUE)
total_ep_c       <- sum(nat$ep_c,        na.rm = TRUE)
total_ep_fortran <- sum(nat$ep_fortran,  na.rm = TRUE)
total_ep_external<- sum(nat$ep_external, na.rm = TRUE)
total_ep         <- if ("n_ep" %in% names(summary_df)) sum(nat$ep, na.rm = TRUE) else
                      total_ep_call + total_ep_c + total_ep_fortran + total_ep_external
total_ep_typed   <- sum(nat$ep_typed,  na.rm = TRUE)

pct_overall  <- if (total_functions > 0) round(100 * total_typed / total_functions, 1) else 0
pct_ep_typed <- if (total_ep > 0) round(100 * total_ep_typed / total_ep, 1) else 0

# Per-error-category counts (status untypeable+timeout, grouped by error_title;
# all timeouts go into a single "timeout" bucket). One side and mode at a time:
# the native and R error vocabularies are disjoint.
error_category_counts <- function(fdf, side = "native", mode = "strict") {
  fdf <- fdf[fdf$side == side & fdf$mode == mode & !fdf$anonymous, , drop = FALSE]
  if (nrow(fdf) == 0) return(setNames(integer(0), character(0)))
  # A `fallback` function failed inference before being bound at its C
  # signature: its failure is counted too.
  ut <- fdf[fdf$status != "typed", ]
  if (nrow(ut) == 0) return(setNames(integer(0), character(0)))
  cat_label <- ifelse(ut$status == "timeout", "timeout",
               ifelse(ut$status == "skipped", "skipped (tyr caught an exception)",
               ifelse(ut$status == "unknown", "unrecognised failure (no type, no error block)",
               ifelse(is.na(ut$error_title), ut$status, ut$error_title))))
  tbl <- table(cat_label)
  setNames(as.integer(tbl), names(tbl))
}
err_now  <- error_category_counts(functions_df)
err_base <- if (!is.null(b_functions_df)) error_category_counts(b_functions_df) else integer(0)

# error_cats data.frame for the legacy "Error and timeout categories" table
error_cats <- if (length(err_now) > 0) {
  ord <- order(-err_now)
  data.frame(category = names(err_now)[ord], count = err_now[ord], stringsAsFactors = FALSE)
} else {
  data.frame(category = character(0), count = integer(0))
}

# --- HTML helpers ---
esc <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;",  x, fixed = TRUE)
  x <- gsub(">", "&gt;",  x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

# --- Function types: one overload per line ---
# A function type is often an intersection of arrows, its overloads:
# "∀'a. ([A] -> B) & ([C] -> D)", or for an R closure
# "∀'a. (((x: A) -> B) & ((x: C) -> D))<> with { }". Printed as one string, the
# overloads are hard to tell apart; type_sig_html shades them alternately and
# puts the top-level & in bold. The type is split at the &s of
# nesting depth 0 (counting (), [] and {}, not <>: "->" contains a ">"), and
# only when every part is a parenthesized arrow; any other type is printed as
# is.
split_top_and <- function(s) {
  ch <- strsplit(s, "")[[1]]
  depth <- 0L; start <- 1L; parts <- character(); i <- 1L; n <- length(ch)
  while (i <= n) {
    c <- ch[i]
    if (c %in% c("(", "[", "{")) depth <- depth + 1L
    else if (c %in% c(")", "]", "}")) depth <- depth - 1L
    else if (depth == 0L && c == "&" && i > 1L && i < n && ch[i - 1L] == " " && ch[i + 1L] == " ") {
      parts <- c(parts, paste(ch[start:(i - 2L)], collapse = ""))
      start <- i + 2L
    }
    i <- i + 1L
  }
  c(parts, paste(ch[start:n], collapse = ""))
}
# The position of the parenthesis closing the one at position 1, or NA.
closing_paren <- function(ch) {
  depth <- 0L
  for (i in seq_along(ch)) {
    if (ch[i] %in% c("(", "[", "{")) depth <- depth + 1L
    else if (ch[i] %in% c(")", "]", "}")) {
      depth <- depth - 1L
      if (depth == 0L) return(i)
    }
  }
  NA_integer_
}
is_paren_arrow <- function(p) {
  ch <- strsplit(p, "")[[1]]
  length(ch) > 1L && ch[1] == "(" && identical(closing_paren(ch), length(ch)) && grepl("->", p, fixed = TRUE)
}
# The arrow of a function type, "D -> R" or "D --> R": the first one at
# nesting depth 0 (an arrow in a parameter type is nested), in bold, and the
# return type R marked, so that it can be found at a glance. A type that is
# not an arrow at depth 0 is tried inside its outer parentheses, as in the
# R form "((x: A) -> R)<> with { }"; anything else is printed as is.
arrow_html <- function(s) {
  ch <- strsplit(s, "")[[1]]
  n <- length(ch); depth <- 0L; i <- 1L
  while (i < n) {
    c <- ch[i]
    if (c %in% c("(", "[", "{")) depth <- depth + 1L
    else if (c %in% c(")", "]", "}")) depth <- depth - 1L
    else if (depth == 0L && c == "-" && ch[i + 1L] %in% c(">", "-")) {
      len <- if (ch[i + 1L] == ">") 2L else if (i + 2L <= n && ch[i + 2L] == ">") 3L else 0L
      if (len > 0L) {
        dom <- if (i > 1L) paste(ch[1:(i - 1L)], collapse = "") else ""
        arr <- paste(ch[i:(i + len - 1L)], collapse = "")
        ret <- if (i + len <= n) paste(ch[(i + len):n], collapse = "") else ""
        return(sprintf('%s<b class="ty-arrow">%s</b><span class="ty-ret">%s</span>',
                       esc(dom), esc(arr), esc(ret)))
      }
    }
    i <- i + 1L
  }
  if (n > 2L && ch[1] == "(") {
    j <- closing_paren(ch)
    if (!is.na(j) && j > 2L) {
      inner <- paste(ch[2:(j - 1L)], collapse = "")
      if (grepl("->", inner, fixed = TRUE))
        return(paste0("(", arrow_html(inner), ")",
                      if (j < n) esc(paste(ch[(j + 1L):n], collapse = "")) else ""))
    }
  }
  esc(s)
}

# The type of an R closure is printed with its attributes: "(D -> R)<>", or
# "(D -> R)<> where x1 = \u2026" when it is recursive. A closure defined at the top
# level never has any, so the "(\u2026)<>" only clutters the type: it is removed,
# leaving "D -> R" (and its where clause). A closure with attributes
# ("(\u2026)<> with { \u2026 }", "(\u2026)<`a>") keeps them.
# split_closure_attrs gives the type without them and the where clause apart
# (" where …", or ""), or NULL when the type is not of that form.
split_closure_attrs <- function(s) {
  if (is.na(s) || !startsWith(s, "(")) return(NULL)
  ch <- strsplit(s, "")[[1]]
  j <- closing_paren(ch)
  if (is.na(j) || j <= 2L) return(NULL)
  after <- if (j < length(ch)) paste(ch[(j + 1L):length(ch)], collapse = "") else ""
  if (!(after == "<>" || startsWith(after, "<> where "))) return(NULL)
  list(type = paste(ch[2:(j - 1L)], collapse = ""), where = substring(after, 3L))
}
strip_closure_attrs <- function(s) {
  p <- split_closure_attrs(s)
  if (is.null(p)) s else paste0(p$type, p$where)
}
# The same, after the quantifier of a polymorphic type ("\u2200'a. (\u2026)<>").
strip_closure_attrs_q <- function(s) {
  if (is.na(s)) return(s)
  m <- regmatches(s, regexec("^(\u2200[^.]*\\.) (.*)$", s))[[1]]
  if (length(m) == 3L) paste(m[2], strip_closure_attrs(m[3])) else strip_closure_attrs(s)
}

type_sig_html <- function(s) {
  if (is.na(s) || !nzchar(s)) return(esc(s))
  quant <- ""; rest <- s
  m <- regmatches(s, regexec("^(\u2200[^.]*\\.) (.*)$", s))[[1]]
  if (length(m) == 3L) { quant <- m[2]; rest <- m[3] }
  where <- ""
  p <- split_closure_attrs(rest)
  if (!is.null(p)) { rest <- p$type; where <- p$where }
  open <- ""; close <- ""
  parts <- split_top_and(rest)
  if (length(parts) < 2L && startsWith(rest, "(")) {
    ch <- strsplit(rest, "")[[1]]
    j <- closing_paren(ch)
    if (!is.na(j) && j > 2L) {
      inner <- paste(ch[2:(j - 1L)], collapse = "")
      inner_parts <- split_top_and(inner)
      if (length(inner_parts) >= 2L) {
        parts <- inner_parts; open <- "("
        close <- paste0(")", if (j < length(ch)) paste(ch[(j + 1L):length(ch)], collapse = "") else "")
      }
    }
  }
  if (length(parts) < 2L || !all(vapply(parts, is_paren_arrow, logical(1))))
    return(paste0(if (nzchar(quant)) sprintf('<span class="ovl-quant">%s</span> ', esc(quant)) else "",
                  arrow_html(rest), esc(where)))
  ovls <- vapply(seq_along(parts), function(k) {
    p <- parts[k]
    cls <- c("ovl", if (k %% 2L == 0L) "ovl-alt", if (grepl("-> empty\\)$", p)) "ovl-err")
    sprintf('<span class="%s">%s</span>', paste(cls, collapse = " "), arrow_html(p))
  }, character(1))
  paste0(if (nzchar(quant)) sprintf('<span class="ovl-quant">%s</span> ', esc(quant)) else "",
         if (nzchar(open)) esc(open) else "",
         paste(ovls, collapse = '<b class="ovl-and">&amp;</b>'),
         if (nzchar(close)) sprintf('<span class="ovl-close">%s</span>', esc(close)) else "",
         esc(where))
}

pct_bar <- function(typed, total, empty_label = "no functions analysed") {
  if (is.na(total) || total == 0) return(sprintf('<span class="na">%s</span>', empty_label))
  pct <- round(100 * typed / total, 1)
  hue <- round(pct * 1.2)  # 0=red, 120=green
  sprintf(
    '<div class="bar-bg"><div class="bar-fill" style="width:%.1f%%;background:hsl(%d,70%%,45%%)"></div><span class="bar-label">%d / %d (%.1f%%)</span></div>',
    pct, hue, typed, total, pct
  )
}

# good_dir = +1 (higher is better) or -1 (lower is better); fmt formats the
# magnitude (e.g. "%.1f%%" for percentage points).
delta_html <- function(delta, good_dir = 1, fmt = "%d") {
  if (is.na(delta)) return('<span class="delta delta-na">&mdash;</span>')
  if (delta == 0)  return('<span class="delta delta-zero">0</span>')
  good <- (delta > 0 && good_dir > 0) || (delta < 0 && good_dir < 0)
  cls <- if (good) "delta-good" else "delta-bad"
  sign <- if (delta > 0) "+" else "" # negative numbers already include their sign
  sprintf(paste0('<span class="delta %s">%s', fmt, '</span>'), cls, sign, delta)
}

# Format a per-function timing value (seconds) for the dashboard. The runner
# emits 6 decimals which is too noisy; show 3 digits below 1s, 2 above.
fmt_func_timing <- function(t) {
  if (is.na(t)) return("&mdash;")
  if (t < 1) sprintf("%.3f s", t) else sprintf("%.2f s", t)
}

# --- "empty return type" detection ---
# A typed function whose *result* type is unconditionally `empty` (bottom) is a
# red flag: inference concluded the function never produces a usable value. We
# only flag when *every* top-level arrow returns `empty` (so a refinement like
# `((A -> ()) & (B -> empty))`, where only the null-input branch is bottom, is
# NOT flagged).

# Strip one or more layers of parentheses that wrap the whole string. Brackets
# {} and [] count toward depth so we don't mis-peel `({...})`.
peel_outer_parens <- function(s) {
  s <- trimws(s)
  repeat {
    if (nchar(s) < 2L || substr(s, 1L, 1L) != "(") break
    chars <- strsplit(s, "", fixed = TRUE)[[1]]
    depth <- 0L; matched_at <- -1L
    for (i in seq_along(chars)) {
      c <- chars[i]
      if (c == "(" || c == "{" || c == "[") depth <- depth + 1L
      else if (c == ")" || c == "}" || c == "]") {
        depth <- depth - 1L
        if (depth == 0L) { matched_at <- i; break }
      }
    }
    if (matched_at == nchar(s)) s <- trimws(substr(s, 2L, nchar(s) - 1L)) else break
  }
  s
}

returns_only_empty <- function(sig) {
  if (is.na(sig) || !nzchar(trimws(sig))) return(FALSE)
  s0 <- gsub("<\\.\\.\\.>", "", sig)        # drop recursive-type markers
  s0 <- sub("^∀[^.]*\\.\\s*", "", s0)  # strip leading `∀'a.` quantifier
  rec <- function(s) {
    s <- peel_outer_parens(s)
    if (!nzchar(s)) return(FALSE)
    chars <- strsplit(s, "", fixed = TRUE)[[1]]
    n <- length(chars); depth <- 0L
    arrows <- integer(0); seps <- integer(0); i <- 1L
    while (i <= n) {
      c <- chars[i]
      if (c == "(" || c == "{" || c == "[") depth <- depth + 1L
      else if (c == ")" || c == "}" || c == "]") depth <- depth - 1L
      else if (depth == 0L && c == "-" && i < n && chars[i + 1L] == ">") {
        arrows <- c(arrows, i); i <- i + 1L
      } else if (depth == 0L && (c == "&" || c == "|")) seps <- c(seps, i)
      i <- i + 1L
    }
    # Top-level union/intersection: every operand must return empty.
    if (length(seps) > 0L) {
      bounds <- c(0L, seps, n + 1L)
      for (k in seq_len(length(bounds) - 1L)) {
        if (!rec(substr(s, bounds[k] + 1L, bounds[k + 1L] - 1L))) return(FALSE)
      }
      return(TRUE)
    }
    if (length(arrows) == 0L) return(identical(trimws(s), "empty"))
    last <- arrows[length(arrows)]
    identical(trimws(peel_outer_parens(substr(s, last + 2L, n))), "empty")
  }
  rec(s0)
}

# Typed with an `empty` result. tyr computes it on the type itself
# (`degenerate`); older results only have the type string, and the parser
# above, which only understands native types.
is_empty_ret <- function(fdf) {
  if (nrow(fdf) == 0L) return(logical())
  typed <- fdf$status == "typed"
  deg <- as.logical(fdf$degenerate)
  legacy <- is.na(deg)
  deg[legacy] <- vapply(fdf$type_sig[legacy], returns_only_empty, logical(1), USE.NAMES = FALSE)
  typed & deg
}

# --- "argument typed any" detection ---
# A typed function with a parameter typed `any` in at least one of its arrows:
# inference learned nothing about that argument. tyr computes it on the type
# itself (`any_arg`, with the parameters in `any_args`: names on the R side,
# 1-based positions on the native side). Older results only have the type
# string, searched for an `any` parameter: `x: any` in an R signature (not
# `...`), `any` or a `tupleN` (N arguments of any type) in a native one. The
# search is approximate, and only used for a baseline that predates the field.
ANY_PARAM_RE <- paste0(
  "(^|[(,] ?)\\.?[A-Za-z_][A-Za-z0-9._]*\\??: any[,)]",  # R: (x: any, ...)
  "|(\\[|, )any(,|\\])",                                  # native: [c_int, any]
  "|\\btuple[0-9]+\\b")                                     # native: tuple2 -> ...
has_any_arg <- function(fdf) {
  if (nrow(fdf) == 0L) return(logical())
  typed <- fdf$status == "typed"
  flag <- as.logical(fdf$any_arg)
  legacy <- is.na(flag)
  flag[legacy] <- !is.na(fdf$type_sig[legacy]) &
    grepl(ANY_PARAM_RE, fdf$type_sig[legacy], perl = TRUE)
  typed & flag
}

# --- Status-change classification (vs baseline) ---
# Rank statuses so we can colour a transition as an improvement or regression.
# `fallback` (bound at its declared C signature after inference failed) ranks
# with the failures: inference did fail, and NativeSem-era results recorded
# the same functions as `untypeable`, so that transition is a relabelling, not
# progress. `skipped`/`unparseable` were never attempted, so they rank with
# absence.
status_rank <- function(s) {
  switch(s, "typed" = 2L, "fallback" = 1L, "timeout" = 1L, "untypeable" = 1L,
         "internal" = 1L, "skipped" = 0L, "unparseable" = 0L, 0L)
}

# Returns a list(kind, html) describing how `now` differs from `before`.
#   kind: "new" | "changed" | "unchanged"
# `before` is NA when the function was absent from the baseline.
change_info <- function(now, before) {
  if (is.na(before)) {
    return(list(kind = "new",
      html = ' <span class="badge badge-change-new" title="not present in the baseline run">new</span>'))
  }
  if (identical(now, before)) return(list(kind = "unchanged", html = ""))
  rn <- status_rank(now); rb <- status_rank(before)
  cls <- if (rn > rb) "badge-change-good" else if (rn < rb) "badge-change-bad" else "badge-change-neutral"
  list(kind = "changed",
    html = sprintf(' <span class="badge %s" title="status changed since the baseline run">%s &rarr; %s</span>',
                   cls, esc(before), esc(now)))
}

# Inline checker version (e.g. `fa6d98c0-dirty`). Renders nothing when the
# version file is missing (older results regenerated after the fact).
PROV_REPOS <- c(tyr = "PRL-PRG/tyr", rsem = "E-Sh4rk/Rsem",
                nativesem = "programLyrique/nativesem", rstt = "E-Sh4rk/rstt")
PROV_LABELS <- c(tyr = "tyr", rsem = "Rsem", nativesem = "NativeSem", rstt = "rstt")

# tyr: the four commits, each linked, and whether the submodules were the
# ones tyr pins. Otherwise the inline checker version (e.g.
# `fa6d98c0-dirty`), or nothing when the version file is missing (older
# results regenerated after the fact).
checker_version_html <- function(meta = checker_meta) {
  prov <- meta$prov
  if (!is.null(prov)) {
    parts <- vapply(names(PROV_REPOS), function(k) {
      sha <- prov[[k]]
      if (is.null(sha) || is.na(sha) || !nzchar(sha)) return("")
      sprintf('%s <a href="https://github.com/%s/commit/%s"><code>%s</code></a>',
              PROV_LABELS[[k]], PROV_REPOS[[k]], esc(sha), esc(substr(sha, 1L, 7L)))
    }, character(1))
    dirty <- if (!is.na(meta$version) && endsWith(meta$version, "-dirty"))
      ' <span class="badge badge-dirty" title="the tyr checkout had uncommitted changes">dirty</span>' else ""
    pinned <- if (isTRUE(as.logical(prov$pinned)))
      '<span class="badge badge-pinned" title="submodules at the commits tyr pins: a reproducible build">pinned</span>'
    else
      '<span class="badge badge-unpinned" title="submodules refreshed to their branch tips before building">unpinned</span>'
    return(sprintf(' &middot; %s %s%s', paste(parts[nzchar(parts)], collapse = " &middot; "), pinned, dirty))
  }
  if (is.null(meta$version) || is.na(meta$version)) return("")
  tip <- if (!is.na(meta$subject)) sprintf(' title="%s"', esc(meta$subject)) else ""
  sprintf(' &middot; checker <code%s>%s</code>', tip, esc(meta$version))
}

# Inline list of uncommitted changes; `git status --porcelain` codes are
# translated to readable labels. First `max_inline` entries render directly;
# any remainder lives inside an expandable <details>. Emitted as a <div> so
# the (block-level) <details> is valid HTML. Returns "" when clean.
porcelain_label <- function(code) {
  switch(code,
    "??" = "untracked",
    "!!" = "ignored",
    "M " = , " M" = , "MM" = "modified",
    "A " = , "AM" = "added",
    "D " = , " D" = "deleted",
    "R " = , "RM" = "renamed",
    "C " = "copied",
    "U " = , "UU" = "conflict",
    trimws(code)
  )
}

checker_status_html <- function(meta = checker_meta, max_inline = 8L) {
  lines <- meta$status
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0L) return("")

  fmt_one <- function(l) {
    code <- substr(l, 1L, 2L)
    path <- substr(l, 4L, nchar(l))
    label <- porcelain_label(code)
    cls <- paste0("dirty-", gsub("[^a-z]", "", tolower(label)))
    sprintf('<code class="%s"><span class="dirty-tag">%s</span> %s</code>',
            cls, esc(label), esc(path))
  }
  formatted <- vapply(lines, fmt_one, character(1), USE.NAMES = FALSE)
  total <- length(formatted)

  if (total <= max_inline) {
    return(sprintf('<div class="dirty-files">uncommitted (%d): %s</div>',
                   total, paste(formatted, collapse = " ")))
  }
  visible <- formatted[seq_len(max_inline)]
  hidden  <- formatted[(max_inline + 1L):total]
  sprintf(
    '<div class="dirty-files">uncommitted (%d): %s <details class="dirty-more"><summary>show %d more</summary><div class="dirty-rest">%s</div></details></div>',
    total,
    paste(visible, collapse = " "),
    length(hidden),
    paste(hidden, collapse = " ")
  )
}

progress_card <- function(label, before, after, good_dir = 1, fmt = "%d") {
  delta <- after - before
  sprintf(
    '<div class="stat-card progress"><div class="value">%s</div><div class="label">%s</div><div class="progress-line">%s &rarr; %s %s</div></div>',
    sprintf(fmt, after), esc(label), sprintf(fmt, before), sprintf(fmt, after),
    delta_html(delta, good_dir, fmt)
  )
}

# --- Source extraction (ctags) ---
# Uses ctags default (u-ctags) tab-separated output, parsed with regex. No
# JSON dependency. Format:
#   name<TAB>path<TAB>/^pattern$/;"<TAB>kind<TAB>line:N<TAB>...<TAB>end:N
ctags_available <- function() {
  bin <- Sys.which("ctags")
  nzchar(bin)
}
HAVE_CTAGS <- ctags_available()
if (!HAVE_CTAGS) {
  msg <- "ctags not in PATH; source snippets disabled."
  if (identical(Sys.getenv("CI"), "true")) stop(msg)
  message(msg)
}

# Cache: pkg -> data.frame(name, path, line, end)
ctags_cache <- new.env(parent = emptyenv())

extract_field <- function(parts, key) {
  # parts: character vector of trailing fields like "line:36", "end:40".
  hit <- grep(paste0("^", key, ":"), parts, value = TRUE)
  if (length(hit) == 0) return(NA_character_)
  sub(paste0("^", key, ":"), "", hit[1])
}

ctags_for_pkg <- function(pkg) {
  if (!HAVE_CTAGS) return(NULL)
  if (!is.null(ctags_cache[[pkg]])) return(ctags_cache[[pkg]])
  src <- file.path(sources_root, pkg, "src")
  if (!dir.exists(src)) {
    ctags_cache[[pkg]] <- data.frame()
    return(ctags_cache[[pkg]])
  }
  src_abs <- normalizePath(src, mustWork = FALSE)
  out <- tryCatch(
    suppressWarnings(system2("ctags",
      c("--languages=C,C++",
        "--kinds-C=f", "--kinds-C++=f", "--fields=+ne",
        "-R", "-f", "-", src_abs),
      stdout = TRUE, stderr = FALSE)),
    error = function(e) character()
  )
  if (length(out) == 0) {
    ctags_cache[[pkg]] <- data.frame()
    return(ctags_cache[[pkg]])
  }
  # Drop any leading non-tag lines (warnings ought to go to stderr but be safe).
  out <- out[!grepl("^!_TAG", out) & nzchar(out)]
  fields <- strsplit(out, "\t", fixed = TRUE)
  ok     <- vapply(fields, function(f) length(f) >= 4L, logical(1))
  fields <- fields[ok]
  if (length(fields) == 0) {
    ctags_cache[[pkg]] <- data.frame()
    return(ctags_cache[[pkg]])
  }
  name  <- vapply(fields, `[`, character(1), 1L)
  path  <- vapply(fields, `[`, character(1), 2L)
  trail <- lapply(fields, function(f) f[5:length(f)])
  line  <- as.integer(vapply(trail, extract_field, character(1), "line"))
  endL  <- as.integer(vapply(trail, extract_field, character(1), "end"))
  df <- data.frame(name = name, path = path, line = line, end = endL, stringsAsFactors = FALSE)
  df <- df[!is.na(df$name) & !is.na(df$line), , drop = FALSE]
  # Keep first definition for each name (static helpers across files).
  df <- df[!duplicated(df$name), , drop = FALSE]
  ctags_cache[[pkg]] <- df
  df
}

# Returns NULL when no snippet is available; otherwise list(file, snippet).
source_snippet <- function(pkg, name, max_lines = 200) {
  tags <- ctags_for_pkg(pkg)
  if (is.null(tags) || nrow(tags) == 0) return(NULL)
  hit <- tags[tags$name == name, , drop = FALSE]
  if (nrow(hit) == 0) return(NULL)
  fp <- hit$path[1]
  if (!file.exists(fp)) return(NULL)
  lines <- tryCatch(readLines(fp, warn = FALSE), error = function(e) character())
  if (length(lines) == 0) return(NULL)
  start_l <- hit$line[1]
  end_l   <- hit$end[1]
  if (is.na(end_l) || end_l < start_l) {
    cap_l <- min(start_l + max_lines, length(lines))
    found_close <- FALSE
    for (i in seq(start_l, cap_l)) {
      if (grepl("^\\}", lines[i])) {
        end_l <- i; found_close <- TRUE; break
      }
    }
    if (!found_close) end_l <- cap_l
  }
  end_l <- min(end_l, length(lines))
  lang <- if (grepl("\\.(cpp|cc|cxx|hpp|hxx)$", fp, ignore.case = TRUE)) "cpp" else "c"
  list(file = fp, line = start_l, lang = lang,
       snippet = paste(lines[start_l:end_l], collapse = "\n"))
}

# --- Entry-point name + calling-convention extraction ---
# Returns a data.frame with one row per (name, convention) pair. The same name
# may appear under multiple conventions in pathological cases; the renderer
# de-dupes when emitting badges.
parse_ep_table <- function(out_path) {
  empty <- data.frame(name = character(), convention = character(), stringsAsFactors = FALSE)
  if (!file.exists(out_path)) return(empty)
  lines <- readLines(out_path, warn = FALSE)
  ep_header_idx <- grep("^Entry points for \\.", lines)
  if (length(ep_header_idx) == 0L) return(empty)
  names_acc <- character()
  conv_acc <- character()
  for (hi in ep_header_idx) {
    conv <- sub("^Entry points for (\\.[A-Za-z]+) convention:$", "\\1", lines[hi])
    j <- hi + 1L
    while (j <= length(lines) && grepl("^\\s+\\S", lines[j])) {
      names_acc <- c(names_acc, trimws(lines[j]))
      conv_acc <- c(conv_acc, conv)
      j <- j + 1L
    }
  }
  unique(data.frame(name = names_acc, convention = conv_acc, stringsAsFactors = FALSE))
}

# Convention(s) for a given function name, ordered to match R's calling-
# convention listing. Returns character(0) when the name is not an entry point.
ep_conv_for <- function(ep_tbl, name) {
  if (nrow(ep_tbl) == 0L) return(character())
  hits <- ep_tbl$convention[ep_tbl$name == name]
  if (length(hits) == 0L) return(character())
  conv_order <- c(".Call", ".C", ".Fortran", ".External")
  hits <- unique(hits)
  hits[order(match(hits, conv_order), hits)]
}

# --- Common HTML head/style ---
common_style <- function() {
  paste0(
    '<style>',
    ':root { --bg: #fafafa; --card: #fff; --border: #e0e0e0; --text: #1a1a1a; --muted: #666; --accent: #2266cc; --good: #166534; --bad: #991b1b; --good-bg: #dcfce7; --bad-bg: #fee2e2; }',
    '* { box-sizing: border-box; margin: 0; padding: 0; }',
    'body { font-family: "Inter", system-ui, -apple-system, sans-serif; background: var(--bg); color: var(--text); line-height: 1.5; padding: 2rem 1rem; max-width: 1400px; margin: 0 auto; }',
    'h1 { font-size: 2rem; margin-bottom: .25rem; }',
    'h1 .r { color: var(--accent); }',
    'h1 a { color: inherit; text-decoration: none; }',
    'h1 .tyr-logo img { height: 1.4em; vertical-align: -0.3em; margin-right: .6rem; }',
    '.subtitle { color: var(--muted); margin-bottom: 2rem; }',
    '.subtitle:has(+ .dirty-files) { margin-bottom: .25rem; }',
    '.subtitle code { font-family: "JetBrains Mono", monospace; font-size: .85rem; background: #f0f0f0; padding: .1em .35em; border-radius: 3px; color: var(--text); }',
    '.dirty-files { color: var(--muted); font-size: .8rem; margin-bottom: 2rem; line-height: 1.7; }',
    '.dirty-files code { font-family: "JetBrains Mono", monospace; font-size: .75rem; padding: .1em .4em; border-radius: 3px; margin-right: .15rem; white-space: nowrap; }',
    '.dirty-files .dirty-tag { font-weight: 600; margin-right: .35em; opacity: .8; }',
    '.dirty-files .dirty-untracked { background: #fef3c7; color: #92400e; }',
    '.dirty-files .dirty-modified  { background: #dbeafe; color: #1e40af; }',
    '.dirty-files .dirty-added     { background: #dcfce7; color: #166534; }',
    '.dirty-files .dirty-deleted   { background: #fee2e2; color: #991b1b; }',
    '.dirty-files .dirty-renamed   { background: #ede9fe; color: #5b21b6; }',
    '.dirty-files details { display: inline; }',
    '.dirty-files details summary { display: inline; cursor: pointer; color: var(--accent); list-style: none; user-select: none; }',
    '.dirty-files details summary::-webkit-details-marker { display: none; }',
    '.dirty-files details summary::before { content: "▸ "; }',
    '.dirty-files details[open] summary::before { content: "▾ "; }',
    '.dirty-files details summary:hover { text-decoration: underline; }',
    '.dirty-files .dirty-rest { margin-top: .35rem; padding-left: 1rem; }',
    '.stats { display: grid; grid-template-columns: repeat(auto-fit, minmax(180px, 1fr)); gap: 1rem; margin-bottom: 2rem; }',
    '.stat-card { background: var(--card); border: 1px solid var(--border); border-radius: 8px; padding: 1rem 1.25rem; }',
    '.stat-card .value { font-size: 1.75rem; font-weight: 700; }',
    '.stat-card .label { color: var(--muted); font-size: .85rem; }',
    '.stat-card .label a { color: var(--accent); text-decoration: none; }',
    '.stat-card.progress .progress-line { font-size: .85rem; color: var(--muted); margin-top: .25rem; font-family: "JetBrains Mono", monospace; }',
    'h2 { font-size: 1.25rem; margin: 2rem 0 1rem; }',
    'h2 small { font-weight: 400; color: var(--muted); font-size: .85rem; margin-left: .5rem; }',
    'table { width: 100%; border-collapse: collapse; background: var(--card); border: 1px solid var(--border); border-radius: 8px; overflow: hidden; }',
    'th, td { text-align: left; padding: .6rem .8rem; border-bottom: 1px solid var(--border); vertical-align: top; }',
    'th { background: #f5f5f5; font-size: .85rem; font-weight: 600; text-transform: uppercase; letter-spacing: .03em; color: var(--muted); }',
    'tr:last-child td { border-bottom: none; }',
    'td.pkg { font-weight: 600; font-family: "JetBrains Mono", "Fira Code", monospace; }',
    'td.pkg a { color: var(--accent); text-decoration: none; }',
    'td.pkg a:hover { text-decoration: underline; }',
    'td.num { text-align: right; font-family: "JetBrains Mono", monospace; }',
    '.bar-bg { background: #eee; border-radius: 4px; height: 22px; position: relative; overflow: hidden; min-width: 120px; }',
    '.bar-fill { height: 100%; border-radius: 4px; transition: width .3s; }',
    '.bar-label { position: absolute; top: 0; left: 8px; line-height: 22px; font-size: .8rem; font-weight: 600; color: #333; white-space: nowrap; }',
    '.na { color: var(--muted); font-size: .85rem; font-style: italic; }',
    '.badge { display: inline-block; font-size: .75rem; font-weight: 600; padding: .15em .5em; border-radius: 4px; }',
    '.badge-ok { background: var(--good-bg); color: var(--good); }',
    '.badge-typed { background: var(--good-bg); color: var(--good); }',
    '.badge-untypeable { background: var(--bad-bg); color: var(--bad); }',
    '.badge-timeout { background: #fef3c7; color: #92400e; }',
    '.badge-crash { background: var(--bad-bg); color: var(--bad); }',
    '.badge-entry { background: #e0e7ff; color: #3730a3; }',
    '.badge-conv { background: #ccfbf1; color: #115e59; font-family: "JetBrains Mono", monospace; }',
    '.badge-empty { background: #fde68a; color: #92400e; }',
    '.badge-any { background: #fef3c7; color: #92400e; }',
    '.badge-llm-typed { background: #dbeafe; color: #1e40af; }',
    'td.llm { white-space: nowrap; }',
    '.llm-cost { color: #6b7280; font-size: 0.85em; }',
    '.badge-llm-other { background: #e5e7eb; color: #374151; }',
    '.llm-detail .llm-meta { color: #6b7280; font-size: 0.85em; }',
    '.badge-change-new { background: #e0e7ff; color: #3730a3; }',
    '.badge-change-good { background: var(--good-bg); color: var(--good); font-family: "JetBrains Mono", monospace; }',
    '.badge-change-bad  { background: var(--bad-bg);  color: var(--bad); font-family: "JetBrains Mono", monospace; }',
    '.badge-change-neutral { background: #f0f0f0; color: var(--muted); font-family: "JetBrains Mono", monospace; }',
    '.filters { display: flex; gap: 1rem; align-items: center; flex-wrap: wrap; padding: .75rem 1rem; background: #fff; border: 1px solid var(--border); border-radius: 8px; margin-bottom: 1rem; position: sticky; top: 0; z-index: 10; }',
    '.filters label { font-size: .9rem; user-select: none; }',
    '.filters input[type="search"] { padding: .25rem .5rem; border: 1px solid var(--border); border-radius: 4px; font: inherit; min-width: 12rem; }',
    '.filters .count { margin-left: auto; color: var(--muted); font-family: "JetBrains Mono", monospace; font-size: .85rem; }',
    '.delta { font-family: "JetBrains Mono", monospace; font-weight: 600; padding: .1em .4em; border-radius: 4px; font-size: .85rem; }',
    '.delta-good { background: var(--good-bg); color: var(--good); }',
    '.delta-bad  { background: var(--bad-bg);  color: var(--bad); }',
    '.delta-zero { color: var(--muted); }',
    '.delta-na   { color: var(--muted); }',
    '.crash-msg { font-family: monospace; font-size: .85rem; color: var(--bad); }',
    '.phase-legend { color: var(--muted); font-size: .85rem; margin: .5rem 0 1rem; max-width: 60rem; }',
    '.total-row td { background: #fffbeb; font-weight: 700; font-size: 1.05rem; border-bottom: 2px solid #fcd34d; }',
    '.total-row td:first-child { color: #92400e; text-transform: uppercase; letter-spacing: .03em; font-size: .9rem; }',
    '.phase-legend code { font-family: "JetBrains Mono", monospace; font-size: .8rem; background: #f0f0f0; padding: .05em .3em; border-radius: 3px; }',
    '.error-row td:first-child { font-family: monospace; font-size: .9rem; }',
    '.ep-breakdown { font-size: .85rem; color: var(--muted); }',
    '.ep-breakdown code { font-family: "JetBrains Mono", monospace; font-size: .8rem; }',
    '.func-list { background: var(--card); border: 1px solid var(--border); border-radius: 8px; padding: 1rem; margin-bottom: 1rem; }',
    '.func-list h3 { font-family: "JetBrains Mono", monospace; font-size: 1rem; margin-bottom: .25rem; }',
    '.func-list { scroll-margin-top: 6rem; }',
    '.func-list:target { outline: 2px solid var(--accent); outline-offset: 2px; }',
    '.func-list h3 a.fn-name { color: inherit; text-decoration: none; }',
    '.func-list h3 a.fn-name:hover { text-decoration: underline; }',
    '.func-list h3 a.fn-copy { color: var(--muted); text-decoration: none; margin-left: .3rem; opacity: .35; }',
    '.func-list h3:hover a.fn-copy, .func-list h3 a.fn-copy:focus { opacity: 1; }',
    '.func-list h3 a.fn-copy:hover { color: var(--accent); }',
    '.func-list h3 a.fn-copy.copied::after { content: " copied"; font-size: .75rem; color: var(--good); }',
    '.type-sig { font-family: "JetBrains Mono", monospace; font-size: .85rem; color: var(--text); white-space: pre-wrap; word-break: break-word; }',
    '.type-sig .ovl { background: #dbeafe; border-radius: 3px; padding: 0 .15rem; box-decoration-break: clone; -webkit-box-decoration-break: clone; }',
    '.type-sig .ovl-alt { background: #fef3c7; }',
    '.type-sig .ovl-err { opacity: .6; }',
    '.type-sig .ovl-and { color: var(--accent); margin: 0 .3rem; }',
    '.type-sig .ovl-quant, .type-sig .ovl-close { color: var(--muted); }',
    '.type-sig .ty-arrow { color: #b45309; font-weight: 800; margin: 0 .1rem; }',
    '.type-sig .ty-ret { font-weight: 600; }',
    '.timing { font-family: "JetBrains Mono", monospace; font-size: .8rem; color: var(--muted); margin-top: .25rem; }',
    '.error-line { font-family: "JetBrains Mono", monospace; font-size: .85rem; color: var(--bad); white-space: pre-wrap; }',
    '.error-detail pre { font-family: "JetBrains Mono", monospace; font-size: .8rem; background: #f8f8f8; padding: .5rem; border-radius: 4px; overflow-x: auto; white-space: pre-wrap; }',
    'details { margin-top: .5rem; }',
    'details summary { cursor: pointer; color: var(--accent); font-size: .85rem; user-select: none; }',
    'details summary:hover { text-decoration: underline; }',
    'details pre.source { font-family: "JetBrains Mono", monospace; font-size: .8rem; background: #f8f8f8; padding: .5rem; border-radius: 4px; overflow-x: auto; line-height: 1.4; margin-top: .25rem; max-height: 600px; overflow-y: auto; }',
    'details pre.source code[class*="language-"] { font-family: inherit; font-size: inherit; line-height: inherit; background: transparent; text-shadow: none; }',
    # The lines an error points at: bands painted on the <pre> (Prism rewrites
    # the <code>), one line-height (1.4em) tall, below the .5rem padding;
    # `local` makes them scroll with the code.
    'details pre.source.has-err { background-repeat: no-repeat; background-attachment: local; }',
    "details pre.source .token.operator { background: none; }",  # Prism's theme paints them white, over the bands
    '.err-goto { color: inherit; text-decoration: underline dotted; cursor: pointer; }',
    'details .source-meta { color: var(--muted); font-size: .75rem; margin-top: .25rem; }',
    '.back-link { display: inline-block; margin-bottom: 1rem; color: var(--accent); text-decoration: none; font-size: .9rem; }',
    '.back-link:hover { text-decoration: underline; }',
    'footer { margin-top: 3rem; text-align: center; color: var(--muted); font-size: .8rem; }',
    '.badge-fallback { background: #e0f2fe; color: #075985; }',
    '.badge-pinned { background: var(--good-bg); color: var(--good); }',
    '.badge-unpinned { background: #fef3c7; color: #92400e; }',
    '.badge-dirty { background: var(--bad-bg); color: var(--bad); }',
    '.subtitle a { color: inherit; }',
    '.howto { background: var(--card); border: 1px solid var(--border); border-radius: 8px; padding: .5rem 1rem; margin: -1rem 0 2rem; font-size: .9rem; }',
    '.howto p { margin: .5rem 0; max-width: 60rem; }',
    '.howto code { font-family: "JetBrains Mono", monospace; font-size: .8rem; background: #f0f0f0; padding: .05em .3em; border-radius: 3px; }',
    '.stats.secondary { grid-template-columns: repeat(auto-fit, minmax(150px, 1fr)); margin-top: -1rem; }',
    '.stats.secondary .stat-card { background: transparent; padding: .5rem .9rem; }',
    '.stats.secondary .value { font-size: 1.1rem; color: var(--muted); }',
    '.funnel { display: grid; grid-template-columns: 1fr .8fr 1fr; gap: 1rem; margin-bottom: 2rem; }',
    '.funnel.single { grid-template-columns: 1fr; }',
    '.fpanel { background: var(--card); border: 1px solid var(--border); border-radius: 8px; padding: 1rem; }',
    '.fpanel h3 { font-size: .85rem; text-transform: uppercase; letter-spacing: .03em; color: var(--muted); margin-bottom: .5rem; }',
    '.fstage { margin-bottom: .6rem; }',
    '.flabel { font-size: .85rem; margin-bottom: .15rem; }',
    '.fnote { font-size: .78rem; color: var(--muted); margin-top: .15rem; }',
    '@media (max-width: 800px) { .funnel { grid-template-columns: 1fr; } table { display: block; overflow-x: auto; } }',
    'th.grp { text-align: center; border-left: 1px solid var(--border); }',
    'colgroup.grp-start, td.grp-start, th.grp-start { border-left: 1px solid var(--border); }',
    '.chip { display: inline-block; font-size: .7rem; font-weight: 600; padding: .05em .4em; border-radius: 4px; background: #fef3c7; color: #92400e; margin-top: .2rem; }',
    '.delta-gap { font-family: "JetBrains Mono", monospace; font-weight: 600; padding: .1em .4em; border-radius: 4px; font-size: .85rem; background: #ede9fe; color: #5b21b6; }',
    'td .delta { display: inline-block; margin-top: .2rem; }',
    'h3.sub { font-size: 1rem; margin: 1.25rem 0 .5rem; }',
    if (HAVE_FUZZ) paste0(
      '.badge-unsound { background: var(--bad-bg); color: var(--bad); }',
      '.badge-accepts { background: #ede9fe; color: #5b21b6; }',
      '.badge-fuzz-ok { background: var(--good-bg); color: var(--good); }',
      '.badge-fuzz-none { background: #f0f0f0; color: var(--muted); }',
      '.fz-table td, .fz-table th { font-size: .8rem; padding: .35rem .6rem; }',
      '.fz-table td.code, .fz-table td.name { font-family: "JetBrains Mono", monospace; word-break: break-word; }',
      '.fz-table td.ty { font-family: "JetBrains Mono", monospace; font-size: .75rem; color: var(--muted); word-break: break-word; max-width: 28rem; }',
      '.fz-table td.name a { color: var(--accent); text-decoration: none; }',
      'details.fuzz { border-top: 1px dashed var(--border); padding-top: .4rem; }',
      'details.fuzz h4 { font-size: .8rem; margin: .6rem 0 .3rem; color: var(--muted); text-transform: uppercase; letter-spacing: .03em; }',
      'details.fuzz .fz-table { margin-bottom: .4rem; }',
      '.fz-more { font-size: .8rem; color: var(--muted); }',
      'td.num { white-space: nowrap; }') else '',
    '.leaders td.name { font-family: "JetBrains Mono", monospace; }',
    '.leaders td.pkgs a { color: var(--accent); text-decoration: none; margin-right: .4rem; }',
    '.file-head { font-family: "JetBrains Mono", monospace; font-size: .9rem; font-weight: 600; color: var(--muted); margin: 1.25rem 0 .5rem; }',
    '.unbound-line { font-family: "JetBrains Mono", monospace; font-size: .8rem; color: var(--muted); }',
    '.filters fieldset { border: none; display: flex; gap: .6rem; align-items: center; }',
    '.filters legend { float: left; font-size: .8rem; color: var(--muted); margin-right: .3rem; }',
    '.filter-chip { font-size: .85rem; background: #e0e7ff; color: #3730a3; padding: .1em .5em; border-radius: 4px; }',
    '.filter-chip button { border: none; background: none; cursor: pointer; color: inherit; font: inherit; }',
    'body:not(.mode-gradual) .st-gradual, body.mode-gradual .st-strict { display: none; }',
    '</style>'
  )
}

# --- tyr presentation helpers ---

tot <- function(x) sum(x, na.rm = TRUE)

stat_card <- function(value, label, sub = "") {
  sprintf('<div class="stat-card"><div class="value">%s</div><div class="label">%s</div>%s</div>',
          value, label, if (nzchar(sub)) sprintf('<div class="ep-breakdown">%s</div>', sub) else "")
}

pct_str <- function(num, den) if (is.na(den) || den == 0) "&mdash;" else sprintf("%.1f%%", 100 * num / den)

# Baseline change of a count, or "" without a baseline that has the column.
card_delta <- function(now, before, good_dir = 1) {
  if (is.null(before) || is.na(before)) return("")
  paste0(" ", delta_html(as.integer(now - before), good_dir))
}

# A summary card for a type smell ([smell] picks the definitions): how many
# typed definitions have it on each side (R in strict mode), with the change
# from the baseline, and a link to its section ([anchor]).
smell_card <- function(smell, label, anchor) {
  count <- function(fdf, side) {
    fdf <- fdf[fdf$side == side & fdf$mode == "strict" & !fdf$anonymous, , drop = FALSE]
    as.integer(sum(smell(fdf), na.rm = TRUE))
  }
  sides <- c(if (HAVE_NATIVE) "native", if (HAVE_R) "r")
  now <- vapply(sides, function(sd) count(functions_df, sd), integer(1))
  before <- if (is.null(b_functions_df)) NA else
    sum(vapply(sides, function(sd) count(b_functions_df, sd), integer(1)))
  sub <- if (length(sides) < 2L) "typed definitions" else
    sprintf("native %d &middot; R %d (strict)", now[["native"]], now[["r"]])
  # The section is left out when neither run has any.
  linked <- if (sum(now) > 0L || isTRUE(before > 0L))
    sprintf('<a href="#%s">%s</a>', anchor, label) else label
  stat_card(sum(now), linked, paste0(sub, card_delta(sum(now), before, -1)))
}

# One stage of the native -> R funnel: a bar scaled to the panel's own
# denominator. Stages may exceed it (a fallback signature can be bound without
# being typed), so the bar is clamped while the label keeps the real count.
funnel_stage <- function(label, n, of, note = "") {
  pct <- if (is.na(of) || of == 0) 0 else 100 * n / of
  w <- min(100, pct)
  sprintf('<div class="fstage"><div class="flabel">%s</div><div class="bar-bg"><div class="bar-fill" style="width:%.1f%%;background:hsl(%d,70%%,45%%)"></div><span class="bar-label">%d / %d (%.1f%%)</span></div>%s</div>',
          label, w, round(w * 1.2), as.integer(n), as.integer(of), pct,
          if (nzchar(note)) sprintf('<div class="fnote">%s</div>', note) else "")
}

funnel_panel <- function(title, stages) {
  sprintf('<div class="fpanel"><h3>%s</h3>%s</div>', title, paste(stages, collapse = ""))
}

# Why a package with C code has no entry point. A call site in an R file that
# did not parse is invisible to tyr, so say so rather than claim there is
# none.
no_ep_sentence <- function(unparsed) {
  calls <- '<code>.Call</code>/<code>.C</code>/<code>.Fortran</code>/<code>.External</code>'
  if (isTRUE(unparsed > 0))
    sprintf('No %s site found in the R code that parsed (%d R file%s did not), so no entry point.',
            calls, as.integer(unparsed), if (unparsed == 1) "" else "s")
  else sprintf('No %s site in the R code, so no entry point.', calls)
}

# Two panels sharing a hinge rather than one shrinking bar: C functions and R
# definitions are not comparable quantities. `f` holds the counts, for one
# package or summed over all of them.
funnel_html <- function(f) {
  r_panel <- funnel_panel("R definitions", c(
    funnel_stage("named top-level definitions", f$r_defs, f$r_defs),
    funnel_stage("not blocked by an unbound native symbol", f$r_defs - f$unbound_native, f$r_defs,
      if (f$unbound_native > 0) sprintf(
        '%d definitions report <code>unbound variable</code> on a native symbol tyr could not bind &mdash; the native panel&rsquo;s loss, arriving here.',
        as.integer(f$unbound_native)) else ""),
    funnel_stage("typed, gradual", f$rg_typed, f$r_defs),
    funnel_stage("typed, strict", f$r_typed, f$r_defs,
      if (f$prelude > 0) sprintf('%d of the strict failures are a name missing from the prelude.',
                                 as.integer(f$prelude)) else "")))
  if (!isTRUE(f$has_c))
    return(sprintf('<div class="funnel single">%s</div>', r_panel))
  # With no entry point to start from, tyr types every C function instead.
  native <- if (f$fn == 0)
    sprintf('<div class="fpanel"><h3>Native functions</h3><p class="na">No C function analysed.</p></div>')
  else funnel_panel("Native functions", c(
    funnel_stage(if (f$ep == 0) "C functions (no entry point, so all of them)"
                 else "C functions reachable from an entry point", f$fn, f$fn),
    funnel_stage("typed", f$typed, f$fn,
      if (isTRUE(f$fallback > 0)) sprintf('%d more bound at their declared C signature after inference failed.',
                                          as.integer(f$fallback)) else "")))
  hinge <- if (f$ep == 0)
    sprintf('<div class="fpanel"><h3>Native &rarr; R</h3><p class="na">%s</p></div>', no_ep_sentence(f$unparsed))
  else funnel_panel("Native &rarr; R", c(
    funnel_stage("entry points", f$ep, f$ep),
    funnel_stage("defined in <code>src/</code>", f$ep_reached, f$ep),
    funnel_stage("typed", f$ep_typed, f$ep),
    funnel_stage("bound in R", f$ep_linked, f$ep)))
  sprintf('<div class="funnel">%s%s%s</div>', native, hinge, r_panel)
}

funnel_counts <- function(idx) {
  list(
    has_c = any(nat$n_c_files[idx] > 0, na.rm = TRUE) || any(nat$n[idx] > 0, na.rm = TRUE),
    fn = tot(nat$n[idx]), typed = tot(nat$typed[idx]), fallback = tot(nat$from_c_sig[idx]),
    ep = tot(nat$ep[idx]), ep_reached = tot(nat$ep_reached[idx]),
    ep_typed = tot(nat$ep_typed[idx]), ep_linked = tot(nat$ep_linked[idx]),
    r_defs = tot(rs$n[idx]), unbound_native = tot(rs$unbound_native[idx]),
    rg_typed = tot(rs$g_typed[idx]), r_typed = tot(rs$typed[idx]),
    prelude = tot(rs$unbound_prelude[idx]), unparsed = tot(rs$files_unparsed[idx]))
}

# Run status of a package across its two modes.
run_status_html <- function(i) {
  bad <- c(strict = getcol(summary_df, "crashed", 0L)[i] %in% 1,
           gradual = getcol(summary_df, "rg_crashed", 0L)[i] %in% 1)
  trunc <- c(strict = getcol(summary_df, "truncated", 0L)[i] %in% 1,
             gradual = getcol(summary_df, "rg_truncated", 0L)[i] %in% 1)
  if (any(bad)) return(sprintf('<span class="badge badge-crash">crashed (%s)</span>',
                               paste(names(bad)[bad], collapse = ", ")))
  if (any(trunc)) return(sprintf('<span class="badge badge-timeout" title="no summary record: the report is incomplete">truncated (%s)</span>',
                                 paste(names(trunc)[trunc], collapse = ", ")))
  '<span class="badge badge-ok">OK</span>'
}

# --- Fuzzing helpers ---
# Verdicts per direction, in the order they are shown (see parse_output.R).
FUZZ_IN  <- c("ok", "unsound", "unknown", "error_pkg", "error_type",
              "timeout", "crash", "invalid", "not_run")
FUZZ_OUT <- c("rejected", "accepted", "not_forced", "timeout", "crash", "invalid", "not_run")

# The card a fuzzed definition belongs to on its package page: an R
# definition's own, and for an entry point (fuzzed under its R name) the card
# of the C function it is bound to.
if (HAVE_FUZZ) {
  link_sym <- if (is.null(links_df)) rep(NA_character_, nrow(fuzz_df)) else
    links_df$symbol[match(paste(fuzz_df$package, fuzz_df$def, sep = SEP),
                          paste(links_df$package, links_df$r_name, sep = SEP))]
  fuzz_df$card <- ifelse(fuzz_df$kind == "native" & !is.na(link_sym), link_sym, fuzz_df$def)
  fuzz_df$effects <- ifelse(is.na(fuzz_df$effects), "", fuzz_df$effects)
}

fuzz_link <- function(pkg, card, text, prefix = "")
  sprintf('<a href="%spkg/%s.html#fuzz=%s">%s</a>', prefix, esc(pkg),
          esc(utils::URLencode(card, reserved = TRUE)), text)

# A sample's call as R source: the harness's argument list, under the
# definition's name.
fuzz_call <- function(def, args) sprintf("%s(%s)", def, sub("^list\\((.*)\\)$", "\\1", args))

# "6 ok, 2 unsound" over the verdicts of one direction with a non-zero count.
fuzz_counts_str <- function(fr, dir, verdicts) {
  n <- vapply(verdicts, function(v) sum(getcol(fr, paste0(dir, "_", v), 0L), na.rm = TRUE), numeric(1))
  if (all(n == 0)) return("none")
  paste(sprintf("%d %s", as.integer(n[n > 0]), gsub("_", " ", verdicts[n > 0])), collapse = ", ")
}

# The worst finding among the fuzz rows of one card.
fuzz_state <- function(fr) {
  s <- function(col) sum(fr[[col]], na.rm = TRUE)
  if (s("in_unsound") > 0) "unsound"
  else if (s("out_accepted") > 0) "accepts"
  else if (s("in_crash") + s("out_crash") > 0) "crash"
  else if (s("n_in") == 0) "untested"
  else "ok"
}

fuzz_badge <- function(fr) {
  s <- function(col) as.integer(sum(fr[[col]], na.rm = TRUE))
  switch(fuzz_state(fr),
    unsound  = sprintf(' <span class="badge badge-unsound" title="%d of %d calls inside its inferred domain returned a value outside the predicted type">unsound</span>',
                       s("in_unsound"), s("n_in")),
    accepts  = sprintf(' <span class="badge badge-accepts" title="returned on %d of %d calls just outside its inferred domain: the domain could be larger">accepts outside</span>',
                       s("out_accepted"), s("n_out")),
    crash    = ' <span class="badge badge-crash" title="a call crashed R">fuzz crash</span>',
    untested = ' <span class="badge badge-fuzz-none" title="no call could be drawn inside its inferred domain">no call in domain</span>',
    ok       = sprintf(' <span class="badge badge-fuzz-ok" title="%d calls inside its domain, none unsound; %d outside, none accepted">fuzz ok</span>',
                       s("n_in"), s("n_out")))
}

fuzz_table <- function(head, rows) if (length(rows) == 0L) "" else
  sprintf('<table class="fz-table"><thead><tr>%s</tr></thead><tbody>%s</tbody></table>',
          paste(sprintf("<th>%s</th>", head), collapse = ""), paste(rows, collapse = ""))

# The fuzzing of one definition, on its card: verdicts, then the calls that
# matter. `fr` is its fuzz.csv row, `s` its rows of fuzz_samples.csv.
fuzz_details <- function(fr, s, show_name = FALSE, show_type = TRUE, max_rows = 6L) {
  more <- function(n) if (n > max_rows) sprintf('<div class="fz-more">and %d more</div>', n - max_rows) else ""
  call <- function(x) sprintf('<td class="code">%s</td>', esc(fuzz_call(fr$def, x$args)))
  ty <- function(t) sprintf('<td class="ty">%s</td>', if (is.na(t)) "&mdash;" else esc(t))
  rows_of <- function(x, f) vapply(seq_len(min(nrow(x), max_rows)), function(i) f(x[i, ]), character(1))
  unsound <- s[s$dir == "in" & s$verdict == "unsound", , drop = FALSE]
  failed  <- s[s$dir == "in" & !(s$verdict %in% c("ok", "unsound")), , drop = FALSE]
  accepted <- s[s$dir == "out" & s$verdict == "accepted", , drop = FALSE]
  accepted <- accepted[order(accepted$param, accepted$op), , drop = FALSE]
  err <- function(x) {
    m <- x$error_message
    where <- paste(c(if (!is.na(getcol(x, "error_ns")[1])) x$error_ns, if (!is.na(getcol(x, "error_fun")[1])) x$error_fun), collapse = "::")
    sprintf('<td>%s</td>', esc(paste0(if (nzchar(where)) paste0(where, ": ") else "", if (is.na(m)) "" else m)))
  }
  body <- c(
    if (show_type) sprintf('<div class="unbound-line">type drawn from: <code>%s</code></div>', esc(strip_closure_attrs_q(fr$type))),
    if (nrow(unsound) > 0) c('<h4>Counterexamples</h4>',
      fuzz_table(c("call", "predicted", "returned"),
        rows_of(unsound, function(x) sprintf('<tr>%s%s%s</tr>', call(x), ty(x$expected), ty(x$result)))),
      more(nrow(unsound))),
    if (nrow(accepted) > 0) {
      by_param <- table(ifelse(is.na(accepted$param), "(argument list)", accepted$param))
      c(sprintf('<h4>Accepted outside the domain <small>%s</small></h4>',
          esc(paste(sprintf("%s: %d", names(by_param), as.integer(by_param)), collapse = ", "))),
        fuzz_table(c("parameter", "change", "call", "returned"),
          rows_of(accepted, function(x) sprintf('<tr><td class="code">%s</td><td class="code">%s</td>%s%s</tr>',
            esc(if (is.na(x$param)) "" else x$param), esc(x$op), call(x), ty(x$result)))),
        more(nrow(accepted)))
    },
    if (nrow(failed) > 0) c('<h4>Other calls inside the domain</h4>',
      fuzz_table(c("call", "verdict", "error"),
        rows_of(failed, function(x) sprintf('<tr>%s<td>%s</td>%s</tr>', call(x), esc(x$verdict), err(x)))),
      more(nrow(failed))),
    if (nzchar(fr$effects)) sprintf('<h4>Side effects</h4><div class="unbound-line">%s</div>',
      esc(gsub(";", ", ", fr$effects, fixed = TRUE))))
  sprintf('<details class="fuzz"%s><summary>fuzzing%s: %d inside (%s) &middot; %d outside (%s)</summary>%s</details>',
    if (fuzz_state(fr) == "unsound") " open" else "",
    if (show_name) sprintf(' as <code>%s</code>', esc(fr$def)) else "",
    as.integer(fr$n_in), fuzz_counts_str(fr, "in", FUZZ_IN),
    as.integer(fr$n_out), fuzz_counts_str(fr, "out", FUZZ_OUT),
    paste(body, collapse = ""))
}

# The R definitions of the strict run, the side every R-specific section
# below reads.
r_strict <- functions_df[functions_df$side == "r" & functions_df$mode == "strict", , drop = FALSE]

# --- Build INDEX page ---
html <- character()
h <- function(...) html <<- c(html, paste0(...))

h('<!DOCTYPE html>')
h('<html lang="en"><head><meta charset="utf-8">')
h('<meta name="viewport" content="width=device-width, initial-scale=1">')
h('<title>R we type yet?</title>')
h(common_style())
h('</head><body>')

h(sprintf('<h1>%s<span class="r">R</span> we type yet?</h1>', tyr_logo()))
h(sprintf('<p class="subtitle">%s for %d R packages &mdash; generated %s%s</p>',
  if (HAVE_R) 'tyr results (Rsem on the R code, NativeSem on the C code)' else 'Type-checking results',
  n_packages, format(Sys.time(), "%Y-%m-%d %H:%M"),
  paste0(run_html(checker_meta), checker_version_html())))
# The previous dashboard, deployed next to this one by CI (DASHBOARD_PREV_URL,
# e.g. prev/index.html). It is the baseline of the changes shown here. The
# line is one element with its own class: CI deletes it from the copied
# previous page, whose own previous dashboard is not deployed.
prev_url <- Sys.getenv("DASHBOARD_PREV_URL")
if (nzchar(prev_url) && !is.null(baseline_dir)) {
  built <- b_checker_meta$prov$built_at
  when <- if (!is.null(built) && !is.na(built) && nzchar(built))
    sprintf(' (built %s)', esc(sub("T", " ", sub("Z$", " UTC", built)))) else ""
  h(sprintf('<p class="subtitle prev-run"><a href="%s">Previous run</a>%s%s &mdash; the baseline of the changes below</p>',
    esc(prev_url), when, paste0(run_html(b_checker_meta), checker_version_html(b_checker_meta))))
}
h(checker_status_html())

if (HAVE_R) {
  h('<details class="howto"><summary>How to read this</summary>',
    '<p>tyr checks a whole package: NativeSem infers types for the C functions the R code calls, those types are bound under their R names, then Rsem checks the R code. Every package is checked twice. <strong>Strict</strong> reports every name it cannot resolve; <strong>gradual</strong> gives such names the dynamic type and carries on.</p>',
    '<p>Rsem is early. Most strict failures are <code>unbound variable</code> on a function the prelude (the R signatures tyr loads first) does not cover yet &mdash; mostly base R &mdash; not a limit of the type system. That is why the headline numbers are the strict/gradual pair and <strong>prelude debt</strong> (definitions blocked only by a missing prelude name), and why <strong>real typing failures</strong> counts only what still fails in gradual mode. Do not read the strict percentage as &ldquo;tyr types N% of R&rdquo;.</p>',
    '<p>The two sides are not independent: a C function that fails to type cannot be bound, and every R definition calling it then reports an unbound variable. The funnel below follows that path.</p>',
    '</details>')

  b_rs <- if (!is.null(b_summary_df)) r_cols(b_summary_df) else NULL
  b_tot <- function(x) if (is.null(x) || all(is.na(x))) NA else tot(x)
  r_defs <- tot(rs$n)
  hard   <- tot(rs$g_untypeable) + tot(rs$g_timeout)
  h('<div class="stats">')
  h(stat_card(n_packages, "Packages analysed", sprintf("%d without crash", n_ok)))
  h(stat_card(pct_str(tot(rs$typed), r_defs), "R definitions typed (strict)",
    sprintf("%d / %d &middot; gradual %s%s", tot(rs$typed), r_defs, pct_str(tot(rs$g_typed), r_defs),
            card_delta(tot(rs$typed), b_tot(b_rs$typed)))))
  h(stat_card(tot(rs$unbound_prelude), "Prelude debt",
    paste0("definitions blocked by a name the prelude lacks",
           card_delta(tot(rs$unbound_prelude), b_tot(b_rs$unbound_prelude), -1))))
  h(stat_card(hard, "Real typing failures",
    paste0("untypeable or timed out even in gradual mode",
           card_delta(hard, if (is.null(b_rs)) NA else b_tot(b_rs$g_untypeable) + b_tot(b_rs$g_timeout), -1))))
  h(smell_card(is_empty_ret, "Typed as <code>empty</code>", "smell-empty"))
  h(smell_card(has_any_arg, "Argument typed <code>any</code>", "smell-any"))
  moved <- if (is.null(native_scope)) native_scope else
    native_scope[native_scope$added + native_scope$removed > 0L, , drop = FALSE]
  h(stat_card(pct_str(total_typed, total_functions), "Native functions typed",
    sprintf("%d / %d C functions reachable from an entry point%s%s", total_typed, total_functions,
            if (is.null(native_scope)) "" else
              card_delta(sum(native_scope$typed_now), sum(native_scope$typed_before)),
            if (NROW(moved) == 0L) "" else sprintf(
              '<br><span title="the change counts only C functions analysed in both runs">scope changed in %d package%s (+%d / &minus;%d functions)</span>',
              nrow(moved), if (nrow(moved) == 1L) "" else "s", sum(moved$added), sum(moved$removed)))))
  h(stat_card(pct_str(tot(nat$ep_linked), total_ep), "Native &rarr; R link rate",
    sprintf("%d / %d entry points bound in R", tot(nat$ep_linked), total_ep)))
  if (!is.null(time_ratios))
    h(stat_card(ratio_html(time_ratios), "Time to type a function",
      sprintf("median ratio to the baseline over the %d functions typed in both runs", nrow(time_ratios))))
  h('</div>')
  h('<div class="stats secondary">')
  h(stat_card(total_ep, "entry points", sprintf('<code>.Call</code>&nbsp;%d &middot; <code>.C</code>&nbsp;%d &middot; <code>.Fortran</code>&nbsp;%d &middot; <code>.External</code>&nbsp;%d',
    total_ep_call, total_ep_c, total_ep_fortran, total_ep_external)))
  h(stat_card(tot(nat$from_c_sig), "native bound at C signature"))
  h(stat_card(total_timeout, "native timeouts"))
  h(stat_card(tot(rs$timeout), "R timeouts (strict)"))
  h(stat_card(tot(rs$skipped) + tot(rs$unknown), "R skipped / unrecognised"))
  h(stat_card(tot(rs$stmts), "anonymous R statements", "not in any denominator"))
  h(stat_card(tot(rs$files_unparsed), "R files not parsed"))
  if (HAVE_LLM) {
    models <- unique(llm$model[!is.na(llm$model)])
    priced <- llm$tried > 0
    cost <- if (any(priced) && all(!is.na(llm$cost[priced]))) sprintf(" &middot; cost %s", fmt_usd(sum(llm$cost[priced])))
            else if (any(!is.na(llm$cost[priced]))) sprintf(" &middot; cost %s (packages with a known price only)", fmt_usd(sum(llm$cost[priced], na.rm = TRUE)))
            else ""
    h(stat_card(sprintf("%d / %d", as.integer(tot(llm$typed)), as.integer(tot(llm$tried))),
      "typed by the LLM fallback",
      sprintf('%s%s &middot; tokens: %s in, %s cache read, %s cache written, %s out &middot; %s',
        esc(paste(models, collapse = ", ")), cost,
        format(tot(llm$input), big.mark = ","), format(tot(llm$cache_read), big.mark = ","),
        format(tot(llm$cache_write), big.mark = ","), format(tot(llm$output), big.mark = ","),
        fmt_func_timing(tot(llm$sec)))))
  }
  h('</div>')

  h('<h2>From native to R</h2>')
  h(funnel_html(funnel_counts(seq_len(n_packages))))
}

# Stat cards
if (!HAVE_R) {
h('<div class="stats">')
h(sprintf('<div class="stat-card"><div class="value">%d</div><div class="label">Packages analysed</div></div>', n_packages))
h(sprintf('<div class="stat-card"><div class="value">%d</div><div class="label">Entrypoints found</div><div class="ep-breakdown"><code>.Call</code>&nbsp;%d &middot; <code>.C</code>&nbsp;%d &middot; <code>.Fortran</code>&nbsp;%d &middot; <code>.External</code>&nbsp;%d</div></div>',
  total_ep, total_ep_call, total_ep_c, total_ep_fortran, total_ep_external))
h(sprintf('<div class="stat-card"><div class="value">%d</div><div class="label">C functions analysed</div></div>', total_functions))
h(sprintf('<div class="stat-card"><div class="value">%.1f%%</div><div class="label">Analysed functions typed</div></div>', pct_overall))
h(sprintf('<div class="stat-card"><div class="value">%.1f%%</div><div class="label">Entrypoints typed</div><div class="ep-breakdown">%d / %d</div></div>',
  pct_ep_typed, total_ep_typed, total_ep))
h(sprintf('<div class="stat-card"><div class="value">%d</div><div class="label">Functions timed out</div></div>', total_timeout))
h(smell_card(is_empty_ret, "Typed as <code>empty</code>", "smell-empty"))
h(smell_card(has_any_arg, "Argument typed <code>any</code>", "smell-any"))
h(sprintf('<div class="stat-card"><div class="value">%d / %d</div><div class="label">Packages without crash</div></div>', n_ok, n_packages))
h('</div>')
}

# Per-package table
h('<h2>Per-package results</h2>')
max_elapsed <- suppressWarnings(max(summary_df$elapsed_sec, na.rm = TRUE))
time_digits <- if (!is.finite(max_elapsed)) 1L else if (max_elapsed < 10) 2L else if (max_elapsed < 100) 1L else 0L
time_fmt <- paste0("%.", time_digits, "f s")
fmt_time <- function(t) if (is.na(t)) '<span class="na">&mdash;</span>' else sprintf(time_fmt, t)

# Relative change of a time since the baseline. CI runners vary by about 10%
# from a run to the next, so a smaller change is shown in grey.
time_change_html <- function(now, before) {
  if (is.null(before) || is.na(before) || is.na(now) || before <= 0) return("")
  pct <- 100 * (now - before) / before
  cls <- if (abs(pct) < 10) "delta-zero" else if (pct > 0) "delta-bad" else "delta-good"
  sprintf(' <span class="delta %s" title="%s s in the baseline run">%s%.0f%%</span>',
          cls, format(round(before, 1)), if (pct > 0) "+" else "", pct)
}
b_elapsed_by_pkg <- if (!is.null(b_summary_df) && "elapsed_sec" %in% names(b_summary_df))
  setNames(b_summary_df$elapsed_sec, b_summary_df$package) else NULL

# Build a baseline lookup keyed by package name for quick delta computation.
b_typed_by_pkg <- if (!is.null(b_summary_df)) {
  setNames(b_nat$typed, b_summary_df$package)
} else NULL

b_rtyped_by_pkg <- if (!is.null(b_summary_df) && "r_n_typed" %in% names(b_summary_df)) {
  setNames(b_summary_df$r_n_typed, b_summary_df$package)
} else NULL
# Change of a per-package count since the baseline, rendered inside the cell
# it qualifies; "" without a baseline, "new" for a package it lacks.
cell_delta <- function(now, by_pkg, pkg) {
  if (is.null(baseline_dir) || is.null(by_pkg)) return("")
  if (!(pkg %in% names(by_pkg))) return(' <span class="delta delta-good">new</span>')
  paste0(" ", delta_html(as.integer(now - by_pkg[[pkg]]), +1))
}
chip <- function(n, what) if (isTRUE(n > 0)) sprintf(' <span class="chip">%d %s</span>', as.integer(n), what) else ""

# Typed change over the C functions both runs analysed (see native_scope).
b_common_typed_by_pkg <- if (!is.null(native_scope))
  setNames(native_scope$typed_before, native_scope$package) else NULL
native_typed_delta <- function(pkg)
  cell_delta(if (is.null(native_scope)) NA else native_scope[pkg, "typed_now"], b_common_typed_by_pkg, pkg)

# "36 -> 22" beside the function count of a package whose analysed C functions
# differ from the baseline's, with the likely reason as a tooltip.
scope_badge <- function(i) {
  pkg <- summary_df$package[i]
  if (!scope_moved(pkg)) return("")
  j <- match(pkg, b_summary_df$package)
  why <- if (isTRUE(b_nat$ep[j] == 0 && nat$ep[i] > 0))
    "entry points found: only the C functions they reach are analysed now"
  else if (isTRUE(b_nat$ep[j] > 0 && nat$ep[i] == 0))
    "no entry point found any more: every C function is analysed now"
  else if (isTRUE(b_nat$ep[j] != nat$ep[i]))
    sprintf("%s entry points found (%d &rarr; %d), reaching a different set of C functions",
      if (nat$ep[i] > b_nat$ep[j]) "more" else "fewer", as.integer(b_nat$ep[j]), as.integer(nat$ep[i]))
  else "the set of analysed C functions changed"
  sprintf(' <span class="badge badge-change-neutral" title="%s (+%d / &minus;%d since the baseline run). The typed change counts only functions analysed in both runs.">%d &rarr; %d</span>',
    why, native_scope[pkg, "added"], native_scope[pkg, "removed"], as.integer(b_nat$n[j]), as.integer(nat$n[i]))
}

if (HAVE_R) {
  pkg_table_th <- c('<th>Package</th>', '<th class="grp-start">Functions</th>', '<th>Typed</th>',
    '<th class="grp-start">EPs</th>', '<th>Bound in R</th>',
    '<th class="grp-start">Defs</th>', '<th>Strict</th>', '<th>Gradual</th>',
    '<th title="typed in gradual mode but not in strict mode">Gap</th>',
    '<th title="strict failures on a name missing from the prelude">Prelude debt</th>',
    if (HAVE_FUZZ) c('<th class="grp-start" title="typed definitions and entry points called">Defs</th>',
      '<th title="definitions with a call inside their inferred domain returning outside the predicted type">Unsound</th>',
      '<th title="definitions returning on a call just outside their inferred domain">Accept outside</th>'),
    if (HAVE_LLM) '<th class="grp-start" title="definitions the LLM fallback typed, out of those it was asked about">LLM</th>',
    '<th class="grp-start">Time</th>',
    if (!is.null(time_ratios)) '<th title="median ratio of the time to type a function to the baseline&#39;s, over the functions typed in both runs">Per function</th>',
    '<th>Status</th>')
  n_run <- if (is.null(time_ratios)) 2L else 3L
  h('<table><colgroup><col></colgroup><colgroup span="2"></colgroup><colgroup span="2"></colgroup><colgroup span="5"></colgroup>',
    if (HAVE_FUZZ) '<colgroup span="3"></colgroup>', if (HAVE_LLM) '<colgroup span="1"></colgroup>',
    sprintf('<colgroup span="%d"></colgroup>', n_run),
    '<thead><tr><th></th><th colspan="2" class="grp">Native</th><th colspan="2" class="grp">Linkage</th>',
    '<th colspan="5" class="grp">R definitions</th>', if (HAVE_FUZZ) '<th colspan="3" class="grp">Fuzzing</th>',
    if (HAVE_LLM) '<th class="grp">LLM</th>',
    sprintf('<th colspan="%d" class="grp">Run</th></tr>', n_run),
    '<tr>', paste(pkg_table_th, collapse = ""), '</tr></thead><tbody>')
  b_unsound_by_pkg <- if (!is.null(b_fz) && any(!is.na(b_fz$unsound)))
    setNames(b_fz$unsound, b_summary_df$package) else NULL
  fuzz_cells <- function(i, pkg) {
    if (!HAVE_FUZZ) return("")
    if (!fz$fuzzed[i]) return('<td class="grp-start" colspan="3"><span class="na">not fuzzed</span></td>')
    if (is.na(fz$defs[i])) return('<td class="grp-start" colspan="3"><span class="na">no report (run killed)</span></td>')
    # A baseline that did not fuzz the package gives no change.
    d <- if (is.null(b_unsound_by_pkg) || is.na(b_unsound_by_pkg[pkg])) "" else
      paste0(" ", delta_html(as.integer(fz$unsound[i] - b_unsound_by_pkg[[pkg]]), -1))
    sprintf('<td class="num grp-start">%d</td><td class="num">%s%s</td><td class="num">%s</td>',
      as.integer(fz$defs[i]),
      if (fz$unsound[i] > 0) sprintf('<a href="pkg/%s.html#fuzz" class="delta delta-bad">%d</a>', esc(pkg), as.integer(fz$unsound[i]))
      else "0", d,
      if (fz$accepted[i] > 0) sprintf('<a href="pkg/%s.html#fuzz">%d</a>', esc(pkg), as.integer(fz$accepted[i])) else "0")
  }
  for (i in seq_len(nrow(summary_df))) {
    pkg <- summary_df$package[i]
    pkg_link <- sprintf('<a href="pkg/%s.html">%s</a>', esc(pkg), esc(pkg))
    no_c <- !isTRUE(nat$n_c_files[i] > 0) && !isTRUE(nat$n[i] > 0)
    native_cells <- if (no_c) '<td class="grp-start" colspan="4"><span class="na">no native code</span></td>' else
      sprintf('<td class="num grp-start">%d%s</td><td>%s%s%s</td><td class="num grp-start"><span title=".Call %d &middot; .C %d &middot; .Fortran %d &middot; .External %d">%d</span></td><td>%s</td>',
        nat$n[i], scope_badge(i),
        pct_bar(nat$typed[i], nat$n[i], if (nat$ep[i] == 0) "no entry point" else "no functions analysed"),
        chip(nat$timeout[i], "timed out"), native_typed_delta(pkg),
        nat$ep_call[i], nat$ep_c[i], nat$ep_fortran[i], nat$ep_external[i], nat$ep[i],
        pct_bar(nat$ep_linked[i], nat$ep[i], "no entry point"))
    gap <- rs$g_typed[i] - rs$typed[i]
    debt <- rs$unbound_prelude[i]
    ratio_cell <- if (is.null(time_ratios)) "" else
      sprintf('<td class="num">%s</td>', ratio_html(time_ratios[time_ratios$package == pkg, , drop = FALSE]))
    llm_cell <- if (!HAVE_LLM) "" else if (llm$tried[i] == 0) '<td class="num grp-start llm"><span class="na">&mdash;</span></td>' else
      sprintf('<td class="num grp-start llm"><a href="pkg/%s.html#llm" title="%d gave up, %d errors">%d / %d</a>%s</td>',
              esc(pkg), as.integer(llm$gave_up[i]), as.integer(llm$error[i]),
              as.integer(llm$typed[i]), as.integer(llm$tried[i]),
              if (is.na(llm$cost[i])) "" else sprintf(' <span class="llm-cost">%s</span>', fmt_usd(llm$cost[i])))
    h(sprintf('<tr><td class="pkg">%s</td>%s<td class="num grp-start">%s</td><td>%s%s%s</td><td>%s</td><td class="num">%s</td><td class="num">%s</td>%s%s<td class="num grp-start">%s</td>%s<td>%s</td></tr>',
      pkg_link, native_cells,
      if (is.na(rs$n[i])) "&mdash;" else as.character(rs$n[i]),
      pct_bar(rs$typed[i], rs$n[i], "no R definitions"), chip(rs$timeout[i], "timed out"),
      cell_delta(rs$typed[i], b_rtyped_by_pkg, pkg),
      pct_bar(rs$g_typed[i], rs$n[i], "no R definitions"),
      if (is.na(gap)) "&mdash;" else sprintf('<span class="delta-gap">+%d</span>', as.integer(gap)),
      if (is.na(debt) || debt == 0) as.character(if (is.na(debt)) "&mdash;" else 0L) else
        sprintf('<a href="pkg/%s.html#unbound">%d</a>', esc(pkg), as.integer(debt)),
      fuzz_cells(i, pkg), llm_cell,
      paste0(fmt_time(summary_df$elapsed_sec[i]),
             time_change_html(summary_df$elapsed_sec[i], b_elapsed_by_pkg[pkg])),
      ratio_cell, run_status_html(i)))
  }
  if (!is.null(b_summary_df)) {
    for (pkg in setdiff(b_summary_df$package, summary_df$package)) {
      h(sprintf('<tr><td class="pkg">%s</td><td colspan="%d"><span class="delta delta-bad">gone</span> (was in baseline, not in current run)</td></tr>',
        esc(pkg), length(pkg_table_th) - 1L))
    }
  }
  h('</tbody></table>')
} else {
pkg_table_th <- c('<th>Package</th>', '<th>Entrypoints</th>', '<th>.Call</th>', '<th>.C</th>',
  '<th>.Fortran</th>', '<th>.External</th>', '<th>EP typing progress</th>',
  '<th>Functions analysed</th>', if (!is.null(baseline_dir)) '<th>Change</th>',
  '<th>Timed out</th>', '<th>Typing progress</th>', '<th>Typing time</th>', '<th>Status</th>')
h('<table><thead><tr>', paste(pkg_table_th, collapse = ""), '</tr></thead><tbody>')
for (i in seq_len(nrow(summary_df))) {
  r <- summary_df[i, ]
  ep <- nat$ep[i]
  n_to <- nat$timeout[i]
  badge <- if (r$crashed) '<span class="badge badge-crash">crashed</span>' else '<span class="badge badge-ok">OK</span>'
  pkg_link <- sprintf('<a href="pkg/%s.html">%s</a>', esc(r$package), esc(r$package))

  delta_td <- ""
  if (!is.null(baseline_dir)) {
    if (!is.null(b_typed_by_pkg) && r$package %in% names(b_typed_by_pkg)) {
      d <- nat$typed[i] - as.integer(b_typed_by_pkg[r$package])
      delta_td <- sprintf('<td class="num">%s</td>', delta_html(d, +1))
    } else {
      delta_td <- '<td class="num"><span class="delta delta-good">new</span></td>'
    }
  }

  h(sprintf('<tr><td class="pkg">%s</td><td class="num">%d</td><td class="num">%d</td><td class="num">%d</td><td class="num">%d</td><td class="num">%d</td><td>%s</td><td class="num">%d</td>%s<td class="num">%d</td><td>%s</td><td class="num">%s</td><td>%s</td></tr>',
    pkg_link, ep, nat$ep_call[i], nat$ep_c[i], nat$ep_fortran[i], nat$ep_external[i],
    pct_bar(nat$ep_typed[i], ep), nat$n[i], delta_td, n_to,
    pct_bar(nat$typed[i], nat$n[i]),
    fmt_time(r$elapsed_sec), badge))
}

# Rows for packages that disappeared (present in baseline only).
if (!is.null(b_summary_df)) {
  gone <- setdiff(b_summary_df$package, summary_df$package)
  for (pkg in gone) {
    h(sprintf('<tr><td class="pkg">%s</td><td colspan="%d"><span class="delta delta-bad">gone</span> (was in baseline, not in current run)</td></tr>',
      esc(pkg), length(pkg_table_th) - 1L))
  }
}
h('</tbody></table>')
}

# Fuzzing: the inferred types checked by running the functions.
if (HAVE_FUZZ) {
  fuzzed <- fz$fuzzed & !is.na(fz$defs)
  ft <- function(x) tot(x[fuzzed])
  n_fz_r <- sum(fuzz_df$kind == "r"); n_fz_native <- sum(fuzz_df$kind == "native")
  h('<h2 id="fuzzing">Fuzzing the inferred types <small>strict run, with <code>FUZZ=1</code></small></h2>')
  h('<p class="phase-legend">Each typed R definition and each entry point bound in R is called on arguments drawn from its inferred type, in a sandbox. ',
    '<strong>Inside</strong> its domain, the value returned must have the type the inferred type predicts for those arguments; one that does not is a counterexample and makes the definition <strong>unsound</strong>. ',
    'An error is not a counterexample: it counts as <code>error pkg</code> when the package raised it (its own <code>stop()</code>, <code>match.arg</code>, <code>stopifnot</code>, or native code, where R cannot tell more) and as <code>error type</code> when another namespace or a primitive did. ',
    '<strong>Outside</strong>, each call changes one argument of an in-domain call so that it leaves the domain. A function that still returns <strong>accepts</strong> it: the domain could be larger. Not a bug, but a measure of precision.</p>')
  h('<div class="stats">')
  h(stat_card(ft(fz$defs), "Definitions fuzzed",
    sprintf("%d R definitions &middot; %d entry points%s", n_fz_r, n_fz_native,
            if (ft(fz$ungeneratable) > 0) sprintf(" &middot; %d with no call in their domain", ft(fz$ungeneratable)) else "")))
  h(stat_card(pct_str(ft(fz$ok), ft(fz$n_in)), "Calls inside the domain returning in type",
    sprintf("%d / %d &middot; %d errors from the package, %d from elsewhere", ft(fz$ok), ft(fz$n_in),
            ft(fz$error_pkg), ft(fz$error_type))))
  h(stat_card(ft(fz$unsound), "Unsound definitions",
    paste0(sprintf("%d counterexamples", ft(fz$unsound_samples)),
           card_delta(ft(fz$unsound), if (is.null(b_fz) || all(is.na(b_fz$unsound))) NA else tot(b_fz$unsound), -1))))
  h(stat_card(ft(fz$accepted), "Definitions accepting calls outside",
    sprintf("%d of %d calls outside the domain returned", ft(fz$accepted_samples), ft(fz$n_out))))
  h(stat_card(ft(fz$crash) + ft(fz$effects), "Crashes and side effects",
    sprintf("%d definitions crashed R &middot; %d had side effects", ft(fz$crash), ft(fz$effects))))
  h('</div>')

  def_cell <- function(r) sprintf('<td class="name">%s</td><td>%s</td>',
    fuzz_link(r$package, r$card, esc(r$def)), if (r$kind == "r") "R" else "native")
  ty_cell <- function(t) sprintf('<td class="ty">%s</td>', if (is.na(t)) "&mdash;" else esc(t))
  samples_of <- function(r, dir, verdict)
    fuzz_samples_df[fuzz_samples_df$package == r$package & fuzz_samples_df$def == r$def &
                    fuzz_samples_df$kind == r$kind & fuzz_samples_df$dir == dir &
                    fuzz_samples_df$verdict == verdict, , drop = FALSE]

  unsound <- fuzz_df[fuzz_df$in_unsound > 0, , drop = FALSE]
  if (nrow(unsound) > 0) {
    unsound <- unsound[order(unsound$package, unsound$def), , drop = FALSE]
    h('<h3 class="sub" id="unsound">Unsound definitions <small>one counterexample each</small></h3>')
    rows <- vapply(seq_len(nrow(unsound)), function(i) {
      r <- unsound[i, ]
      s <- samples_of(r, "in", "unsound")
      ce <- if (nrow(s) > 0) s[1, ] else NULL
      sprintf('<tr><td class="pkg">%s</td>%s<td class="code">%s</td>%s%s<td class="num">%d / %d</td></tr>',
        esc(r$package), def_cell(r),
        if (is.null(ce)) "&mdash;" else esc(fuzz_call(r$def, ce$args)),
        ty_cell(if (is.null(ce)) NA else ce$expected), ty_cell(if (is.null(ce)) NA else ce$result),
        as.integer(r$in_unsound), as.integer(r$n_in))
    }, character(1))
    h(fuzz_table(c("Package", "Definition", "Kind", "Call", "Predicted", "Returned", "Unsound calls"), rows))
  }

  accepts <- fuzz_df[fuzz_df$out_accepted > 0, , drop = FALSE]
  if (nrow(accepts) > 0) {
    accepts <- accepts[order(-accepts$out_accepted / accepts$n_out, -accepts$out_accepted,
                             accepts$package, accepts$def), , drop = FALSE]
    h('<h3 class="sub" id="accepts">Domains larger than inferred <small>definitions by share of the calls outside their domain they accept</small></h3>')
    accept_row <- function(i) {
      r <- accepts[i, ]
      s <- samples_of(r, "out", "accepted")
      what <- if (nrow(s) == 0) "" else {
        p <- ifelse(is.na(s$param), "(arguments)", s$param)
        per <- tapply(s$op, p, function(o) paste(unique(o), collapse = ", "))
        paste(sprintf("<code>%s</code>: %s", esc(names(per)), esc(per)), collapse = "; ")
      }
      sprintf('<tr><td class="pkg">%s</td>%s<td class="num">%d / %d</td><td>%s</td></tr>',
        esc(r$package), def_cell(r), as.integer(r$out_accepted), as.integer(r$n_out), what)
    }
    head_ <- c("Package", "Definition", "Kind", "Accepted", "Changes accepted, by parameter")
    shown <- seq_len(min(nrow(accepts), 25L))
    h(fuzz_table(head_, vapply(shown, accept_row, character(1))))
    if (nrow(accepts) > 25L)
      h(sprintf('<details><summary>%d more definitions</summary>%s</details>', nrow(accepts) - 25L,
        fuzz_table(head_, vapply(setdiff(seq_len(nrow(accepts)), shown), accept_row, character(1)))))
  }

  h('<details><summary>Verdicts per package</summary>')
  vrow <- function(i) {
    pkg <- summary_df$package[i]
    fr <- fuzz_df[fuzz_df$package == pkg, , drop = FALSE]
    if (!fuzzed[i]) return(sprintf('<tr><td class="pkg">%s</td><td colspan="2"><span class="na">%s</span></td></tr>',
      esc(pkg), if (fz$fuzzed[i]) "no report (run killed)" else "not fuzzed"))
    sum_cols <- as.data.frame(lapply(fr[grep("^(in|out)_", names(fr))], sum))
    sprintf('<tr><td class="pkg">%s</td><td>%d: %s</td><td>%d: %s</td></tr>', esc(pkg),
      as.integer(sum(fr$n_in)), fuzz_counts_str(sum_cols, "in", FUZZ_IN),
      as.integer(sum(fr$n_out)), fuzz_counts_str(sum_cols, "out", FUZZ_OUT))
  }
  h(fuzz_table(c("Package", "Calls inside the domain", "Calls outside"),
    vapply(seq_len(nrow(summary_df)), vrow, character(1))))
  h('</details>')
}

# Names a strict-mode definition is blocked by, ranked by definitions
# blocked: those the prelude lacks, and those r-typeshed lacks. A package's own
# names (cycles, ordering) and the native symbols tyr could not bind are fixed
# elsewhere.
missing_names_table <- function(kind, id, title, legend) {
  blocked <- r_strict[!r_strict$anonymous & r_strict$unbound_kind %in% kind &
                      !is.na(r_strict$error_name), , drop = FALSE]
  if (nrow(blocked) == 0) return(invisible())
  pkgs_by_name <- split(blocked$package, blocked$error_name)
  n_blocked <- vapply(pkgs_by_name, length, integer(1))
  names_ord <- names(pkgs_by_name)[order(-n_blocked, names(pkgs_by_name))]
  leader_row <- function(nm) {
    per_pkg <- table(pkgs_by_name[[nm]])
    per_pkg <- per_pkg[order(-per_pkg, names(per_pkg))]
    where <- paste(sprintf('<a href="pkg/%s.html#unbound=%s">%s&nbsp;(%d)</a>',
      esc(names(per_pkg)), esc(utils::URLencode(nm, reserved = TRUE)), esc(names(per_pkg)),
      as.integer(per_pkg)), collapse = " ")
    sprintf('<tr><td class="name">%s</td><td class="num">%d</td><td class="num">%d</td><td class="pkgs">%s</td></tr>',
      esc(nm), n_blocked[[nm]], length(per_pkg), where)
  }
  h(sprintf('<h2 id="%s">%s <small>by strict-mode definitions blocked</small></h2>', id, title))
  h(sprintf('<p class="phase-legend">%s</p>', legend))
  h('<table class="leaders"><thead><tr><th>Name</th><th style="text-align:right">Definitions blocked</th><th style="text-align:right">Packages</th><th>Where</th></tr></thead><tbody>')
  shown <- head(names_ord, 25L)
  for (nm in shown) h(leader_row(nm))
  h('</tbody></table>')
  rest <- setdiff(names_ord, shown)
  if (length(rest) > 0L) {
    h(sprintf('<details><summary>%d more names</summary><table class="leaders"><tbody>', length(rest)))
    for (nm in rest) h(leader_row(nm))
    h('</tbody></table></details>')
  }
}

if (HAVE_R && nrow(r_strict) > 0) {
  missing_names_table("prelude", "prelude-gaps", "Missing prelude names",
    'Names used by some definition that are neither defined in a parsed R file of the package, nor a native symbol, nor declared in the prelude. Mostly base R, where a signature in <code>prelude/base.R</code> unblocks the row &mdash; unless a definition then fails on its next missing name. Two other kinds land here too, and no prelude work fixes them: names of a package imported whole (<code>import(rlang)</code>) that r-typeshed has no signature for, and the package&rsquo;s own functions defined in an R file that did not parse. Definitions blocked by the package&rsquo;s own (parsed) names or by native symbols are not listed.')
  missing_names_table("import", "typeshed-gaps", "Missing r-typeshed signatures",
    'Functions of other packages, called qualified (<code>cli::cli_abort</code>) or imported by name (<code>importFrom(glue, glue)</code>), that <a href="https://github.com/PRL-PRG/r-typeshed">r-typeshed</a> has no signature for: a signature in <code>&lt;pkg&gt;/&lt;pkg&gt;.R</code> there unblocks the row.')
}

# Native -> R linkage: why an entry point did not become an R binding.
if (HAVE_R && !is.null(links_df)) {
  h('<h2 id="linkage">Native &rarr; R linkage</h2>')
  not_bound <- links_df[!as.logical(links_df$bound), , drop = FALSE]
  absent <- if (!is.null(entry_points_df))
    entry_points_df[is.na(entry_points_df$native_status), , drop = FALSE] else NULL
  if (nrow(not_bound) == 0L) {
    h(sprintf('<p class="na">All %d entry points are bound in R.</p>', nrow(links_df)))
  } else {
    REASONS <- c(
      "no native type"         = "no type: not defined in <code>src/</code>, or NativeSem failed on it",
      "empty native type"      = "typed as <code>empty</code>: no call can succeed",
      "not a function type"    = "the native type is not a function type",
      "empty after conversion" = "no R calling convention fits its C type")
    reason_label <- function(r) if (r %in% names(REASONS)) REASONS[[r]] else esc(r)
    counts <- table(not_bound$reject_reason)
    h(sprintf('<p class="phase-legend">%d of %d entry points are not bound in R: %s.</p>',
      nrow(not_bound), nrow(links_df),
      paste(sprintf('%d &mdash; %s', as.integer(counts), vapply(names(counts), reason_label, character(1))),
            collapse = "; ")))
    h('<table><thead><tr><th>Package</th><th>R name</th><th>C symbol</th><th>Why not bound</th><th>Native type</th></tr></thead><tbody>')
    nb <- not_bound[order(not_bound$package, not_bound$reject_reason, not_bound$symbol), , drop = FALSE]
    for (i in seq_len(nrow(nb))) {
      h(sprintf('<tr><td class="pkg"><a href="pkg/%s.html">%s</a></td><td class="error-row"><code>%s</code></td><td><code>%s</code></td><td>%s</td><td class="type-sig">%s</td></tr>',
        esc(nb$package[i]), esc(nb$package[i]), esc(nb$r_name[i]), esc(nb$symbol[i]),
        reason_label(nb$reject_reason[i]),
        if (is.na(nb$native_type[i])) '<span class="na">&mdash;</span>' else type_sig_html(nb$native_type[i])))
    }
    h('</tbody></table>')
  }
  if (!is.null(absent) && nrow(absent) > 0L) {
    per_pkg <- split(absent$symbol, absent$package)
    h(sprintf('<p class="phase-legend">%d entry points reached from R have no definition in <code>src/</code> (registered under another name, generated, or defined in a dependency): %s.</p>',
      nrow(absent), paste(sprintf('<a href="pkg/%s.html">%s</a> (%d)', esc(names(per_pkg)), esc(names(per_pkg)),
                                  lengths(per_pkg)), collapse = ", ")))
  }
  blocked_native <- r_strict[!r_strict$anonymous & r_strict$unbound_kind %in% "native", , drop = FALSE]
  n_pkgs <- length(unique(blocked_native$package))
  h(sprintf('<p class="phase-legend"><strong>%d R definition%s across %d package%s report <code>unbound variable</code> on a native symbol.</strong> That is where a native failure lands on the R side.</p>',
    nrow(blocked_native), if (nrow(blocked_native) == 1) "" else "s", n_pkgs, if (n_pkgs == 1) "" else "s"))
}

# Error categories, one table per side: the native and R vocabularies are
# disjoint, and a merged table would sort every native category under R's
# `unbound variable`.
render_error_table <- function(now, base) {
  ord <- order(-now)
  base_col <- if (!is.null(baseline_dir)) '<th style="text-align:right">Before</th><th style="text-align:right">&Delta;</th>' else ''
  h('<table><thead><tr><th>Error</th>', base_col, '<th style="text-align:right">Count</th></tr></thead><tbody>')
  for (cat in names(now)[ord]) {
    cnt <- now[[cat]]
    extra <- ""
    if (!is.null(baseline_dir)) {
      bcnt <- as.integer(base[cat]); if (is.na(bcnt)) bcnt <- 0L
      extra <- sprintf('<td class="num">%d</td><td class="num">%s</td>', bcnt, delta_html(cnt - bcnt, -1))
    }
    h(sprintf('<tr class="error-row"><td>%s</td>%s<td class="num">%d</td></tr>', esc(cat), extra, cnt))
  }
  # Categories present in baseline but absent now (good!)
  if (!is.null(baseline_dir)) {
    for (cat in setdiff(names(base), names(now))) {
      bcnt <- as.integer(base[cat])
      h(sprintf('<tr class="error-row"><td>%s</td><td class="num">%d</td><td class="num">%s</td><td class="num">0</td></tr>',
        esc(cat), bcnt, delta_html(-bcnt, -1)))
    }
  }
  h('</tbody></table>')
}
if (HAVE_R) {
  err_r_now  <- error_category_counts(functions_df, "r", "strict")
  err_r_base <- if (!is.null(b_functions_df)) error_category_counts(b_functions_df, "r", "strict") else integer(0)
  if (length(err_now) + length(err_r_now) > 0L) {
    h('<h2>Error categories</h2>')
    if (length(err_now) > 0L) {
      h('<h3 class="sub">Native functions</h3>')
      render_error_table(err_now, err_base)
    }
    if (length(err_r_now) > 0L) {
      h('<h3 class="sub">R definitions <small>strict mode</small></h3>')
      render_error_table(err_r_now, err_r_base)
    }
  }
} else if (HAVE_NATIVE && nrow(error_cats) > 0) {
  h('<h2>Error and timeout categories</h2>')
  render_error_table(err_now, err_base)
}

# Definitions typed as `empty` (bottom). Kept separate from the error tables
# because these DID type: an `empty` result is a quality red flag, not a
# failure. Placed next to the error section because it belongs to the same
# family of red flags. One table per side, each against its own typed count.
smell_counts_by_pkg <- function(fdf, smell, side = "native", mode = "strict") {
  fdf <- fdf[fdf$side == side & fdf$mode == mode & !fdf$anonymous, , drop = FALSE]
  if (nrow(fdf) == 0L) return(setNames(integer(0), character(0)))
  ty <- fdf[smell(fdf), , drop = FALSE]
  if (nrow(ty) == 0L) return(setNames(integer(0), character(0)))
  tbl <- table(ty$package)
  setNames(as.integer(tbl), names(tbl))
}

# One table of a type smell ([smell] picks the definitions) for one side: its
# count per package, against the typed definitions, linking to the package
# page filtered on it ([anchor]).
render_smell_section <- function(side, typed_counts, heading, legend, what,
                                 smell = is_empty_ret, column = "Empty returns", anchor = "empty") {
  emp_now  <- smell_counts_by_pkg(functions_df, smell, side)
  emp_base <- if (!is.null(b_functions_df)) smell_counts_by_pkg(b_functions_df, smell, side) else integer(0)
  total_empty      <- sum(emp_now)
  total_empty_base <- sum(emp_base)
  if (total_empty == 0L && length(emp_base) == 0L) return(invisible())
  total_typed_side <- tot(typed_counts)
  h(heading)
  h(legend)

  cur_for  <- function(p) { v <- emp_now[p];  if (is.na(v)) 0L else as.integer(v) }
  base_for <- function(p) { v <- emp_base[p]; if (is.na(v)) 0L else as.integer(v) }
  pkgs <- union(names(emp_now), names(emp_base))
  pkgs <- pkgs[order(-vapply(pkgs, cur_for, integer(1)), pkgs)]
  typed_by_pkg <- setNames(typed_counts, summary_df$package)

  base_col <- if (!is.null(baseline_dir)) '<th style="text-align:right">Before</th><th style="text-align:right">&Delta;</th>' else ''
  h(sprintf('<table><thead><tr><th>Package</th><th style="text-align:right">%s</th><th style="text-align:right">%% of %s</th>', column, what),
    base_col, '</tr></thead>')
  # The total line comes first, tinted, so the global figure and its change
  # are visible at a glance.
  total_pct <- if (total_typed_side > 0L) sprintf("%.1f%%", 100 * total_empty / total_typed_side) else "&mdash;"
  total_extra <- if (!is.null(baseline_dir))
    sprintf('<td class="num">%d</td><td class="num">%s</td>',
            total_empty_base, delta_html(total_empty - total_empty_base, -1))
  else ""
  h('<tbody>')
  h(sprintf('<tr class="total-row"><td>All packages</td><td class="num">%d</td><td class="num">%s</td>%s</tr>',
    total_empty, total_pct, total_extra))
  for (p in pkgs) {
    cnt <- cur_for(p)
    nt <- as.integer(typed_by_pkg[p]); if (is.na(nt)) nt <- 0L
    pctp <- if (nt > 0L) sprintf("%.1f%%", 100 * cnt / nt) else "&mdash;"
    extra <- ""
    if (!is.null(baseline_dir)) {
      extra <- sprintf('<td class="num">%d</td><td class="num">%s</td>',
                       base_for(p), delta_html(cnt - base_for(p), -1))
    }
    pkg_link <- sprintf('<a href="pkg/%s.html#%s">%s</a>', esc(p), anchor, esc(p))
    h(sprintf('<tr><td class="pkg">%s</td><td class="num">%d</td><td class="num">%s</td>%s</tr>',
      pkg_link, cnt, pctp, extra))
  }
  h('</tbody></table>')
}

if (HAVE_NATIVE) {
  render_smell_section("native", nat$typed,
    if (HAVE_R) '<h2 id="smell-empty">Typed as <code>empty</code> <small>typed, but the inferred result is <code>empty</code> (bottom)</small></h2><h3 class="sub">Native functions</h3>'
    else '<h2 id="smell-empty">Functions typed as <code>empty</code> <small>typed, but the inferred result is <code>empty</code> (bottom)</small></h2>',
    paste0('<p class="phase-legend">An <code>empty</code> return means inference found no usable value &mdash; usually a red flag,',
      ' though it can be legitimate for bail-out helpers (e.g. <code>bail_if</code>-style functions that never return).',
      ' Drill into a package and use the <em>empty return only</em> filter to see which functions.</p>'),
    "pkg typed")
}
if (HAVE_R) {
  render_smell_section("r", rs$typed,
    if (HAVE_NATIVE) '<h3 class="sub">R definitions <small>strict mode</small></h3>'
    else '<h2 id="smell-empty">Typed as <code>empty</code> <small>R definitions, strict mode</small></h2>',
    paste0('<p class="phase-legend">An R definition typed <code>empty</code> is a function inference concluded can never return &mdash;',
      ' more alarming than on the C side, where bail-out helpers that always raise an R error are common.</p>'),
    "pkg R typed")
}

# Definitions with a parameter typed `any`, laid out as the `empty` ones.
ANY_LEGEND <- paste0(' It is often a smell (a value inference could not follow), but not always:',
  ' a parameter the body never uses, or one a function accepts whatever it is, is rightly <code>any</code>.',
  ' Type variables do not count, nor does <code>...</code>.')
if (HAVE_NATIVE) {
  render_smell_section("native", nat$typed,
    if (HAVE_R) '<h2 id="smell-any">Argument typed <code>any</code> <small>typed, but a parameter is <code>any</code> in at least one arrow</small></h2><h3 class="sub">Native functions</h3>'
    else '<h2 id="smell-any">Functions with an argument typed <code>any</code> <small>typed, but a parameter is <code>any</code> in at least one arrow</small></h2>',
    paste0('<p class="phase-legend">On the C side, <code>any</code> comes from a value NativeSem could not type',
      ' (an unknown typedef, a library call without a signature, a function-like macro&rsquo;s parameters).',
      ANY_LEGEND, ' Use the <em>argument typed any</em> filter of a package to see which functions and parameters.</p>'),
    "pkg typed", has_any_arg, "Argument typed any", "any")
}
if (HAVE_R) {
  render_smell_section("r", rs$typed,
    if (HAVE_NATIVE) '<h3 class="sub">R definitions <small>strict mode</small></h3>'
    else '<h2 id="smell-any">Argument typed <code>any</code> <small>R definitions, strict mode</small></h2>',
    paste0('<p class="phase-legend">On the R side, <code>any</code> usually flows from a function whose result Rsem knows nothing about.',
      if (HAVE_NATIVE) '' else ANY_LEGEND, '</p>'),
    "pkg R typed", has_any_arg, "Argument typed any", "any")
}

# Per-function (per-definition) inference timing.
timing_rows_of <- function(fdf) {
  fdf <- fdf[!is.na(fdf$timing_sec), , drop = FALSE]
  if (nrow(fdf) == 0L) return(NULL)
  do.call(rbind, lapply(split(fdf, fdf$package), function(d) {
    t <- d$timing_sec
    data.frame(package = d$package[1], n = nrow(d), n_timeout = sum(d$status == "timeout"),
               total = sum(t), mean = mean(t), median = median(t),
               sd = if (length(t) >= 2L) sd(t) else NA_real_, min = min(t), max = max(t),
               stringsAsFactors = FALSE)
  }))
}
# Typing time against the baseline, over the definitions both runs timed
# (matched by key, as the rest of the baseline comparison): a total over
# different sets would credit or blame definitions for entering or leaving the
# count. Per package; [NULL] without a baseline that has the times.
common_timing <- function(fdf, bfdf) {
  if (is.null(bfdf) || nrow(fdf) == 0L) return(NULL)
  now <- fdf[!is.na(fdf$timing_sec), c("package", "key", "timing_sec"), drop = FALSE]
  before <- bfdf[!is.na(bfdf$timing_sec), c("key", "timing_sec"), drop = FALSE]
  m <- merge(now, before, by = "key", suffixes = c("", "_before"))
  if (nrow(m) == 0L) return(NULL)
  do.call(rbind, lapply(split(m, m$package), function(d)
    data.frame(package = d$package[1], n_common = nrow(d), now = sum(d$timing_sec),
               before = sum(d$timing_sec_before), stringsAsFactors = FALSE)))
}
if (HAVE_R) {
  native_fdf <- functions_df[functions_df$side == "native", , drop = FALSE]
  native_t <- timing_rows_of(native_fdf)
  r_t      <- timing_rows_of(r_strict)
  b_native <- if (!is.null(b_functions_df))
    b_functions_df[b_functions_df$side == "native", , drop = FALSE] else NULL
  b_r <- if (!is.null(b_functions_df))
    b_functions_df[b_functions_df$side == "r" & b_functions_df$mode == "strict", , drop = FALSE] else NULL
  native_c <- common_timing(native_fdf, b_native)
  r_c      <- common_timing(r_strict, b_r)
  have_change <- !is.null(native_c) || !is.null(r_c)
  if (!is.null(native_t) || !is.null(r_t)) {
    if (!is.null(native_t)) native_t$side <- "native"
    if (!is.null(r_t)) r_t$side <- "R (strict)"
    tt <- rbind(native_t, r_t)
    # Packages by their total time, a package's two rows together.
    pkg_total <- tapply(tt$total, tt$package, sum)
    tt <- tt[order(-pkg_total[tt$package], tt$package, tt$side), , drop = FALSE]
    change_of <- function(pkg, side) {
      cdf <- if (side == "native") native_c else r_c
      if (is.null(cdf)) return(NULL)
      cdf[match(pkg, cdf$package), , drop = FALSE]
    }
    h('<h2>Inference timing <small>per native function and per R definition</small></h2>')
    if (have_change) {
      overall <- function(cdf, what) if (is.null(cdf)) NULL else
        sprintf('%s: %s &rarr; %s%s on the %d definitions timed in both runs', what,
                fmt_func_timing(sum(cdf$before)), fmt_func_timing(sum(cdf$now)),
                time_change_html(sum(cdf$now), sum(cdf$before)), as.integer(sum(cdf$n_common)))
      h(sprintf('<p class="phase-legend">Change since the baseline run, over the definitions both runs timed, so that definitions entering or leaving the count do not weigh in: %s. Changes under 10%% are grey: CI runners vary about that much from a run to the next.</p>',
        paste(c(overall(native_c, "native"), overall(r_c, "R (strict)")), collapse = "; ")))
    }
    h('<table><thead><tr><th>Package</th><th>Side</th>',
      '<th style="text-align:right">Timed</th><th style="text-align:right">Timed out</th>',
      '<th style="text-align:right">Total</th>',
      if (have_change) '<th style="text-align:right" title="total over the definitions timed in both runs: baseline run, then this one">Common: before &rarr; now</th>',
      '<th style="text-align:right">Avg</th>',
      '<th style="text-align:right">Median</th><th style="text-align:right">SD</th>',
      '<th style="text-align:right">Min</th><th style="text-align:right">Max</th></tr></thead><tbody>')
    for (i in seq_len(nrow(tt))) {
      r <- tt[i, ]
      chg <- if (!have_change) "" else {
        cr <- change_of(r$package, if (r$side == "native") "native" else "r")
        if (is.null(cr) || is.na(cr$now)) '<td class="num"><span class="na">&mdash;</span></td>'
        else sprintf('<td class="num">%s &rarr; %s%s</td>', fmt_func_timing(cr$before),
                     fmt_func_timing(cr$now), time_change_html(cr$now, cr$before))
      }
      h(sprintf('<tr><td class="pkg"><a href="pkg/%s.html">%s</a></td><td>%s</td><td class="num">%d</td><td class="num">%d</td><td class="num">%s</td>%s<td class="num">%s</td><td class="num">%s</td><td class="num">%s</td><td class="num">%s</td><td class="num">%s</td></tr>',
        esc(r$package), esc(r$package), r$side, r$n, r$n_timeout,
        fmt_func_timing(r$total), chg, fmt_func_timing(r$mean), fmt_func_timing(r$median),
        fmt_func_timing(r$sd), fmt_func_timing(r$min), fmt_func_timing(r$max)))
    }
    h('</tbody></table>')
  }
} else {
has_timing_col <- "mean_typing_sec" %in% names(summary_df)
if (HAVE_NATIVE && has_timing_col && any(!is.na(summary_df$mean_typing_sec))) {
  timing_rows <- summary_df[!is.na(summary_df$mean_typing_sec), , drop = FALSE]
  timing_rows <- timing_rows[order(-timing_rows$total_typing_sec), , drop = FALSE]

  h('<h2>Per-function inference timing <small>sum of <code>--log-times</code> per function</small></h2>')
  h('<table><thead><tr>',
    '<th>Package</th>',
    '<th style="text-align:right">Functions timed</th>',
    '<th style="text-align:right">Timed out</th>',
    '<th style="text-align:right">Total</th>',
    '<th style="text-align:right">Avg</th>',
    '<th style="text-align:right">Median</th>',
    '<th style="text-align:right">SD</th>',
    '<th style="text-align:right">Min</th>',
    '<th style="text-align:right">Max</th>',
    '</tr></thead><tbody>')
  for (i in seq_len(nrow(timing_rows))) {
    r <- timing_rows[i, ]
    pkg_link <- sprintf('<a href="pkg/%s.html">%s</a>', esc(r$package), esc(r$package))
    n_to <- if ("n_timeout" %in% names(r)) r$n_timeout else 0L
    h(sprintf(
      '<tr><td class="pkg">%s</td><td class="num">%d / %d</td><td class="num">%d</td><td class="num">%s</td><td class="num">%s</td><td class="num">%s</td><td class="num">%s</td><td class="num">%s</td><td class="num">%s</td></tr>',
      pkg_link,
      r$n_timed_meas, r$n_functions, n_to,
      fmt_func_timing(r$total_typing_sec),
      fmt_func_timing(r$mean_typing_sec),
      fmt_func_timing(r$median_typing_sec),
      fmt_func_timing(r$sd_typing_sec),
      fmt_func_timing(r$min_typing_sec),
      fmt_func_timing(r$max_typing_sec)))
  }
  h('</tbody></table>')
}
}

# Native pipeline phase breakdown. Only the phases some package has data for
# get a column: NativeSem's own driver reported five (under --log-times),
# tyr reports load_ty, parsing and the function pass. The R side has no
# phase instrumentation. `overhead = fundef_pass - total_typing_sec` is the
# time inside the function pass not attributed to any function body.
# `recording_save` only fires when --mlsem-recording is set.
PHASES <- c(phase_load_ty_sec = "load_ty", phase_parsing_sec = "parsing",
            phase_call_graph_sec = "call_graph", phase_non_fundef_sec = "non_fundef",
            phase_fundef_pass_sec = "fundef_pass", phase_recording_save_sec = "recording_save")
phase_have <- vapply(names(PHASES), function(col)
  col %in% names(summary_df) && any(!is.na(summary_df[[col]])), logical(1))
if (HAVE_NATIVE && phase_have[["phase_fundef_pass_sec"]]) {
  shown <- names(PHASES)[phase_have]
  phase_rows <- summary_df[!is.na(summary_df$phase_fundef_pass_sec), , drop = FALSE]
  phase_rows <- phase_rows[order(-phase_rows$elapsed_sec), , drop = FALSE]

  if (HAVE_R) {
    h('<h2>Native pipeline phases <small>strict run</small></h2>')
    h('<p class="phase-legend">tyr reports the native side&rsquo;s phases only; the R side has no phase instrumentation. ',
      '<strong>Wall</strong> is the whole strict run, R side included.',
      ' <strong>&Sigma; infer_ast</strong> is the sum of every native function&rsquo;s inference time.',
      ' <strong>overhead</strong> = <code>fundef_pass &minus; &Sigma; infer_ast</code>: time spent inside the function pass that <em>isn\'t</em> attributed to any function body.',
      '</p>')
  } else {
    h('<h2>Pipeline phase breakdown <small>from <code>Phase:</code> lines under <code>--log-times</code></small></h2>')
    h('<p class="phase-legend">',
      '<strong>&Sigma; infer_ast</strong> is the sum of every function\'s <code>infer_ast</code> body-inference timing (the same total as in the table above).',
      ' <strong>overhead</strong> = <code>fundef_pass &minus; &Sigma; infer_ast</code>: time spent inside the Fundef loop that <em>isn\'t</em> attributed to any function body &mdash; <code>PAst.transform</code> per function, dispatch (StrMap lookups, idenv union), and GC between calls.',
      '</p>')
  }
  h('<table><thead><tr>',
    '<th>Package</th>',
    '<th style="text-align:right">Wall</th>',
    paste(sprintf('<th style="text-align:right">%s</th>', PHASES[setdiff(shown, "phase_recording_save_sec")]), collapse = ""),
    '<th style="text-align:right" title="sum of every function\'s infer_ast timing">&Sigma; infer_ast</th>',
    if ("phase_recording_save_sec" %in% shown) '<th style="text-align:right">recording_save</th>' else '',
    '<th style="text-align:right" title="fundef_pass minus the sum of per-function infer_ast timings">overhead<br><small>fundef_pass &minus; &Sigma; infer_ast</small></th>',
    '</tr></thead><tbody>')
  for (i in seq_len(nrow(phase_rows))) {
    r <- phase_rows[i, ]
    overhead <- if (!is.na(r$total_typing_sec))
      r$phase_fundef_pass_sec - r$total_typing_sec else NA_real_
    pkg_link <- sprintf('<a href="pkg/%s.html">%s</a>', esc(r$package), esc(r$package))
    phase_cells <- paste(vapply(setdiff(shown, "phase_recording_save_sec"), function(col)
      sprintf('<td class="num">%s</td>', fmt_func_timing(r[[col]])), character(1)), collapse = "")
    rec_cell <- if ("phase_recording_save_sec" %in% shown)
      sprintf('<td class="num">%s</td>', fmt_func_timing(r$phase_recording_save_sec))
    else ""
    h(sprintf(
      '<tr><td class="pkg">%s</td><td class="num">%s</td>%s<td class="num">%s</td>%s<td class="num">%s</td></tr>',
      pkg_link,
      fmt_func_timing(r$elapsed_sec),
      phase_cells,
      fmt_func_timing(r$total_typing_sec),
      rec_cell,
      fmt_func_timing(overhead)))
  }
  h('</tbody></table>')
}

# Crashes (one row per run that did not exit 0; tyr runs carry their mode).
if (nrow(crashes_df) > 0) {
  has_mode <- "mode" %in% names(crashes_df)
  h('<h2>Crash details</h2>')
  h('<table><thead><tr><th>Package</th>', if (has_mode) '<th>Mode</th>' else '',
    '<th>Error</th></tr></thead><tbody>')
  for (i in seq_len(nrow(crashes_df))) {
    h(sprintf('<tr><td class="pkg">%s</td>%s<td class="crash-msg">%s</td></tr>',
      esc(crashes_df$package[i]),
      if (has_mode) sprintf('<td>%s</td>', esc(crashes_df$mode[i])) else '',
      esc(crashes_df$error_message[i])))
  }
  h('</tbody></table>')
}

h('<footer>Generated by <strong>r-typing</strong> pipeline')
if (!is.null(baseline_dir)) {
  b_ver_suffix <- if (!is.null(b_checker_meta) && !is.na(b_checker_meta$version)) {
    sprintf(' @ <code>%s</code>', esc(b_checker_meta$version))
  } else ""
  h(sprintf(' &middot; baseline: <code>%s</code>%s', esc(baseline_dir), b_ver_suffix))
}
h('</footer>')
h('</body></html>')

writeLines(html, output_file)
cat(sprintf("Wrote %s\n", output_file))

# --- Build PER-PACKAGE pages ---

# Baseline per-function status, keyed by function_keys(), for detecting status
# changes on per-package pages. NULL when no baseline.
b_status_by_key <- if (!is.null(b_functions_df)) {
  setNames(b_functions_df$status, b_functions_df$key)
} else NULL

status_badge <- function(status) {
  switch(status,
    "typed"      = '<span class="badge badge-typed">typed</span>',
    "untypeable" = '<span class="badge badge-untypeable">untypeable</span>',
    "timeout"    = '<span class="badge badge-timeout">timeout</span>',
    "fallback"   = '<span class="badge badge-fallback" title="inference failed; bound at its declared C signature">C signature</span>',
    "skipped"    = '<span class="badge badge-timeout" title="tyr caught an exception while checking it">skipped</span>',
    "unknown"    = '<span class="badge badge-untypeable" title="no type and no error block: a failure tyr did not recognise">unknown</span>',
    "internal"   = '<span class="badge badge-untypeable" title="internal error in NativeSem">internal</span>',
    sprintf('<span class="badge">%s</span>', esc(status))
  )
}

# --- R source snippets ---
# tyr reports where each R definition starts. It ends where the next one in
# the same file starts, less the blank and comment lines that belong to that
# next one (its roxygen block). No ctags needed, and anonymous statements,
# backticked names and S3 methods are located like any other definition.
r_file_cache <- new.env(parent = emptyenv())
r_snippet <- function(pkg, file, line, next_line, max_lines = 200L) {
  if (is.na(file) || is.na(line)) return(NULL)
  fp <- file.path(sources_root, pkg, file)
  lines <- r_file_cache[[fp]]
  if (is.null(lines)) {
    lines <- if (file.exists(fp)) tryCatch(readLines(fp, warn = FALSE), error = function(e) character()) else character()
    r_file_cache[[fp]] <- lines
  }
  if (line > length(lines)) return(NULL)
  end_l <- if (is.na(next_line)) length(lines) else next_line - 1L
  end_l <- min(end_l, line + max_lines, length(lines))
  while (end_l > line && grepl("^\\s*(#.*)?$", lines[end_l])) end_l <- end_l - 1L
  list(file = file, line = line, lang = "r", snippet = paste(lines[line:end_l], collapse = "\n"))
}

# "(line N)" after an error: a link that opens the card's source at that
# line when the card has its source, plain text otherwise.
err_line_html <- function(l, linked) {
  l <- suppressWarnings(as.integer(l))
  if (length(l) != 1L || is.na(l)) return("")
  if (linked) sprintf(' <span class="unbound-line">(<a class="err-goto" href="#" title="show this line in the source">line %d</a>)</span>', l)
  else sprintf(' <span class="unbound-line">(line %d)</span>', l)
}

# One card per native function or R definition. `r` is its functions.csv row;
# `g` the same R definition in the gradual run (NULL for native functions,
# whose typing does not depend on the mode).
render_function_block <- function(pkg, r, g = NULL, is_entry = FALSE, entry_conv = character(),
                                  snip = NULL, with_source = TRUE,
                                  change = list(kind = "unchanged", html = ""), fuzz = NULL,
                                  anchor = NULL) {
  name <- r$function_name
  status <- r$status
  status_g <- if (is.null(g)) status else g$status
  hh <- character()
  entry_attr <- if (is_entry) "true" else "false"
  conv_attr <- if (length(entry_conv) > 0L) paste(entry_conv, collapse = ",") else ""
  conv_badges <- if (length(entry_conv) > 0L) {
    paste(sprintf(' <span class="badge badge-conv">%s</span>', esc(entry_conv)), collapse = "")
  } else ""
  changed_attr <- if (!identical(change$kind, "unchanged")) "true" else "false"
  empty_ret <- isTRUE(is_empty_ret(r))
  empty_attr <- if (empty_ret) "true" else "false"
  empty_badge <- if (empty_ret)
    ' <span class="badge badge-empty" title="result type is empty (bottom) &mdash; inference found no usable return; often a red flag">empty return</span>' else ''
  # The parameters typed `any`: by name in R, by position in C. An older
  # result knows only that there is one.
  any_arg <- isTRUE(has_any_arg(r))
  any_attr <- if (any_arg) "true" else "false"
  any_badge <- if (any_arg) {
    params <- if (is.na(r$any_args)) character() else strsplit(r$any_args, ";", fixed = TRUE)[[1]]
    shown <- if (identical(r$side, "native")) paste("arg", params) else params
    sprintf(' <span class="badge badge-any" title="a parameter typed any in at least one arrow &mdash; inference learned nothing about it">any: %s</span>',
            if (length(shown) == 0L) "argument" else esc(paste(shown, collapse = ", ")))
  } else ''
  # The LLM fallback (tyr's --llm), in whichever run tried it: the gradual
  # one if both did.
  llm_tried <- function(x) !is.null(x) && isTRUE(as.logical(x$llm_tried))
  lr <- if (llm_tried(g)) g else if (llm_tried(r)) r else NULL
  llm_outcome <- if (is.null(lr) || is.na(lr$llm_outcome)) "" else lr$llm_outcome
  llm_badge <- if (is.null(lr)) '' else
    sprintf(' <span class="badge %s" title="the LLM fallback (%s) was asked for a signature after inference failed, in %s mode">LLM: %s</span>',
            if (llm_outcome == "typed") "badge-llm-typed" else "badge-llm-other",
            esc(lr$llm_model), esc(lr$mode),
            esc(switch(llm_outcome, typed = "typed", gave_up = "gave up", error = "error", "?")))
  status_html <- if (identical(status, status_g)) status_badge(status) else
    sprintf('<span class="st-strict">%s</span><span class="st-gradual">%s</span>',
            status_badge(status), status_badge(status_g))
  unbound <- if (isTRUE(!is.na(r$unbound_kind)) && !is.na(r$error_name)) r$error_name else ""
  annotated_badge <- if (isTRUE(as.logical(r$annotated)))
    ' <span class="badge badge-entry" title="checked against a #| signature rather than inferred">annotated</span>' else ''
  # A cpp11/Rcpp routine: typed from the declared C++ types its glue converts
  # from and to, its C++ code not analysed.
  if (identical(getcol(r, "header_kind", NA_character_)[1], "cpp_glue"))
    annotated_badge <- paste0(annotated_badge,
      ' <span class="badge badge-entry" title="cpp11/Rcpp routine typed from the declared C++ types of its generated glue (cpp11.cpp, RcppExports.cpp); its C++ code is not analysed">C++ glue</span>')
  # The fuzzing of this definition (an entry point may be fuzzed under several
  # R names): a data-fuzz attribute for the filter, a badge, and its details.
  fuzz_attr <- if (is.null(fuzz)) "" else sprintf(' data-fuzz="%s"', fuzz_state(fuzz$rows))
  # An id for links to this card (pkg/<pkg>.html#<anchor>).
  if (!is.null(anchor)) fuzz_attr <- paste0(fuzz_attr, sprintf(' id="%s"', esc(anchor)))
  # With an anchor, the name links to the card and a symbol copies that link.
  name_html <- if (is.null(anchor)) esc(name) else
    sprintf('<a class="fn-name" href="#%1$s" title="link to this function">%2$s</a><a class="fn-copy" href="#%1$s" title="copy the link to this function" aria-label="copy the link to this function">#</a>',
            esc(anchor), esc(name))
  hh <- c(hh, sprintf('<div class="func-list" data-side="%s" data-status="%s" data-status-g="%s" data-unbound="%s" data-unbound-kind="%s" data-entry="%s" data-conv="%s" data-name="%s" data-changed="%s" data-empty-ret="%s" data-any-arg="%s" data-llm="%s"%s><h3>%s %s%s%s%s%s%s%s%s%s</h3>',
    esc(r$side), esc(status), esc(status_g), esc(unbound),
    esc(if (nzchar(unbound)) r$unbound_kind else ""),
    entry_attr, esc(conv_attr), esc(tolower(name)), changed_attr, empty_attr, any_attr,
    esc(llm_outcome), fuzz_attr, name_html,
    status_html,
    if (is_entry) ' <span class="badge badge-entry">entry</span>' else '',
    conv_badges,
    annotated_badge,
    change$html,
    empty_badge,
    any_badge,
    llm_badge,
    if (is.null(fuzz)) "" else fuzz_badge(fuzz$rows)))
  if (status %in% c("typed", "fallback")) {
    if (!is.na(r$type_sig) && nzchar(r$type_sig)) {
      hh <- c(hh, sprintf('<div class="type-sig">%s</div>', type_sig_html(r$type_sig)))
    }
  }
  if (status != "typed") {
    if (!is.na(r$error_title) && nzchar(r$error_title)) {
      where <- err_line_html(getcol(r, "error_line")[1], with_source && !is.null(snip))
      hh <- c(hh, sprintf('<div class="error-line">%s%s</div>', esc(r$error_title), where))
    }
    if (nzchar(unbound)) {
      hh <- c(hh, sprintf('<div class="unbound-line">unbound: <code>%s</code> &mdash; %s</div>', esc(unbound),
        switch(r$unbound_kind,
          prelude = "a name the prelude does not declare",
          package = "one of the package&rsquo;s own names, itself untyped",
          native  = "a native symbol tyr could not bind",
          esc(r$unbound_kind))))
    }
    if (!is.na(r$error_detail) && nzchar(r$error_detail)) {
      hh <- c(hh, sprintf('<details class="error-detail"><summary>error detail</summary><pre>%s</pre></details>',
        esc(r$error_detail)))
    }
  }
  # The gradual run, when it saw this definition differently.
  if (!is.null(g) && (!identical(status, status_g) || !identical(r$type_sig, g$type_sig))) {
    body <- if (isTRUE(!is.na(g$type_sig))) sprintf('<div class="type-sig">%s</div>', type_sig_html(g$type_sig))
            else if (isTRUE(!is.na(g$error_title))) sprintf('<div class="error-line">%s%s</div>', esc(g$error_title),
                                                            err_line_html(getcol(g, "error_line")[1], with_source && !is.null(snip)))
            else ""
    hh <- c(hh, sprintf('<details><summary>gradual mode: %s</summary>%s</details>', esc(status_g), body))
  }
  if (!is.null(lr)) {
    num <- function(v) if (is.null(v) || is.na(v)) 0 else as.numeric(v)
    body <- if (llm_outcome == "typed")
      sprintf('<div class="type-sig">%s</div>%s', type_sig_html(lr$llm_type),
              if (isTRUE(!is.na(lr$llm_signature)) && !identical(lr$llm_signature, lr$llm_type))
                sprintf('<div class="llm-meta">checked as <code>%s</code></div>', esc(lr$llm_signature)) else '')
    else if (isTRUE(!is.na(lr$llm_explanation)))
      sprintf('<div class="error-line">%s</div>', esc(lr$llm_explanation))
    else ''
    cost <- llm_cost(lr$llm_model, num(lr$llm_input_tokens), num(lr$llm_output_tokens),
                     num(lr$llm_cache_read_tokens), num(lr$llm_cache_write_tokens))
    meta <- sprintf('<div class="llm-meta">%s &middot; %s mode &middot; %d turns, %d checks &middot; %s &middot; tokens: %d in, %d cache read, %d cache written, %d out%s</div>',
      esc(lr$llm_model), esc(lr$mode), as.integer(num(lr$llm_turns)), as.integer(num(lr$llm_checks)),
      fmt_func_timing(num(lr$llm_elapsed_sec)), as.integer(num(lr$llm_input_tokens)),
      as.integer(num(lr$llm_cache_read_tokens)), as.integer(num(lr$llm_cache_write_tokens)),
      as.integer(num(lr$llm_output_tokens)),
      if (is.na(cost)) "" else sprintf(" &middot; cost %s", fmt_usd(cost)))
    hh <- c(hh, sprintf('<details class="llm-detail"%s><summary>LLM fallback: %s</summary>%s%s</details>',
      if (llm_outcome == "typed") " open" else "",
      esc(switch(llm_outcome, typed = "typed", gave_up = "gave up", error = "error", "?")), body, meta))
  }
  if (!is.na(r$timing_sec)) {
    hh <- c(hh, sprintf('<div class="timing">timing: %s</div>', fmt_func_timing(r$timing_sec)))
  }
  if (!is.null(fuzz)) {
    for (k in seq_len(nrow(fuzz$rows))) {
      fr <- fuzz$rows[k, ]
      s <- fuzz$samples[fuzz$samples$def == fr$def & fuzz$samples$kind == fr$kind, , drop = FALSE]
      hh <- c(hh, fuzz_details(fr, s[order(as.integer(s$id)), , drop = FALSE],
                               show_name = fr$def != name,
                               show_type = !identical(fr$type, r$type_sig)))
    }
  }
  if (with_source) {
    if (is.null(snip)) {
      hh <- c(hh, sprintf('<div class="source-meta"><em>(definition not located in %s)</em></div>',
                          if (r$side == "r") "R/" else "src/"))
    } else {
      # Highlight where the error is: strict's line in red, gradual's (when
      # it fails elsewhere) in amber.
      n_snip <- length(strsplit(snip$snippet, "\n", fixed = TRUE)[[1]])
      offset <- function(l) {
        l <- suppressWarnings(as.integer(l))
        if (length(l) != 1L || is.na(l)) return(NA_integer_)
        k <- l - snip$line
        if (k >= 0L && k < n_snip) k else NA_integer_
      }
      k_s <- if (status != "typed") offset(getcol(r, "error_line")[1]) else NA_integer_
      k_g <- if (!is.null(g) && !identical(status_g, "typed")) offset(getcol(g, "error_line")[1]) else NA_integer_
      if (identical(k_g, k_s)) k_g <- NA_integer_
      bands <- c(if (!is.na(k_s)) c(k_s, "rgba(220, 38, 38, .16)"),
                 if (!is.na(k_g)) c(k_g, "rgba(245, 158, 11, .22)"))
      pre_attr <- ""
      if (length(bands)) {
        ks <- bands[c(TRUE, FALSE)]; cols <- bands[c(FALSE, TRUE)]
        pre_attr <- sprintf(' data-err-k="%s" style="background-image: %s; background-size: %s; background-position: %s;"',
          ks[1],
          paste(sprintf("linear-gradient(%s, %s)", cols, cols), collapse = ", "),
          paste(rep("100% 1.4em", length(ks)), collapse = ", "),
          paste(sprintf("0 calc(.5rem + %s * 1.4em)", ks), collapse = ", "))
      }
      where_meta <- if (length(bands)) sprintf(' &middot; error at line %s', paste(as.integer(ks) + snip$line, collapse = ", ")) else ""
      hh <- c(hh, sprintf('<details class="source-details"><summary>source</summary><pre class="source language-%s%s"%s><code class="language-%s">%s</code></pre><div class="source-meta">%s:%d%s</div></details>',
        snip$lang, if (length(bands)) " has-err" else "", pre_attr,
        snip$lang, esc(snip$snippet), esc(snip$file), snip$line, where_meta))
    }
  }
  hh <- c(hh, '</div>')
  paste(hh, collapse = "")
}

# ===== Function of the day =====
# The candidates of .github/workflows/function-of-the-day.yml, written to
# fotd.json: the R definitions whose name is defined once in their package,
# typed (not by an annotation) in both modes, with a non-empty result, and
# defined by a `function` (not an alias), with their source and a link to
# their card.
r_anchor <- function(name) paste0("r-", gsub("[^A-Za-z0-9._-]", "_", name))
c_anchor <- function(name) paste0("c-", gsub("[^A-Za-z0-9._-]", "_", name))
fotd_env <- new.env(parent = emptyenv())
fotd_env$functions <- list()
package_version <- function(pkg) {
  d <- file.path(sources_root, pkg, "DESCRIPTION")
  if (!file.exists(d)) return(NA_character_)
  v <- tryCatch(read.dcf(d, fields = "Version")[1, 1], error = function(e) NA_character_)
  unname(v)
}
# The native functions an R definition calls (its `natives` column: the R
# symbols, e.g. C_foo, mapped to C names by entry_points.csv), with their type
# and source when the package's C code has them.
fotd_natives <- function(pkg, r, native_rows) {
  nat <- r[["natives"]]
  syms <- strsplit(if (is.null(nat) || is.na(nat)) "" else nat, ";", fixed = TRUE)[[1]]
  syms <- unique(trimws(syms[nzchar(trimws(syms))]))
  ep <- if (!is.null(entry_points_df)) entry_points_df[entry_points_df$package == pkg, , drop = FALSE]
  lapply(syms, function(s) {
    c_name <- if (!is.null(ep) && s %in% ep$r_name) ep$symbol[match(s, ep$r_name)] else s
    n <- native_rows[native_rows$function_name == c_name, , drop = FALSE]
    snip <- source_snippet(pkg, c_name)
    list(r_name = s, name = c_name,
         status = if (nrow(n)) n$status[1] else NULL,
         type = if (nrow(n) && n$status[1] == "typed" && !is.na(n$type_sig[1])) n$type_sig[1] else NULL,
         file = if (nrow(n) && !is.na(n$file[1])) n$file[1] else NULL,
         line = if (!is.null(snip)) as.integer(snip$line) else NULL,
         lang = if (!is.null(snip)) snip$lang else "c",
         source = if (!is.null(snip)) snip$snippet else NULL)
  })
}
fotd_add <- function(pkg, r, g, snip, anchor, native_rows) {
  typed <- function(x) !is.null(x) && identical(x$status, "typed") &&
    !isTRUE(as.logical(x$annotated)) && !isTRUE(is_empty_ret(x)) &&
    !is.na(x$type_sig) && nzchar(x$type_sig)
  if (!typed(r) || !typed(g) || is.null(snip)) return(invisible())
  # A function written here, not an alias (`f <- g`).
  if (!grepl("function\\s*\\(|\\\\\\(", snip$snippet)) return(invisible())
  mode <- function(x) list(type = x$type_sig, timing_sec = suppressWarnings(as.numeric(x$timing_sec)))
  fotd_env$functions[[length(fotd_env$functions) + 1L]] <- list(
    package = pkg, version = package_version(pkg), name = r$function_name,
    file = r$file, line = as.integer(r$line),
    page = sprintf("pkg/%s.html#%s", pkg, anchor),
    strict = mode(r), gradual = mode(g), source = snip$snippet,
    natives = fotd_natives(pkg, r, native_rows))
}
# The CI run this dashboard comes from, if any.
fotd_run_url <- function() {
  e <- Sys.getenv(c("GITHUB_SERVER_URL", "GITHUB_REPOSITORY", "GITHUB_RUN_ID"))
  if (all(nzchar(e))) paste(e[1], e[2], "actions/runs", e[3], sep = "/") else NULL
}

STATUS_ORDER <- c("typed", "fallback", "untypeable", "timeout", "skipped", "unknown", "internal")

write_package_page <- function(pkg) {
  si <- match(pkg, summary_df$package)
  if (is.na(si)) return(invisible(NULL))
  here   <- functions_df[functions_df$package == pkg, , drop = FALSE]
  rows   <- here[here$side == "native" & here$mode == "strict", , drop = FALSE]
  r_rows <- here[here$side == "r" & here$mode == "strict", , drop = FALSE]
  g_by_key <- here[here$side == "r" & here$mode == "gradual", , drop = FALSE]
  g_by_key <- split(g_by_key, g_by_key$key)
  has_r <- nrow(r_rows) > 0L
  has_llm <- any(as.logical(getcol(here, "llm_tried", FALSE)) %in% TRUE)

  # Entry points: tyr lists them in entry_points.csv; NativeSem printed them.
  ep_tbl <- if (!is.null(entry_points_df)) {
    e <- entry_points_df[entry_points_df$package == pkg, , drop = FALSE]
    data.frame(name = e$symbol, convention = sprintf(".%s", e$convention), stringsAsFactors = FALSE)
  } else parse_ep_table(file.path(raw_dir, paste0(pkg, ".out")))
  ep_set <- unique(ep_tbl$name)
  ep_missing <- setdiff(ep_set, rows$function_name)
  has_native <- nrow(rows) > 0L || length(ep_missing) > 0L

  have_baseline <- !is.null(b_status_by_key)
  base_status_for <- function(key) {
    if (!have_baseline) return(NA_character_)
    # b_status_by_key is a named character vector, so `[[` on an absent key
    # errors ("subscript out of bounds") rather than returning NULL. Functions
    # newly reached by the call graph won't be in the baseline, so guard the key.
    if (!(key %in% names(b_status_by_key))) return(NA_character_)
    unname(b_status_by_key[[key]])
  }
  # Definitions present in the baseline for this package but absent now.
  # Exclude entry points already rendered as 'unknown' (ep_missing) so cards
  # don't double up and the counts stay accurate.
  gone_of <- function(side, current) {
    if (!have_baseline) return(functions_df[0, , drop = FALSE])
    b_here <- b_functions_df[b_functions_df$package == pkg &
                             b_functions_df$side == side & b_functions_df$mode == "strict", , drop = FALSE]
    b_here <- b_here[!(b_here$key %in% current$key) & !(b_here$function_name %in% ep_missing), , drop = FALSE]
    b_here[order(b_here$function_name), , drop = FALSE]
  }
  gone   <- gone_of("native", rows)
  r_gone <- gone_of("r", r_rows)

  n_native_cards <- nrow(rows) + length(ep_missing) + nrow(gone)
  n_r_cards <- nrow(r_rows) + nrow(r_gone)
  total_cards <- n_native_cards + n_r_cards

  subtitle <- sprintf('%d functions analysed &middot; %d typed &middot; %d untypeable &middot; %d timed out &middot; %d entry points (%d typed)',
    nat$n[si], nat$typed[si], nat$untypeable[si], nat$timeout[si], nat$ep[si], nat$ep_typed[si])
  if (HAVE_R) {
    subtitle <- sprintf('%s &middot; R: %s definitions, %s typed strict, %s gradual, prelude debt %s',
      if (has_native) paste("native:", subtitle) else "no native code",
      rs$n[si], rs$typed[si], rs$g_typed[si], rs$unbound_prelude[si])
  }

  # Fuzzing: the rows of this package, looked up by card.
  pkg_fuzz <- if (HAVE_FUZZ) fuzz_df[fuzz_df$package == pkg, , drop = FALSE] else NULL
  has_fuzz <- NROW(pkg_fuzz) > 0L
  pkg_samples <- if (has_fuzz) fuzz_samples_df[fuzz_samples_df$package == pkg, , drop = FALSE] else NULL
  fuzz_for <- function(card, side) {
    if (!has_fuzz) return(NULL)
    fr <- pkg_fuzz[pkg_fuzz$card == card & pkg_fuzz$kind == side, , drop = FALSE]
    if (nrow(fr) == 0L) NULL else list(rows = fr, samples = pkg_samples)
  }
  if (HAVE_FUZZ && fz$fuzzed[si]) {
    subtitle <- paste0(subtitle, if (is.na(fz$defs[si])) " &middot; fuzzing: no report (run killed)" else
      sprintf(' &middot; fuzzing: %d definitions, %d unsound, %d accept calls outside their domain',
              as.integer(fz$defs[si]), as.integer(fz$unsound[si]), as.integer(fz$accepted[si])))
  }

  ph <- character()
  ph <- c(ph, '<!DOCTYPE html>',
    '<html lang="en"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    sprintf('<title>%s &middot; r-typing</title>', esc(pkg)),
    common_style(),
    prism_head("../"),
    '</head><body>',
    '<a href="../index.html" class="back-link">&larr; all packages</a>',
    sprintf('<h1>%s<span class="r">%s</span></h1>', tyr_logo("../"), esc(pkg)),
    sprintf('<p class="subtitle">%s%s</p>', subtitle, checker_version_html()),
    checker_status_html())
  if (HAVE_R) ph <- c(ph, funnel_html(funnel_counts(si)))
  if (!HAVE_R) ph <- c(ph, sprintf('<h2>Functions <small>%d</small></h2>', total_cards))

  # Filter toolbar. Status boxes for every status present; side and mode
  # switches only where the page has both.
  statuses <- unique(c(rows$status, r_rows$status,
                       unlist(lapply(g_by_key, function(g) g$status), use.names = FALSE)))
  statuses <- c(intersect(STATUS_ORDER, statuses), sort(setdiff(statuses, STATUS_ORDER)))
  if (!HAVE_R) statuses <- union(c("typed", "untypeable", "timeout"), statuses)
  status_boxes <- vapply(statuses, function(s)
    sprintf('<label><input type="checkbox" data-status-box="%s" checked> %s</label>', esc(s), esc(s)),
    character(1))
  radio <- function(name, legend, values, labels) sprintf('<fieldset><legend>%s</legend>%s</fieldset>', legend,
    paste(sprintf('<label><input type="radio" name="%s" value="%s"%s> %s</label>', name, values,
                  ifelse(seq_along(values) == 1L, " checked", ""), labels), collapse = ""))
  ph <- c(ph,
    '<div class="filters">',
    if (has_native && has_r) radio("side", "side", c("all", "native", "r"), c("all", "native", "R")) else '',
    if (has_r) radio("mode", "mode", c("strict", "gradual"), c("strict", "gradual")) else '',
    if (has_native) '<label><input type="checkbox" id="flt-ep"> Entry points only</label>' else '',
    paste(status_boxes, collapse = ""),
    if (have_baseline) '<label><input type="checkbox" id="flt-changed"> changed only</label>' else '',
    '<label><input type="checkbox" id="flt-empty"> empty return only</label>',
    '<label title="a parameter typed any in at least one arrow"><input type="checkbox" id="flt-any"> argument typed any</label>',
    if (has_llm) '<label title="definitions the LLM fallback was asked about"><input type="checkbox" id="flt-llm"> LLM tried only</label>' else '',
    if (has_fuzz) c('<label title="unsound, accepting calls outside the domain, or crashing"><input type="checkbox" id="flt-fuzz"> fuzzing findings only</label>',
                    '<span class="filter-chip" id="flt-fuzz-name" hidden></span>'),
    '<span class="filter-chip" id="flt-unbound" hidden></span>',
    '<input type="search" id="flt-name" placeholder="name…">',
    sprintf('<span class="count"><span id="flt-count">%d</span> / %d</span>', total_cards, total_cards),
    '</div>')

  baseline_change <- function(r) if (have_baseline)
    change_info(r$status, base_status_for(r$key)) else list(kind = "unchanged", html = "")
  # A native function leaving a package whose scope moved was dropped from the
  # analysis, not lost: neutral rather than red.
  gone_card <- function(g, side) {
    dropped <- side == "native" && scope_moved(pkg)
    sprintf(
      '<div class="func-list" data-side="%s" data-status="gone" data-entry="%s" data-conv="" data-name="%s" data-changed="true" data-empty-ret="false" data-any-arg="false"><h3>%s <span class="badge %s">%s</span></h3><div class="error-line">was <strong>%s</strong> in the baseline; %s</div></div>',
      side, if (g$function_name %in% ep_set) "true" else "false", esc(tolower(g$function_name)),
      esc(g$function_name),
      if (dropped) "badge-change-neutral" else "badge-change-bad", if (dropped) "not analysed" else "gone",
      esc(g$status),
      if (dropped) "the set of analysed C functions changed and no longer includes it"
      else "no longer typed/reached in this run")
  }

  if (total_cards == 0) {
    ph <- c(ph, '<p class="na">No functions recorded.</p>')
  }
  if (has_native) {
    if (HAVE_R) ph <- c(ph, sprintf('<section data-section="native"><h2>Native functions <small>%d</small></h2>', n_native_cards))
    if (nrow(rows) > 0) {
      ord <- order(match(rows$status, STATUS_ORDER), rows$function_name)
      rows <- rows[ord, , drop = FALSE]
      # As for R definitions, a name that identifies its card gets an anchor.
      unique_c <- !(rows$function_name %in% rows$function_name[duplicated(rows$function_name)])
      for (i in seq_len(nrow(rows))) {
        r <- rows[i, ]
        is_ep <- r$function_name %in% ep_set
        ph <- c(ph, render_function_block(pkg, r,
          is_entry = is_ep,
          entry_conv = if (is_ep) ep_conv_for(ep_tbl, r$function_name) else character(),
          snip = source_snippet(pkg, r$function_name),
          change = baseline_change(r), fuzz = fuzz_for(r$function_name, "native"),
          anchor = if (unique_c[i]) c_anchor(r$function_name)))
      }
    }
    # Functions that existed in the baseline but are gone now (status change:
    # disappeared). Rendered as lightweight cards so the "changed only" filter
    # surfaces regressions in coverage.
    for (j in seq_len(nrow(gone))) ph <- c(ph, gone_card(gone[j, ], "native"))
    # Entry points the R code reaches with no definition among the native
    # functions: rendered as 'unknown' cards.
    for (nm in ep_missing) {
      convs <- ep_conv_for(ep_tbl, nm)
      conv_attr <- paste(convs, collapse = ",")
      conv_badges <- paste(sprintf(' <span class="badge badge-conv">%s</span>', esc(convs)), collapse = "")
      ph <- c(ph, sprintf(
        '<div class="func-list" data-side="native" data-status="unknown" data-entry="true" data-conv="%s" data-name="%s" data-changed="false" data-empty-ret="false" data-any-arg="false"><h3>%s <span class="badge">unknown</span> <span class="badge badge-entry">entry</span>%s</h3><div class="error-line">%s</div></div>',
        esc(conv_attr), esc(tolower(nm)), esc(nm), conv_badges,
        if (!is.null(entry_points_df)) "called from R, but not defined in src/ (registered under another name, generated, or defined in a dependency)"
        else "no record in functions.csv (likely the entry point itself was filtered)"))
    }
    if (HAVE_R) ph <- c(ph, '</section>')
  }
  if (has_r) {
    ph <- c(ph, sprintf('<section data-section="r"><h2>R definitions <small>%d</small></h2>', n_r_cards))
    # In the order Rsem checked them, one group per file. A definition's
    # source runs up to the next definition of its file.
    next_line <- ave(r_rows$line, r_rows$file, FUN = function(l) {
      s <- sort(unique(l[!is.na(l)]))
      vapply(l, function(x) { n <- s[s > x]; if (length(n)) n[1] else NA_real_ }, numeric(1))
    })
    # A name defined once in the package identifies its card: it gets an
    # anchor, and can be the function of the day.
    unique_name <- !(r_rows$function_name %in% r_rows$function_name[duplicated(r_rows$function_name)])
    for (f in unique(r_rows$file)) {
      ph <- c(ph, sprintf('<div class="file-group"><div class="file-head">%s</div>', esc(f)))
      for (i in which(r_rows$file == f)) {
        r <- r_rows[i, ]
        g <- g_by_key[[gradual_key(r$key)]]
        snip <- r_snippet(pkg, r$file, r$line, next_line[i])
        anchor <- if (unique_name[i] && !isTRUE(as.logical(r$anonymous))) r_anchor(r$function_name)
        ph <- c(ph, render_function_block(pkg, r, g = g, snip = snip,
          change = baseline_change(r), fuzz = fuzz_for(r$function_name, "r"), anchor = anchor))
        if (!is.null(anchor)) fotd_add(pkg, r, g, snip, anchor, rows)
      }
      ph <- c(ph, '</div>')
    }
    for (j in seq_len(nrow(r_gone))) ph <- c(ph, gone_card(r_gone[j, ], "r"))
    ph <- c(ph, '</section>')
  }

  ph <- c(ph, '<footer><a href="../index.html">&larr; all packages</a></footer>',
    '<script>',
    '// Error lines: opening a source scrolls to the highlighted line; "(line N)"',
    '// opens the source.',
    '(function () {',
    '  const toErr = pre => {',
    '    const k = parseInt(pre.dataset.errK, 10);',
    '    if (isNaN(k)) return;',
    '    pre.scrollTop = Math.max(0, (k - 3) * parseFloat(getComputedStyle(pre).lineHeight));',
    '  };',
    '  document.querySelectorAll("details.source-details").forEach(d => {',
    '    const pre = d.querySelector("pre.has-err");',
    '    if (pre) d.addEventListener("toggle", () => { if (d.open) toErr(pre); });',
    '  });',
    '  document.querySelectorAll("a.err-goto").forEach(a => a.addEventListener("click", e => {',
    '    e.preventDefault();',
    '    const d = a.closest(".func-list").querySelector("details.source-details");',
    '    if (!d) return;',
    '    d.open = true;',
    '    const pre = d.querySelector("pre.has-err");',
    '    if (pre) toErr(pre);',
    '    d.scrollIntoView({ block: "nearest", behavior: "smooth" });',
    '  }));',
    '})();',
    '// The # next to a function name copies the link to its card.',
    'document.querySelectorAll("a.fn-copy").forEach(a => a.addEventListener("click", e => {',
    '  e.preventDefault();',
    '  history.replaceState(null, "", a.getAttribute("href"));',
    '  const done = () => { a.classList.add("copied"); setTimeout(() => a.classList.remove("copied"), 1500); };',
    '  // Without clipboard access, the link is left in the address bar.',
    '  if (navigator.clipboard) navigator.clipboard.writeText(location.href).then(done, () => {});',
    '}));',
    '(function () {',
    '  const ep = document.getElementById("flt-ep"); // null without native code',
    '  const stat = {};',
    '  document.querySelectorAll("input[data-status-box]").forEach(b => { stat[b.dataset.statusBox] = b; });',
    '  const changedOnly = document.getElementById("flt-changed"); // null when no baseline',
    '  const emptyOnly = document.getElementById("flt-empty");',
    '  const anyOnly = document.getElementById("flt-any");',
    '  const llmOnly = document.getElementById("flt-llm");',
    '  const nameInput = document.getElementById("flt-name");',
    '  const unboundChip = document.getElementById("flt-unbound");',
    '  const cards = document.querySelectorAll(".func-list[data-status]");',
    '  const groups = document.querySelectorAll(".file-group, section[data-section]");',
    '  const counter = document.getElementById("flt-count");',
    '  const radio = name => { const r = document.querySelector(`input[name="${name}"]:checked`); return r ? r.value : null; };',
    '  // #empty: empty returns only. #any: a parameter typed any only.',
    '  // #unbound: blocked by a prelude gap;',
    '  // #unbound=<name>: blocked by that name (links from the index page).',
    '  let unbound = null;',
    '  if (location.hash === "#empty" && emptyOnly) emptyOnly.checked = true;',
    '  if (location.hash === "#any" && anyOnly) anyOnly.checked = true;',
    '  if (location.hash === "#llm" && llmOnly) {',
    '    llmOnly.checked = true;',
    '    // The fallback runs in gradual mode by default.',
    '    const g = document.querySelector("input[name=mode][value=gradual]");',
    '    if (g) g.checked = true;',
    '  }',
    '  if (location.hash.startsWith("#unbound")) {',
    '    const eq = location.hash.indexOf("=");',
    '    unbound = { name: eq < 0 ? null : decodeURIComponent(location.hash.slice(eq + 1)) };',
    '    unboundChip.innerHTML = "";',
    '    unboundChip.append(unbound.name ? "blocked by " : "blocked by a prelude gap");',
    '    if (unbound.name) { const c = document.createElement("code"); c.textContent = unbound.name; unboundChip.append(c); }',
    '    const x = document.createElement("button"); x.textContent = " ×"; x.title = "clear";',
    '    x.addEventListener("click", () => { unbound = null; unboundChip.hidden = true; history.replaceState(null, "", location.pathname); apply(); });',
    '    unboundChip.append(x); unboundChip.hidden = false;',
    '  }',
    if (has_fuzz) c(
    '  // #fuzz: fuzzing findings only. #fuzz=<name>: the card of that definition',
    '  // (links from the index page).',
    '  const fuzzOnly = document.getElementById("flt-fuzz");',
    '  const fuzzChip = document.getElementById("flt-fuzz-name");',
    '  let fuzzName = null;',
    '  if (location.hash === "#fuzz") fuzzOnly.checked = true;',
    '  if (location.hash.startsWith("#fuzz=")) {',
    '    fuzzName = decodeURIComponent(location.hash.slice(6)).toLowerCase();',
    '    const c = document.createElement("code"); c.textContent = fuzzName;',
    '    const x = document.createElement("button"); x.textContent = " ×"; x.title = "clear";',
    '    x.addEventListener("click", () => { fuzzName = null; fuzzChip.hidden = true; history.replaceState(null, "", location.pathname); apply(); });',
    '    fuzzChip.append("fuzzing of ", c, x); fuzzChip.hidden = false;',
    '  }'),
    '  function apply() {',
    '    const side = radio("side") || "all";',
    '    const gradual = radio("mode") === "gradual";',
    '    document.body.classList.toggle("mode-gradual", gradual);',
    '    const epOnly = ep && ep.checked;',
    '    const wantChanged = changedOnly && changedOnly.checked;',
    '    const wantEmpty = emptyOnly && emptyOnly.checked;',
    '    const wantAny = anyOnly && anyOnly.checked;',
    '    const wantLlm = llmOnly && llmOnly.checked;',
    '    const q = (nameInput.value || "").toLowerCase();',
    '    let visible = 0;',
    '    cards.forEach(c => {',
    '      const s = gradual && c.dataset.statusG ? c.dataset.statusG : c.dataset.status;',
    '      const box = stat[s];',
    '      const okSide = side === "all" || c.dataset.side === side;',
    '      const okEp = !epOnly || c.dataset.entry === "true";',
    '      // A status without a checkbox (gone, unknown) is never filtered out.',
    '      const okStat = !box || box.checked;',
    '      const okChanged = !wantChanged || c.dataset.changed === "true";',
    '      const okEmpty = !wantEmpty || c.dataset.emptyRet === "true";',
    '      const okAny = (!wantAny || c.dataset.anyArg === "true") && (!wantLlm || !!c.dataset.llm);',
    '      const okUnbound = !unbound || (unbound.name ? c.dataset.unbound === unbound.name : c.dataset.unboundKind === "prelude");',
    '      const okName = !q || c.dataset.name.indexOf(q) !== -1;',
    if (has_fuzz) c(
    '      const okFuzz = (!fuzzOnly.checked || ["unsound", "accepts", "crash"].includes(c.dataset.fuzz)) &&',
    '        (!fuzzName || (c.dataset.name === fuzzName && c.dataset.fuzz));',
    '      const show = okSide && okEp && okStat && okChanged && okEmpty && okAny && okUnbound && okName && okFuzz;')
    else '      const show = okSide && okEp && okStat && okChanged && okEmpty && okAny && okUnbound && okName;',
    '      c.style.display = show ? "" : "none";',
    '      if (show) visible++;',
    '    });',
    '    // Hide a file or a section once none of its cards is left.',
    '    groups.forEach(g => {',
    '      const any = Array.from(g.querySelectorAll(".func-list")).some(c => c.style.display !== "none");',
    '      g.style.display = any ? "" : "none";',
    '    });',
    '    counter.textContent = visible;',
    '  }',
    '  document.querySelectorAll(".filters input:not([type=search])")',
    '    .forEach(el => el.addEventListener("change", apply));',
    '  nameInput.addEventListener("input", apply);',
    '  apply();',
    '})();',
    '</script>',
    prism_script("../"),
    '</body></html>')

  writeLines(ph, file.path(pkg_dir, paste0(pkg, ".html")))
}

for (pkg in summary_df$package) {
  tryCatch(write_package_page(pkg), error = function(e) {
    message(sprintf("failed to write detail page for %s: %s", pkg, conditionMessage(e)))
  })
}
cat(sprintf("Wrote %d per-package pages to %s/\n", nrow(summary_df), pkg_dir))

if (requireNamespace("jsonlite", quietly = TRUE)) {
  fotd_out <- file.path(dirname(output_file), "fotd.json")
  jsonlite::write_json(list(
      checker_version = checker_meta$version,
      run_url = fotd_run_url(),
      functions = unname(as.list(fotd_env$functions))),
    fotd_out, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  cat(sprintf("Wrote %d function-of-the-day candidates to %s\n", length(fotd_env$functions), fotd_out))
}

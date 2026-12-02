#!/usr/bin/env Rscript
#
# Timing study of the vignette "New features in causaleffect 1.4.0"
#
# This script replicates the simulation study of the section "Performance" of
# the vignette and its Table "tab:timing". It generates the 180 random queries
# of the study, 60 on random ADMGs of 6, 8 and 10 vertices each, identifies
# every query with causal_effect() without and with simplification, and
# reports the total time by graph size for these configurations:
#
#   old     causaleffect 1.3.17, the last version that used igraph only
#           (commit b6c894c of https://github.com/santikka/causaleffect),
#           with igraph graphs as input
#   base    causaleffect 1.4.0 with options(causaleffect.backend = "base"),
#           with graphs given as character strings
#   igraph  causaleffect 1.4.0 with options(causaleffect.backend = "igraph"),
#           with igraph graphs as input
#   caugi   causaleffect 1.4.0 with options(causaleffect.backend = "caugi"),
#           with caugi graphs as input
#
# Each configuration runs in a fresh R process, one after the other, so that
# the two versions of the package do not conflict and every configuration
# starts from the same state. A configuration whose requirements are missing
# is skipped and marked as such in the output: igraph is needed for "old" and
# "igraph", and caugi 1.4.0 or later for "caugi".
#
# causaleffect 1.4.0 must be installed. Version 1.3.17 is installed into a
# separate library (by default <out>/lib-1.3.17), from GitHub or from a local
# copy of its sources given with --old-source, and reused on later runs. It
# calls igraph::subgraph_from_edges(), which older versions of igraph, such as
# 1.6.0, lack. With such a version, the script adds a compatibility function
# to the sources of 1.3.17 before installing them, as was done for the
# published table, which was measured with igraph 1.6.0.
#
# The queries depend only on the seed, as the script fixes the random number
# generators. The times depend on the computer, but their ratios should be
# close to those of the vignette. By default, the first query is identified
# once before the timing, so that one-time costs such as loading code are not
# counted. The published table was measured without this warm-up, and its
# total for 1.3.17 on 6 vertices includes about half a second spent in the
# first query; use --no-warmup to repeat that procedure exactly. Run the
# script with --help for its options.

# Settings ---------------------------------------------------------------------

help_text <- "
Usage: Rscript new-features-timing.R [options]

Options:
  --out=DIR          directory for the results (default: timing-results)
  --configs=LIST     comma-separated configurations to run, among old, base,
                     igraph and caugi (default: all four)
  --new-lib=DIR      library that contains causaleffect 1.4.0 (default: the
                     library paths of R)
  --old-lib=DIR      library for causaleffect 1.3.17, where it is installed
                     if it is not there yet (default: <out>/lib-1.3.17)
  --old-source=PATH  sources of causaleffect 1.3.17 as a .tar.gz file or a
                     directory (default: downloaded from GitHub)
  --reps=R           time every query R times and use the median time
                     (default: 1, as in the vignette)
  --seed=S           seed of the random queries (default: 99, as in the
                     vignette)
  --no-warmup        do not identify the first query once before timing
  --help             show this message

Output in the directory --out:
  timing-table.tex   the table of the vignette, with a column for caugi
  summary.txt        the table, the numbers quoted in the vignette and the
                     checks of the results
  results.csv        the times and expressions of every query
  results.rds        the same, with the queries and the session details
  log-<config>.txt   the output of the R process of each configuration
"

old_commit <- "b6c894c3f2e41f5d0fb9de3e76bce6a7e70a3256"
old_url <- paste0(
  "https://github.com/santikka/causaleffect/archive/",
  old_commit,
  ".tar.gz"
)

configs <- data.frame(
  id = c("old", "base", "igraph", "caugi"),
  label = c("1.3.17", "1.4.0, base R", "1.4.0, igraph", "1.4.0, caugi"),
  version = c("1.3.17", "1.4.0", "1.4.0", "1.4.0"),
  backend = c(NA, "base", "igraph", "caugi"),
  input = c("igraph", "string", "igraph", "caugi")
)

sizes <- c(6, 8, 10)
queries_per_size <- 60

# Published totals of Table "tab:timing" (R 4.3.3, igraph 1.6.0).
published <- matrix(
  c(
    1.26, 0.16, 0.26,
    0.95, 0.12, 0.32,
    0.91, 0.13, 0.23,
    1.60, 0.21, 0.30,
    4.31, 0.17, 0.38,
    10.94, 0.20, 0.31
  ),
  ncol = 3,
  byrow = TRUE,
  dimnames = list(NULL, c("old", "base", "igraph"))
)

# Options ----------------------------------------------------------------------

parse_args <- function(args) {
  opts <- list(
    out = "timing-results",
    configs = paste(configs$id, collapse = ","),
    new_lib = NULL,
    old_lib = NULL,
    old_source = NULL,
    reps = "1",
    seed = "99",
    warmup = TRUE
  )
  valued <- c(
    "out", "configs", "new_lib", "old_lib", "old_source", "reps", "seed"
  )
  for (arg in args) {
    if (arg %in% c("--help", "-h")) {
      cat(help_text)
      quit(save = "no", status = 0)
    }
    if (arg == "--no-warmup") {
      opts$warmup <- FALSE
      next
    }
    m <- regmatches(arg, regexec("^--([a-z-]+)=(.+)$", arg))[[1]]
    key <- if (length(m) == 3L) gsub("-", "_", m[2]) else ""
    if (!(key %in% valued)) {
      stop(
        "Unknown argument '", arg, "'. Run with --help for the options.",
        call. = FALSE
      )
    }
    opts[[key]] <- m[3]
  }
  opts$configs <- trimws(strsplit(opts$configs, ",", fixed = TRUE)[[1]])
  unknown <- setdiff(opts$configs, configs$id)
  if (length(unknown) > 0L) {
    stop(
      "Unknown configurations: ", toString(unknown), ". Use ",
      toString(configs$id), ".",
      call. = FALSE
    )
  }
  for (key in c("reps", "seed")) {
    value <- suppressWarnings(as.integer(opts[[key]]))
    if (is.na(value) || value < 1L) {
      stop("--", key, " must be a positive integer.", call. = FALSE)
    }
    opts[[key]] <- value
  }
  dir.create(opts$out, recursive = TRUE, showWarnings = FALSE)
  opts$out <- normalizePath(opts$out)
  if (is.null(opts$old_lib)) {
    opts$old_lib <- file.path(opts$out, "lib-1.3.17")
  }
  opts$old_lib <- normalizePath(opts$old_lib, mustWork = FALSE)
  if (!is.null(opts$new_lib)) {
    opts$new_lib <- normalizePath(opts$new_lib, mustWork = TRUE)
  }
  if (!is.null(opts$old_source)) {
    opts$old_source <- normalizePath(opts$old_source, mustWork = TRUE)
  }
  opts
}

# Queries ----------------------------------------------------------------------

# A random ADMG on the vertices v1, ..., vn. Each pair of vertices vi, vj with
# i < j is joined by a directed edge vi -> vj with probability `p_directed`
# and, independently, by a bidirected edge with probability `p_bidirected`.
# The vertices are listed in a random order, which breaks the ties of the
# topological order.
random_admg <- function(n, p_directed, p_bidirected) {
  v <- paste0("v", seq_len(n))
  pairs <- utils::combn(v, 2)
  directed <- pairs[, stats::runif(ncol(pairs)) < p_directed, drop = FALSE]
  bidirected <- pairs[, stats::runif(ncol(pairs)) < p_bidirected, drop = FALSE]
  list(
    nodes = sample(v),
    from = directed[1, ],
    to = directed[2, ],
    bi_from = bidirected[1, ],
    bi_to = bidirected[2, ]
  )
}

# The queries of the study: for each graph, one or two outcomes `y`, one or
# two intervened variables `x` and, with probability 0.3, a conditioning
# variable `z`.
make_queries <- function(seed) {
  set.seed(
    seed,
    kind = "Mersenne-Twister",
    normal.kind = "Inversion",
    sample.kind = "Rejection"
  )
  queries <- list()
  for (n in sizes) {
    for (k in seq_len(queries_per_size)) {
      g <- random_admg(n, p_directed = 0.4, p_bidirected = 0.2)
      v <- sample(g$nodes)
      y <- v[seq_len(sample(1:2, 1))]
      x <- v[length(y) + seq_len(sample(1:2, 1))]
      rest <- setdiff(v, c(y, x))
      z <- if (stats::runif(1) < 0.3) rest[1] else character(0)
      queries[[length(queries) + 1L]] <- list(
        n = n,
        g = g,
        y = y,
        x = x,
        z = z
      )
    }
  }
  queries
}

# Worker -----------------------------------------------------------------------

# Times the queries of `job` for one configuration. Runs in its own R process
# (see run_config()), so it uses no other function of this script.
time_config <- function(job) {
  .libPaths(unique(c(job$lib_paths, .libPaths())))
  config <- job$config
  suppressPackageStartupMessages(library(causaleffect))
  version <- utils::packageVersion("causaleffect")
  old <- identical(config$version, "1.3.17")
  if (old && version != "1.3.17") {
    stop("Expected causaleffect 1.3.17, found ", version, ".", call. = FALSE)
  }
  if (!old && version < "1.4.0") {
    stop(
      "Expected causaleffect 1.4.0 or later, found ", version, ".",
      call. = FALSE
    )
  }
  if (!old) {
    options(causaleffect.backend = config$backend)
  }
  as_graph <- switch(
    config$input,
    string = function(g) {
      paste(
        c(
          g$nodes,
          paste(g$from, "->", g$to, recycle0 = TRUE),
          paste(g$bi_from, "<->", g$bi_to, recycle0 = TRUE)
        ),
        collapse = "\n"
      )
    },
    igraph = function(g) {
      # A bidirected edge is a pair of reciprocal edges with the description
      # "U", the syntax of causaleffect for igraph graphs.
      edges <- data.frame(
        from = c(g$from, g$bi_from, g$bi_to),
        to = c(g$to, g$bi_to, g$bi_from),
        description = c(
          rep(NA_character_, length(g$from)),
          rep("U", 2L * length(g$bi_from))
        )
      )
      vertices <- data.frame(name = g$nodes, description = NA_character_)
      igraph::graph_from_data_frame(edges, directed = TRUE, vertices = vertices)
    },
    caugi = function(g) {
      caugi::caugi(
        from = c(g$from, g$bi_from),
        edge = c(rep("-->", length(g$from)), rep("<->", length(g$bi_from))),
        to = c(g$to, g$bi_to),
        nodes = g$nodes,
        class = "ADMG",
        simple = FALSE
      )
    }
  )
  identify <- function(q, G, simplify) {
    z <- if (length(q$z) > 0L) q$z else NULL
    if (old) {
      causaleffect::causal.effect(
        q$y, q$x, z,
        G = G, simp = simplify, stop_on_nonid = FALSE
      )
    } else {
      causaleffect::causal_effect(
        q$y, q$x, z,
        G = G, simplify = simplify, stop_on_nonid = FALSE
      )
    }
  }
  time_query <- function(q, G, simplify) {
    expr <- NA_character_
    time <- system.time(
      expr <- tryCatch(
        identify(q, G, simplify),
        error = function(e) paste("ERROR:", conditionMessage(e))
      )
    )[["elapsed"]]
    list(time = time, expr = expr)
  }
  queries <- job$queries
  # The graphs are built before the timing, as their conversion is not part
  # of the identification.
  graphs <- lapply(queries, function(q) as_graph(q$g))
  if (job$warmup) {
    time_query(queries[[1]], graphs[[1]], FALSE)
    time_query(queries[[1]], graphs[[1]], TRUE)
  }
  n <- length(queries)
  t_id <- matrix(NA_real_, n, job$reps)
  t_simp <- matrix(NA_real_, n, job$reps)
  expr_id <- character(n)
  expr_simp <- character(n)
  for (r in seq_len(job$reps)) {
    for (i in seq_len(n)) {
      a <- time_query(queries[[i]], graphs[[i]], FALSE)
      b <- time_query(queries[[i]], graphs[[i]], TRUE)
      t_id[i, r] <- a$time
      t_simp[i, r] <- b$time
      expr_id[i] <- a$expr
      expr_simp[i] <- b$expr
    }
    total <- sum(t_id[, r] + t_simp[, r])
    cat(sprintf("Pass %d of %d: %.2f s\n", r, job$reps, total))
  }
  installed <- function(pkg) {
    path <- find.package(pkg, quiet = TRUE)
    if (length(path) == 0L) {
      return(NA_character_)
    }
    desc <- read.dcf(file.path(path[1], "DESCRIPTION"), fields = "Version")
    unname(desc[1, 1])
  }
  list(
    results = data.frame(
      config = config$id,
      query = seq_len(n),
      vertices = vapply(queries, function(q) q$n, numeric(1)),
      conditional = vapply(queries, function(q) length(q$z) > 0L, logical(1)),
      t_id = apply(t_id, 1, stats::median),
      t_simp = apply(t_simp, 1, stats::median),
      expr_id = expr_id,
      expr_simp = expr_simp
    ),
    session = list(
      causaleffect = as.character(version),
      backend = if (old) "igraph (only)" else config$backend,
      input = config$input,
      igraph = installed("igraph"),
      caugi = installed("caugi"),
      r = R.version.string
    )
  )
}

# Running the configurations ---------------------------------------------------

rscript <- function() {
  exe <- if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  file.path(R.home("bin"), exe)
}

# Version of the package `pkg` that R finds first in `lib_paths`, or NA.
installed_version <- function(pkg, lib_paths) {
  path <- find.package(pkg, lib.loc = lib_paths, quiet = TRUE)
  if (length(path) == 0L) {
    return(NA_character_)
  }
  desc <- read.dcf(file.path(path[1], "DESCRIPTION"), fields = "Version")
  unname(desc[1, 1])
}

# Runs time_config() for `config` in a new R process and returns its result,
# or NULL with a message if the process fails.
run_config <- function(config, queries, opts, lib_paths, runner) {
  job <- list(
    fun = time_config,
    config = as.list(config),
    queries = queries,
    lib_paths = lib_paths,
    reps = opts$reps,
    warmup = opts$warmup
  )
  job_file <- tempfile("job-", fileext = ".rds")
  result_file <- tempfile("result-", fileext = ".rds")
  on.exit(unlink(c(job_file, result_file)), add = TRUE)
  log_file <- file.path(opts$out, paste0("log-", config$id, ".txt"))
  saveRDS(job, job_file)
  status <- system2(
    rscript(),
    c("--vanilla", shQuote(runner), shQuote(job_file), shQuote(result_file)),
    stdout = log_file,
    stderr = log_file
  )
  if (!identical(as.integer(status), 0L) || !file.exists(result_file)) {
    log <- readLines(log_file, warn = FALSE)
    message(
      "  The R process failed; the end of ", log_file, " reads:\n    ",
      paste(utils::tail(log, 8), collapse = "\n    ")
    )
    return(NULL)
  }
  readRDS(result_file)
}

# Version 1.3.17 ---------------------------------------------------------------

# Installs causaleffect 1.3.17 into `lib` unless it is there already.
install_old_version <- function(lib, source) {
  if (identical(installed_version("causaleffect", lib), "1.3.17")) {
    message("Using causaleffect 1.3.17 installed in ", lib)
    return(invisible(lib))
  }
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  work <- tempfile("causaleffect-1.3.17-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  if (is.null(source)) {
    source <- file.path(work, "causaleffect-1.3.17.tar.gz")
    message("Downloading causaleffect 1.3.17 from ", old_url)
    utils::download.file(old_url, source, mode = "wb", quiet = TRUE)
  }
  unpacked <- file.path(work, "src")
  dir.create(unpacked)
  if (dir.exists(source)) {
    file.copy(source, unpacked, recursive = TRUE)
  } else {
    utils::untar(source, exdir = unpacked)
  }
  # The package directory is the shallowest one with a DESCRIPTION file.
  desc <- list.files(
    unpacked,
    pattern = "^DESCRIPTION$",
    recursive = TRUE,
    full.names = TRUE
  )
  desc <- desc[which.min(lengths(strsplit(desc, "/", fixed = TRUE)))]
  if (length(desc) == 0L) {
    stop("No package sources found in ", source, ".", call. = FALSE)
  }
  pkg_dir <- dirname(desc)
  version <- unname(read.dcf(desc, fields = "Version")[1, 1])
  if (!identical(version, "1.3.17")) {
    stop(
      "The sources in ", source, " are of causaleffect ", version,
      ", not 1.3.17.",
      call. = FALSE
    )
  }
  if (!requireNamespace("igraph", quietly = TRUE)) {
    stop("causaleffect 1.3.17 needs igraph.", call. = FALSE)
  }
  if (!exists("subgraph_from_edges", asNamespace("igraph"), inherits = FALSE)) {
    message(
      "igraph ", utils::packageVersion("igraph"), " has no ",
      "subgraph_from_edges(); adding a compatibility function to 1.3.17."
    )
    patch_old_version(pkg_dir)
  }
  message("Installing causaleffect 1.3.17 into ", lib)
  utils::install.packages(
    pkg_dir,
    lib = lib,
    repos = NULL,
    type = "source",
    quiet = TRUE
  )
  if (!identical(installed_version("causaleffect", lib), "1.3.17")) {
    stop("The installation of causaleffect 1.3.17 failed.", call. = FALSE)
  }
  invisible(lib)
}

# Lets 1.3.17 run with versions of igraph that have subgraph.edges() but not
# subgraph_from_edges().
patch_old_version <- function(pkg_dir) {
  files <- list.files(
    file.path(pkg_dir, "R"),
    pattern = "[.][Rr]$",
    full.names = TRUE
  )
  for (file in files) {
    code <- readLines(file, warn = FALSE)
    code <- gsub(
      "igraph::subgraph_from_edges(", "subgraph_from_edges(", code,
      fixed = TRUE
    )
    writeLines(code, file)
  }
  writeLines(
    c(
      "# Added by new-features-timing.R for igraph without this function.",
      "subgraph_from_edges <- function(graph, eids, delete.vertices = TRUE) {",
      "  igraph::subgraph.edges(graph, eids, delete.vertices)",
      "}"
    ),
    file.path(pkg_dir, "R", "zz_timing_compat.R")
  )
  namespace <- file.path(pkg_dir, "NAMESPACE")
  lines <- readLines(namespace, warn = FALSE)
  keep <- !grepl("subgraph_from_edges", lines, fixed = TRUE)
  writeLines(lines[keep], namespace)
}

# Results ----------------------------------------------------------------------

count_matches <- function(x, pattern) {
  lengths(regmatches(x, gregexpr(pattern, x, fixed = TRUE)))
}

is_error <- function(x) {
  startsWith(x, "ERROR:")
}

# Totals by graph size: the rows of the table, identification first.
timing_table <- function(results, ids) {
  tab <- matrix(
    NA_real_,
    nrow = 2L * length(sizes),
    ncol = length(ids),
    dimnames = list(NULL, ids)
  )
  for (id in ids) {
    res <- results[[id]]
    if (is.null(res)) {
      next
    }
    tab[, id] <- c(
      tapply(res$t_id, res$vertices, sum)[as.character(sizes)],
      tapply(res$t_simp, res$vertices, sum)[as.character(sizes)]
    )
  }
  tab
}

format_times <- function(x, missing = "--") {
  ifelse(is.na(x), missing, sprintf("%.2f", x))
}

table_frame <- function(tab, labels) {
  out <- data.frame(
    c("Identification", rep("", length(sizes) - 1L),
      "With simplification", rep("", length(sizes) - 1L)),
    rep(sizes, 2L)
  )
  names(out) <- c("", "Vertices")
  for (j in seq_len(ncol(tab))) {
    out[[labels[j]]] <- format_times(tab[, j])
  }
  out
}

latex_table <- function(tab, labels) {
  frame <- table_frame(tab, labels)
  header <- paste(c("", "Vertices", labels), collapse = " & ")
  rows <- apply(frame, 1, function(row) paste(trimws(row), collapse = " & "))
  c(
    "\\begin{table}[ht]",
    "\\centering",
    paste0("\\begin{tabular}{l", strrep("r", ncol(frame) - 1L), "}"),
    "\\hline",
    paste(header, "\\\\"),
    "\\hline",
    paste(rows, "\\\\"),
    "\\hline",
    "\\end{tabular}",
    "\\caption{Total time in seconds of \\texttt{causal\\_effect()} on",
    paste(
      queries_per_size,
      "random queries for each number of vertices, without and with"
    ),
    "simplification.}",
    "\\label{tab:timing}",
    "\\end{table}"
  )
}

cpu_model <- function() {
  if (file.exists("/proc/cpuinfo")) {
    info <- readLines("/proc/cpuinfo", warn = FALSE)
    model <- grep("^model name", info, value = TRUE)
    if (length(model) > 0L) {
      return(trimws(sub("^[^:]*:", "", model[1])))
    }
  }
  if (identical(Sys.info()[["sysname"]], "Darwin")) {
    model <- tryCatch(
      system2(
        "sysctl", c("-n", "machdep.cpu.brand_string"),
        stdout = TRUE, stderr = FALSE
      ),
      error = function(e) character(0)
    )
    if (length(model) > 0L) {
      return(model[1])
    }
  }
  model <- Sys.getenv("PROCESSOR_IDENTIFIER")
  if (nzchar(model)) model else NA_character_
}

# The lines of summary.txt: the table, the numbers quoted in the text of the
# vignette and the checks of the results.
summary_lines <- function(results, skipped, queries, opts, sessions) {
  ids <- configs$id[configs$id %in% opts$configs]
  labels <- configs$label[match(ids, configs$id)]
  ran <- ids[!vapply(results[ids], is.null, logical(1))]
  tab <- timing_table(results, ids)
  out <- character(0)
  add <- function(...) out <<- c(out, paste0(...))
  add("Timing study of the vignette \"New features in causaleffect 1.4.0\"")
  add(format(Sys.time(), "%Y-%m-%d %H:%M %Z"))
  add("")
  add("Total time in seconds of causal_effect() on ", queries_per_size,
      " random queries for each number of vertices:")
  add("")
  out <- c(out, utils::capture.output(
    print(table_frame(tab, labels), row.names = FALSE, right = TRUE)
  ))
  add("")
  for (id in names(skipped)) {
    add("Skipped ", configs$label[configs$id == id], ": ", skipped[[id]])
  }
  if (length(skipped) > 0L) {
    add("")
  }
  common <- intersect(colnames(published), ids)
  if (length(common) > 0L) {
    add("Published values (vignette; R 4.3.3, igraph 1.6.0):")
    add("")
    pub <- published[, common, drop = FALSE]
    out <- c(out, utils::capture.output(print(
      table_frame(pub, configs$label[match(common, configs$id)]),
      row.names = FALSE, right = TRUE
    )))
    add("")
  }
  if (length(ran) == 0L) {
    return(out)
  }
  
  add("Queries")
  first <- results[[ran[1]]]
  identified <- first$expr_id != "" & !is_error(first$expr_id)
  add("  ", length(queries), " queries, of which ", sum(identified),
      " are identifiable (128 in the vignette)")
  add("  identifiable by number of vertices: ",
      paste(sizes, tapply(identified, first$vertices, sum), sep = ": ",
            collapse = ", "))
  add("  with a conditioning variable: ", sum(first$conditional))
  add("")
  
  add("Checks")
  errors <- vapply(
    results[ran],
    function(res) sum(is_error(res$expr_id) | is_error(res$expr_simp)),
    numeric(1)
  )
  add("  errors: ", paste(configs$label[match(ran, configs$id)], errors,
                          sep = ": ", collapse = ", "))
  same_id <- vapply(results[ran], function(res) {
    identical(res$expr_id != "" & !is_error(res$expr_id), identified)
  }, logical(1))
  add("  same identifiable queries in every configuration: ",
      if (all(same_id)) "yes" else "NO")
  new <- intersect(ran, c("base", "igraph", "caugi"))
  if (length(new) > 1L) {
    same_expr <- vapply(new[-1], function(id) {
      identical(results[[id]]$expr_id, results[[new[1]]]$expr_id) &&
        identical(results[[id]]$expr_simp, results[[new[1]]]$expr_simp)
    }, logical(1))
    add("  identical expressions for the backends of 1.4.0 (",
        toString(configs$label[match(new, configs$id)]), "): ",
        if (all(same_expr)) "yes" else "NO")
  }
  add("")
  
  if (all(c("old", "base") %in% ran)) {
    add("Speed of 1.4.0 with base R relative to 1.3.17")
    add("  identification: ",
        paste(sizes, sprintf("%.1f times", tab[seq_along(sizes), "old"] /
                               tab[seq_along(sizes), "base"]),
              sep = " vertices: ", collapse = ", "))
    rows <- length(sizes) + seq_along(sizes)
    ratio <- tab[rows, "old"] / tab[rows, "base"]
    add("  with simplification: ",
        paste(sizes, sprintf("%.1f times", ratio),
              sep = " vertices: ", collapse = ", "))
    add("")
  }
  
  add("Slowest single query with simplification")
  for (id in ran) {
    res <- results[[id]]
    k <- which.max(res$t_simp)
    add(sprintf("  %-14s %.3f s (query %d, %g vertices)",
                configs$label[configs$id == id], res$t_simp[k], k,
                res$vertices[k]))
  }
  add("")
  
  add("Simplified expressions of the ", sum(identified), " identified effects")
  for (id in ran) {
    simp <- results[[id]]$expr_simp[identified]
    add(sprintf(
      "  %-14s %d summations, %d quotients (in %d expressions), %d terms",
      configs$label[configs$id == id],
      sum(count_matches(simp, "\\sum")),
      sum(count_matches(simp, "\\frac")),
      sum(count_matches(simp, "\\frac") > 0),
      sum(count_matches(simp, "P("))
    ))
  }
  add("")
  
  add("Session")
  add("  ", R.version.string, ", ", R.version$platform)
  add("  CPU: ", cpu_model())
  for (id in ran) {
    s <- sessions[[id]]
    add(sprintf(
      "  %-14s causaleffect %s, backend %s, input %s, igraph %s, caugi %s",
      configs$label[configs$id == id], s$causaleffect, s$backend, s$input,
      s$igraph, s$caugi
    ))
  }
  add("  seed ", opts$seed, ", ", opts$reps, " timing pass(es), warm-up ",
      if (opts$warmup) "on" else "off")
  out
}

# Main -------------------------------------------------------------------------

main <- function(args = commandArgs(trailingOnly = TRUE)) {
  opts <- parse_args(args)
  if (!is.null(opts$new_lib)) {
    .libPaths(c(opts$new_lib, .libPaths()))
  }
  lib_paths <- .libPaths()
  runner <- file.path(tempdir(), "new-features-timing-runner.R")
  writeLines(
    c(
      "args <- commandArgs(trailingOnly = TRUE)",
      "job <- readRDS(args[1])",
      "saveRDS(job$fun(job), args[2])"
    ),
    runner
  )
  
  queries <- make_queries(opts$seed)
  message("Generated ", length(queries), " queries with seed ", opts$seed)
  
  # Requirements of each configuration.
  skipped <- list()
  new_version <- installed_version("causaleffect", lib_paths)
  has_new <- !is.na(new_version) &&
    utils::compareVersion(new_version, "1.4.0") >= 0
  has_igraph <- !is.na(installed_version("igraph", lib_paths))
  caugi_version <- installed_version("caugi", lib_paths)
  has_caugi <- !is.na(caugi_version) &&
    utils::compareVersion(caugi_version, "1.4.0") >= 0
  for (id in opts$configs) {
    reason <- NULL
    if (id != "old" && !has_new) {
      reason <- paste0(
        "causaleffect 1.4.0 is not installed (found ",
        if (is.na(new_version)) "none" else new_version, ")"
      )
    } else if (id %in% c("old", "igraph") && !has_igraph) {
      reason <- "igraph is not installed"
    } else if (id == "caugi" && !has_caugi) {
      reason <- "caugi 1.4.0 or later is not installed"
    } else if (id == "old") {
      reason <- tryCatch(
        {
          install_old_version(opts$old_lib, opts$old_source)
          NULL
        },
        error = function(e) conditionMessage(e)
      )
    }
    if (!is.null(reason)) {
      skipped[[id]] <- reason
    }
  }
  
  results <- list()
  sessions <- list()
  for (i in seq_len(nrow(configs))) {
    config <- configs[i, ]
    if (!(config$id %in% opts$configs) || config$id %in% names(skipped)) {
      next
    }
    message("Timing ", config$label, " ...")
    libs <- if (config$id == "old") c(opts$old_lib, lib_paths) else lib_paths
    start <- Sys.time()
    res <- run_config(config, queries, opts, libs, runner)
    if (is.null(res)) {
      skipped[[config$id]] <- paste0(
        "the R process failed; see log-", config$id, ".txt"
      )
      next
    }
    results[[config$id]] <- res$results
    sessions[[config$id]] <- res$session
    message(sprintf(
      "  done in %.1f s",
      as.numeric(difftime(Sys.time(), start, units = "secs"))
    ))
  }
  
  ids <- configs$id[configs$id %in% opts$configs]
  labels <- configs$label[match(ids, configs$id)]
  tab <- timing_table(results, ids)
  lines <- summary_lines(results, skipped, queries, opts, sessions)
  writeLines(latex_table(tab, labels), file.path(opts$out, "timing-table.tex"))
  writeLines(lines, file.path(opts$out, "summary.txt"))
  if (length(results) > 0L) {
    all_results <- do.call(rbind, results[ids[ids %in% names(results)]])
    all_results$config <- configs$label[match(all_results$config, configs$id)]
    # Elapsed times have a resolution of a millisecond.
    all_results$t_id <- round(all_results$t_id, 3)
    all_results$t_simp <- round(all_results$t_simp, 3)
    rownames(all_results) <- NULL
    utils::write.csv(
      all_results,
      file.path(opts$out, "results.csv"),
      row.names = FALSE
    )
  }
  saveRDS(
    list(
      queries = queries,
      results = results,
      table = tab,
      skipped = skipped,
      sessions = sessions,
      options = opts
    ),
    file.path(opts$out, "results.rds")
  )
  cat("\n", paste(lines, collapse = "\n"), "\n", sep = "")
  message("\nResults written to ", opts$out)
  invisible(tab)
}

main()

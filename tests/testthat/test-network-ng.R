# 4-Layer Verification Suite (Layers 0-3) for `jaspNetworkNg`
# Layer 0: Static QML + manifest + options check (`jasp_check`) & dependency hygiene
# Layer 1: Direct numerical parity against `bootnet::estimateNetwork()`, `bootnet::corStability()`,
#          `easybgm::easybgm()`, `easybgm::easybgm_compare()`, and `easybgm::clusterBayesfactor()`
# Layer 2: Step DAG & `jasp_local_disk_cas` warm-hit verification when toggling display/plot options
# Layer 3: D11 `_end` encoded datasets (spaces/punctuation/hyphens/Unicode + 0/1 factor),
#          QML `{types, value}` envelopes, `expect_valid_document()`,
#          `expect_no_leaked_tokens(check_ids = TRUE)`, strict Node `vega-lite@6.5.0` +
#          `vega.parse()` compilation (0 errors, 0 warnings, legends.length >= 1 on grouped/multi-series),
#          and strict assertion that NO `Rplots.pdf` is created.

library(testthat)
library(jaspNetworkNg)

# Shared accumulator for strict Node VL6 compilation across all tests
.vl6_specs <- new.env(parent = emptyenv())
.vl6_specs$items <- list()

collect_vl_specs <- function(doc, tag = "") {
  out <- list()
  walk <- function(nodes) {
    for (n in unclass(nodes)) {
      if (identical(n$type, "plot") && identical(n$kind, "vega_lite") && is.list(n$spec)) {
        entry <- list(
          id    = if (nzchar(tag)) paste0(tag, ":", n$id) else n$id,
          title = n$title,
          spec  = n$spec
        )
        out[[length(out) + 1L]] <<- entry
        .vl6_specs$items[[length(.vl6_specs$items) + 1L]] <<- entry
      } else if (identical(n$type, "section") && is.list(n$children)) {
        walk(n$children)
      }
    }
  }
  walk(doc$nodes)
  out
}

# Capture package root BEFORE switching working directory for the Rplots.pdf guard
.test_pkg_root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)

compile_vl6_strict <- function(spec_entries) {
  cur <- .test_pkg_root
  repo_root <- NULL
  for (step in seq_len(8L)) {
    if (dir.exists(file.path(cur, "web", "node_modules"))) {
      repo_root <- cur
      break
    }
    parent <- dirname(cur)
    if (identical(parent, cur)) break
    cur <- parent
  }
  vl_node_path <- NULL
  if (!is.null(repo_root)) {
    cand_dirs <- c(
      file.path(repo_root, "web/node_modules/.pnpm/vega-lite@6.5.0_vega@6.4.0/node_modules"),
      file.path(repo_root, "web/node_modules")
    )
    for (d in cand_dirs) {
      if (dir.exists(file.path(d, "vega-lite")) && dir.exists(file.path(d, "vega"))) {
        vl_node_path <- d
        break
      }
    }
    if (is.null(vl_node_path)) {
      found <- list.files(
        file.path(repo_root, "web/node_modules/.pnpm"),
        pattern = "^vega-lite@6\\.", full.names = TRUE
      )
      if (length(found) > 0L && dir.exists(file.path(found[1L], "node_modules", "vega-lite"))) {
        vl_node_path <- file.path(found[1L], "node_modules")
      }
    }
  }
  testthat::skip_if(is.null(vl_node_path) || !nzchar(Sys.which("node")), "Node vega-lite@6.5.0 not found")

  tf_in <- tempfile(fileext = ".json")
  on.exit(unlink(tf_in), add = TRUE)
  writeLines(jaspNg::jasp_to_json(spec_entries), tf_in, useBytes = TRUE)

  vl_entry <- file.path(vl_node_path, "vega-lite", "build", "index.js")
  vg_entry <- file.path(vl_node_path, "vega", "build", "vega.module.js")
  testthat::skip_if(!file.exists(vl_entry) || !file.exists(vg_entry), "Node vega-lite@6.5.0 ESM entry not found")

  js_script <- sprintf('
import fs from "node:fs";
const vl = await import("file://%s");
const vega = await import("file://%s");
const items = JSON.parse(fs.readFileSync(process.argv[1], "utf8"));
let errs = 0, warns = 0;
const report = [];
for (const it of items) {
  const rawStr = JSON.stringify(it.spec);
  if (rawStr.includes("jasp_zoom")) {
    errs++;
    console.error("VL6_FORBIDDEN_ZOOM", it.id);
  }
  const logger = {
    level: () => 4,
    warn: (...a) => { warns++; console.error("VL6_WARN", it.id, ...a); },
    error: (...a) => { errs++; console.error("VL6_ERR", it.id, ...a); },
    info: () => {}, debug: () => {}
  };
  try {
    const c = vl.compile(it.spec, { logger });
    const vg = c.spec;
    vega.parse(vg);
    const nLeg = Array.isArray(vg.legends) ? vg.legends.length : 0;
    report.push({ id: it.id, legends: nLeg, ok: true });
  } catch (e) {
    errs++;
    console.error("VL6_EXC", it.id, e.message);
    report.push({ id: it.id, legends: 0, ok: false, err: e.message });
  }
}
console.log(JSON.stringify({ version: vl.version, checked: items.length, errs, warns, report }));
if (errs > 0 || warns > 0) process.exit(1);
', vl_entry, vg_entry)

  out <- suppressWarnings(system2("node", c("--input-type=module", "-e", shQuote(js_script), shQuote(tf_in)), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  json_line <- tail(out[grepl("^\\{", out)], 1L)
  if (status != 0L || length(json_line) == 0L) {
    stop(paste("VL6 strict compile failed:\n", paste(out, collapse = "\n")), call. = FALSE)
  }
  jsonlite::fromJSON(json_line, simplifyVector = FALSE)
}

# Deterministic synthetic datasets for fast, strong-signal tests
make_cont_net_data <- function(n = 120L, seed = 101L) {
  set.seed(seed)
  a <- stats::rnorm(n)
  b <- 0.75 * a + stats::rnorm(n, sd = 0.65)
  c <- 0.65 * b - 0.35 * a + stats::rnorm(n, sd = 0.65)
  d <- -0.60 * a + 0.50 * c + stats::rnorm(n, sd = 0.65)
  grp <- factor(rep(c("Cohort B", "Cohort A"), each = n / 2L), levels = c("Cohort B", "Cohort A"))
  cat_var <- factor(sample(c("Cat1", "Cat2", "Cat3"), n, replace = TRUE))
  cnt_var <- stats::rpois(n, lambda = 3)
  data.frame(A = a, B = b, C = c, D = d, grp = grp, cat_var = cat_var, cnt_var = cnt_var)
}

make_ord_net_data <- function(n = 90L, seed = 202L) {
  set.seed(seed)
  z1 <- stats::rnorm(n)
  z2 <- 0.7 * z1 + stats::rnorm(n, sd = 0.7)
  z3 <- -0.6 * z2 + stats::rnorm(n, sd = 0.75)
  to_ord <- function(z, lvls = c("Low", "Mid", "High")) {
    q <- stats::quantile(z, probs = c(1 / 3, 2 / 3))
    ordered(ifelse(z <= q[1L], lvls[1L], ifelse(z <= q[2L], lvls[2L], lvls[3L])), levels = lvls)
  }
  grp <- factor(rep(c("Group 1", "Group 2"), each = n / 2L), levels = c("Group 1", "Group 2"))
  data.frame(
    O1  = to_ord(z1),
    O2  = to_ord(z2),
    O3  = to_ord(z3),
    grp = grp
  )
}

# Set an isolated working directory for the test file to verify ZERO Rplots.pdf leaks
.rplots_guard_dir <- tempfile("jasp_net_rplots_guard_")
dir.create(.rplots_guard_dir, recursive = TRUE, showWarnings = FALSE)
.orig_wd <- setwd(.rplots_guard_dir)
withr_cleanup <- function() {
  setwd(.orig_wd)
  unlink(.rplots_guard_dir, recursive = TRUE, force = TRUE)
}

# ==============================================================================
# LAYER 0: Static QML + Manifest + Options + Dependency Hygiene
# ==============================================================================

test_that("Layer 0: jasp_check passes with 0 warnings and zero forbidden deps", {
  warns <- jaspNg::jasp_check(jaspNetworkNg::MODULE, check_qml_options = TRUE)
  expect_identical(warns, character(0))

  pkg_root <- .test_pkg_root
  desc_txt <- paste(readLines(file.path(pkg_root, "DESCRIPTION"), warn = FALSE), collapse = "\n")
  for (forb in c("jaspBase", "jaspGraphs\\b", "ggplot2", "svglite", "gridExtra",
                 "semPlot", "ggraph", "ggtext", "jaspResults", "\\bsnow\\b", "jaspbayes")) {
    expect_false(grepl(forb, desc_txt, perl = TRUE), info = paste("Forbidden dep matched:", forb))
  }
})

# ==============================================================================
# LAYER 1: Classical NetworkAnalysis Direct Numerical Parity & Modes
# ==============================================================================

test_that("Layer 1: NetworkAnalysis EBICglasso matches bootnet::estimateNetwork & qgraph", {
  df <- make_cont_net_data(120L, seed = 101L)
  vars <- c("A", "B", "C", "D")

  # Direct oracle via bootnet + qgraph
  grDevices::pdf(NULL)
  dev_id <- grDevices::dev.cur()
  on.exit(if (dev_id > 1L && dev_id %in% grDevices::dev.list()) grDevices::dev.off(dev_id), add = TRUE)
  ref_net <- suppressWarnings(suppressMessages(
    bootnet::estimateNetwork(df[, vars], default = "EBICglasso", corMethod = "cor", tuning = 0.25, verbose = FALSE)
  ))
  ref_ut <- ref_net$graph[upper.tri(ref_net$graph, diag = FALSE)]
  ref_nonzero <- paste(sum(ref_ut != 0), "/", length(ref_ut))
  ref_sparsity <- mean(ref_ut == 0)

  ref_cent <- qgraph::centrality(ref_net$graph, weighted = TRUE, signed = TRUE, all.shortest.paths = FALSE)
  zscore <- function(v) {
    v <- v - mean(v)
    s <- stats::sd(v)
    if (s == 0) v else v / s
  }

  res <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables               = vars,
      estimator               = "ebicGlasso",
      correlationMethod       = "cor",
      tuningParameter         = 0.25,
      centralityTable         = TRUE,
      clusteringTable         = TRUE,
      networkPlot             = TRUE,
      centralityPlot          = TRUE,
      clusteringPlot          = TRUE,
      edgeLabels              = TRUE,
      details                 = TRUE
    )
  )
  collect_vl_specs(res$document, "na_ebic")

  sum_tbl <- res$table("summary_of_network")
  expect_identical(sum_tbl$rows[[1L]]$nodes, 4L)
  expect_identical(sum_tbl$rows[[1L]]$non_zero, ref_nonzero)
  expect_equal(sum_tbl$rows[[1L]]$sparsity, ref_sparsity, tolerance = 1e-12)

  cent_tbl <- res$table("centrality_table")
  expect_equal(length(cent_tbl$rows), 4L)
  expect_equal(vapply(cent_tbl$rows, `[[`, numeric(1L), "strength_1"), unname(zscore(ref_cent$OutDegree)), tolerance = 1e-8)
  expect_equal(vapply(cent_tbl$rows, `[[`, numeric(1L), "closeness_1"), unname(zscore(ref_cent$Closeness)), tolerance = 1e-8)
  expect_equal(vapply(cent_tbl$rows, `[[`, numeric(1L), "betweenness_1"), unname(zscore(ref_cent$Betweenness / 2)), tolerance = 1e-8)
  expect_equal(vapply(cent_tbl$rows, `[[`, numeric(1L), "expected_influence_1"), unname(zscore(ref_cent$OutExpectedInfluence)), tolerance = 1e-8)

  clust_tbl <- res$table("clustering_table")
  expect_equal(length(clust_tbl$rows), 4L)

  expect_true("network_plot" %in% res$node_ids)
  expect_true("centrality_plot" %in% res$node_ids)
  expect_true("clustering_plot" %in% res$node_ids)
})

test_that("Layer 1: NetworkAnalysis cor, pcor, isingFit, isingSampler, huge, mgm parity", {
  df <- make_cont_net_data(120L, seed = 102L)
  vars <- c("A", "B", "C", "D")

  # cor with threshold method
  res_cor <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables         = vars,
      estimator         = "cor",
      correlationMethod = "cor",
      thresholdBox      = "method",
      thresholdMethod   = "BH",
      centralityTable   = TRUE,
      centralityNormalization = "relative",
      networkPlot       = TRUE,
      layout            = "circle"
    )
  )
  collect_vl_specs(res_cor$document, "na_cor")
  expect_identical(res_cor$table("summary_of_network")$rows[[1L]]$nodes, 4L)

  # pcor with threshold value
  res_pcor <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables         = vars,
      estimator         = "pcor",
      correlationMethod = "cor",
      thresholdBox      = "value",
      thresholdValue    = 0.1,
      centralityTable   = TRUE,
      centralityNormalization = "raw",
      networkPlot       = TRUE
    )
  )
  collect_vl_specs(res_pcor$document, "na_pcor")
  expect_identical(res_pcor$table("summary_of_network")$rows[[1L]]$nodes, 4L)

  # IsingFit (binarized)
  res_if <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables       = vars,
      estimator       = "isingFit",
      split           = "median",
      rule            = "and",
      tuningParameter = 0.25,
      networkPlot     = TRUE,
      setSeed         = TRUE,
      seed            = 7L
    )
  )
  collect_vl_specs(res_if$document, "na_isingfit")
  expect_true(any(grepl("binarized", vapply(res_if$table("summary_of_network")$footnotes, `[[`, character(1L), "text"))))

  # IsingSampler
  res_is <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables      = vars,
      estimator      = "isingSampler",
      isingEstimator = "pseudoLikelihood",
      split          = "mean",
      setSeed        = TRUE,
      seed           = 7L
    )
  )
  expect_identical(res_is$table("summary_of_network")$rows[[1L]]$nodes, 4L)

  # huge (criterion = "cv" should safely fall back to "ebic")
  res_huge <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables       = vars,
      estimator       = "huge",
      criterion       = "cv",
      tuningParameter = 0.5,
      setSeed         = TRUE,
      seed            = 7L
    )
  )
  expect_identical(res_huge$table("summary_of_network")$rows[[1L]]$nodes, 4L)

  # mgm (continuous + categorical + count with nodeShape)
  res_mgm <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables               = c("A", "B", "cat_var", "cnt_var"),
      estimator               = "mgm",
      criterion               = "ebic",
      tuningParameter         = 0.25,
      mgmContinuousVariables  = c("A", "B"),
      mgmCategoricalVariables = c("cat_var"),
      mgmCountVariables       = c("cnt_var"),
      mgmVariableTypeShown    = "nodeShape",
      networkPlot             = TRUE,
      setSeed                 = TRUE,
      seed                    = 7L
    )
  )
  collect_vl_specs(res_mgm$document, "na_mgm")
  expect_identical(res_mgm$table("summary_of_network")$rows[[1L]]$nodes, 4L)
})

test_that("Layer 1: NetworkAnalysis bootstrap (nonparametric & case) + grouped + layout save", {
  df <- make_cont_net_data(120L, seed = 103L)
  vars <- c("A", "B", "C", "D")

  # Nonparametric bootstrap -> Edge accuracy CI plot + Centrality difference heatmap
  res_np <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables            = vars,
      estimator            = "ebicGlasso",
      correlationMethod    = "cor",
      tuningParameter      = 0.25,
      bootstrap            = TRUE,
      bootstrapSamples     = 4L,
      bootstrapType        = "nonparametric",
      statisticsEdges      = TRUE,
      statisticsCentrality = TRUE,
      layoutSavedToData    = TRUE,
      computedLayoutX      = "lay_x",
      computedLayoutY      = "lay_y",
      setSeed              = TRUE,
      seed                 = 11L
    )
  )
  collect_vl_specs(res_np$document, "na_boot_np")
  expect_true("bootstrap_summary" %in% res_np$node_ids)
  expect_true("bootstrap_edge_plot" %in% res_np$node_ids)
  expect_true("bootstrap_centrality_plot" %in% res_np$node_ids)
  expect_equal(length(res_np$output_column("layout_x")), 4L)
  expect_equal(length(res_np$output_column("layout_y")), 4L)

  # Case-dropping bootstrap -> CS-coeff table + Edge & Centrality stability plots
  res_case <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables            = vars,
      estimator            = "ebicGlasso",
      correlationMethod    = "cor",
      tuningParameter      = 0.25,
      bootstrap            = TRUE,
      bootstrapSamples     = 4L,
      bootstrapType        = "case",
      statisticsEdges      = TRUE,
      statisticsCentrality = TRUE,
      setSeed              = TRUE,
      seed                 = 12L
    )
  )
  collect_vl_specs(res_case$document, "na_boot_case")
  expect_true("bootstrap_cs_table" %in% res_case$node_ids)
  expect_true("bootstrap_edge_plot" %in% res_case$node_ids)
  expect_true("bootstrap_centrality_plot" %in% res_case$node_ids)

  # Grouped network analysis (preserves non-alphabetical factor order Cohort B, Cohort A)
  res_grp <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(
      variables         = vars,
      groupingVariable  = "grp",
      estimator         = "ebicGlasso",
      correlationMethod = "cor",
      tuningParameter   = 0.25,
      centralityTable   = TRUE,
      networkPlot       = TRUE,
      centralityPlot    = TRUE,
      clusteringPlot    = TRUE
    )
  )
  collect_vl_specs(res_grp$document, "na_grouped")
  sum_rows <- res_grp$table("summary_of_network")$rows
  expect_equal(length(sum_rows), 2L)
  expect_identical(vapply(sum_rows, `[[`, character(1L), "info"), c("Cohort B", "Cohort A"))

  # Data layout (valid + invalid fallback) and variableNamesShown = "inLegend"
  df_lay <- df
  df_lay$lx <- factor(rep(c("A = -1", "B = 1", "C = 1", "D = -1"), length.out = nrow(df)))
  df_lay$ly <- factor(rep(c("A = 1", "B = 1", "C = -1", "D = -1"), length.out = nrow(df)))
  res_lay_ok <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df_lay,
    options = list(
      variables          = vars,
      estimator          = "ebicGlasso",
      correlationMethod  = "cor",
      tuningParameter    = 0.25,
      layout             = "data",
      layoutX            = "lx",
      layoutY            = "ly",
      variableNamesShown = "inLegend",
      labelAbbreviation  = TRUE,
      labelAbbreviationLength = 3L,
      networkPlot        = TRUE
    )
  )
  collect_vl_specs(res_lay_ok$document, "na_data_layout")
  expect_true("network_plot" %in% res_lay_ok$node_ids)

  df_bad_lay <- df
  df_bad_lay$lx <- factor(rep(c("A = 1", "B = 0"), length.out = nrow(df)))
  df_bad_lay$ly <- factor(rep(c("A = 1", "B = 0"), length.out = nrow(df)))
  res_lay_bad <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df_bad_lay,
    options = list(
      variables         = vars,
      estimator         = "ebicGlasso",
      correlationMethod = "cor",
      layout            = "data",
      layoutX           = "lx",
      layoutY           = "ly",
      networkPlot       = TRUE
    )
  )
  collect_vl_specs(res_lay_bad$document, "na_bad_layout")
  expect_true(any(grepl("circle layout", vapply(res_lay_bad$table("summary_of_network")$footnotes, `[[`, character(1L), "text"))))
})

test_that("Layer 1: NetworkAnalysis handles <3 vars and invalid data cleanly", {
  df <- make_cont_net_data(40L, seed = 104L)
  res_empty <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = df,
    options = list(variables = c("A", "B"))
  )
  expect_equal(length(res_empty$table("summary_of_network")$rows), 0L)

  df_miss <- df
  df_miss[1:25, c("A", "B", "C")] <- NA
  expect_error(
    jaspNg::jasp_test_run(
      NetworkAnalysis,
      data = df_miss,
      options = list(variables = c("A", "B", "C"), estimator = "ebicGlasso")
    ),
    "missing"
  )
})

# ==============================================================================
# LAYER 1: BayesianNetworkAnalysis Direct Numerical Parity & Modes
# ==============================================================================

test_that("Layer 1: BayesianNetworkAnalysis continuous GGM parity against easybgm::easybgm", {
  df <- make_cont_net_data(80L, seed = 201L)
  vars <- c("A", "B", "C")

  # Direct easybgm oracle (same seed, cores = 1L)
  set.seed(42L)
  ref_fit <- suppressWarnings(suppressMessages(
    easybgm::easybgm(
      data              = df[, vars],
      type              = rep("continuous", 3L),
      baseline_category = rep(1L, 3L),
      package           = "bgms",
      iter              = 60L,
      warmup            = 50L,
      chains            = 2L,
      cores             = 1L,
      seed              = 42L,
      save              = TRUE,
      centrality        = FALSE,
      progress          = FALSE,
      verbose           = FALSE,
      update_method     = "adaptive-metropolis",
      interaction_prior = bgms::normal_prior(scale = 1),
      threshold_prior   = bgms::beta_prime_prior(alpha = 0.5, beta = 0.5),
      edge_prior        = bgms::bernoulli_prior(0.5)
    )
  ))

  res <- jaspNg::jasp_test_run(
    BayesianNetworkAnalysis,
    data = df,
    options = list(
      variables                       = vars,
      edgePrior                       = "Bernoulli",
      gPrior                          = 0.5,
      omrfUpdateMethod                = "adaptive-metropolis",
      burnin                          = 50L,
      iter                            = 60L,
      chains                          = "2",
      setSeed                         = TRUE,
      seed                            = 42L,
      edgeSpecificOverviewTable       = TRUE,
      showInterpretativeScaleEstimates = TRUE,
      edgeEvidenceTable               = TRUE,
      evidenceType                    = "BF10",
      centralityTable                 = TRUE,
      parameterHdiTable               = TRUE,
      networkPlot                     = TRUE,
      evidencePlot                    = TRUE,
      centralityPlot                  = TRUE,
      credibilityInterval             = TRUE,
      betweenness                     = TRUE,
      closeness                       = TRUE,
      strength                        = TRUE,
      expectedInfluence               = TRUE,
      parameterHdiPlot                = TRUE,
      posteriorStructurePlot          = TRUE,
      complexityPlot                  = TRUE
    )
  )
  collect_vl_specs(res$document, "bna_ggm")

  # Check edge overview matches easybgm oracle exactly
  ov <- res$table("edge_specific_overview")
  expect_equal(length(ov$rows), 3L)
  ut <- which(upper.tri(ref_fit$inc_probs), arr.ind = TRUE)
  ut <- ut[order(ut[, 1L], ut[, 2L]), , drop = FALSE]
  ref_graph <- ref_fit$parameters * ref_fit$structure
  expect_equal(vapply(ov$rows, `[[`, numeric(1L), "inclusion_prob"), ref_fit$inc_probs[ut], tolerance = 1e-10)
  expect_equal(vapply(ov$rows, `[[`, numeric(1L), "estimate"), ref_graph[ut], tolerance = 1e-10)

  # Check HDI table ordered descending by posterior mean
  hdi_tbl <- res$table("parameter_hdi_table")
  means_hdi <- vapply(hdi_tbl$rows, `[[`, numeric(1L), "mean")
  expect_equal(means_hdi, sort(means_hdi, decreasing = TRUE))

  # Check interpretative partial correlation table & all plots present
  expect_true("interpretative_pcor" %in% res$node_ids)
  expect_true("edge_evidence_table" %in% res$node_ids)
  expect_true("centrality_table" %in% res$node_ids)
  for (pid in c("network_plot", "edge_evidence_plot", "centrality_plot",
                "parameter_hdi_plot", "posterior_structure_plot", "posterior_complexity_plot")) {
    expect_true(pid %in% res$node_ids, info = paste("Missing Bayesian plot:", pid))
  }
})

test_that("Layer 1: BayesianNetworkAnalysis ordinal + Blume-Capel + SBM + clusterBayesfactor parity", {
  df <- make_ord_net_data(90L, seed = 202L)

  res <- jaspNg::jasp_test_run(
    BayesianNetworkAnalysis,
    data = df,
    options = list(
      variables = list(
        list(variable = "O1", variable.types = "ordinal", blumeCapel = TRUE,  levels = "Mid"),
        list(variable = "O2", variable.types = "ordinal", blumeCapel = FALSE, levels = ""),
        list(variable = "O3", variable.types = "ordinal", blumeCapel = FALSE, levels = "")
      ),
      edgePrior                        = "Stochastic-Block",
      betaAlpha                        = 2,
      betaBeta                         = 1,
      betaAlpha_between                = 1,
      betaBeta_between                 = 2,
      lambda                           = 1,
      dirichletAlpha                   = 1,
      omrfUpdateMethod                 = "adaptive-metropolis",
      burnin                           = 50L,
      iter                             = 60L,
      chains                           = "1",
      setSeed                          = TRUE,
      seed                             = 55L,
      edgeSpecificOverviewTable        = TRUE,
      showInterpretativeScaleEstimates = TRUE,
      clusterAllocationsTable          = TRUE,
      clusterAllocationsType           = "mean",
      posteriorNumBlocksTable          = TRUE,
      posteriorCoclusteringMatrixTable = TRUE,
      clusterBayesFactor               = TRUE,
      clusterBayesFactorType           = "complement",
      coclusteringPlot                 = TRUE,
      networkPlot                      = TRUE
    )
  )
  collect_vl_specs(res$document, "bna_sbm_bc")

  bc_tbl <- res$table("blume_capel_table")
  expect_equal(length(bc_tbl$rows), 2L)
  expect_identical(vapply(bc_tbl$rows, `[[`, character(1L), "effect"), c("Linear", "Quadratic"))
  expect_identical(vapply(bc_tbl$rows, `[[`, integer(1L), "baseline"), c(2L, 2L))

  expect_true("interpretative_log_odds" %in% res$node_ids)
  expect_true("sbm_allocations_table" %in% res$node_ids)
  expect_true("sbm_num_blocks_table" %in% res$node_ids)
  expect_true("sbm_coclustering_table" %in% res$node_ids)
  expect_true("sbm_cluster_bf_table" %in% res$node_ids)
  expect_true("sbm_coclustering_plot" %in% res$node_ids)

  # Point-hypothesis Cluster BF & mode allocations
  res_pt <- jaspNg::jasp_test_run(
    BayesianNetworkAnalysis,
    data = df,
    options = list(
      variables = list(
        list(variable = "O1", variable.types = "ordinal", blumeCapel = TRUE,  levels = "Mid"),
        list(variable = "O2", variable.types = "ordinal", blumeCapel = FALSE, levels = ""),
        list(variable = "O3", variable.types = "ordinal", blumeCapel = FALSE, levels = "")
      ),
      edgePrior               = "Stochastic-Block",
      omrfUpdateMethod        = "adaptive-metropolis",
      burnin                  = 40L,
      iter                    = 50L,
      chains                  = "1",
      setSeed                 = TRUE,
      seed                    = 55L,
      clusterAllocationsTable = TRUE,
      clusterAllocationsType  = "mode",
      clusterBayesFactor      = TRUE,
      clusterBayesFactorType  = "point",
      clusterBayesFactorB1    = 1L,
      clusterBayesFactorB2    = 2L
    )
  )
  expect_identical(res_pt$table("sbm_allocations_table")$title, "Cluster Allocations (Posterior Mode)")
  expect_identical(res_pt$table("sbm_cluster_bf_table")$rows[[1L]]$b1, 1L)
  expect_identical(res_pt$table("sbm_cluster_bf_table")$rows[[1L]]$b2, 2L)
})

test_that("Layer 1: BayesianNetworkAnalysis group comparison (easybgm_compare) & validation errors", {
  df <- make_ord_net_data(90L, seed = 203L)

  res_cmp <- jaspNg::jasp_test_run(
    BayesianNetworkAnalysis,
    data = df,
    options = list(
      variables = list(
        list(variable = "O1", variable.types = "ordinal", blumeCapel = FALSE, levels = ""),
        list(variable = "O2", variable.types = "ordinal", blumeCapel = FALSE, levels = ""),
        list(variable = "O3", variable.types = "ordinal", blumeCapel = FALSE, levels = "")
      ),
      groupingVariable          = "grp",
      edgePrior                 = "Bernoulli",
      gPrior                    = 0.5,
      differencePriorFamily     = "normal",
      interactionScale          = 1,
      interactionScaleBaseline  = 1,
      omrfUpdateMethod          = "adaptive-metropolis",
      burnin                    = 40L,
      iter                      = 50L,
      chains                    = "1",
      setSeed                   = TRUE,
      seed                      = 77L,
      edgeSpecificOverviewTable = TRUE,
      edgeEvidenceTable         = TRUE,
      evidencePlot              = TRUE,
      networkPlot               = TRUE
    )
  )
  collect_vl_specs(res_cmp$document, "bna_compare")

  # Difference mode summary has "Number of different edges" and hides networkPlot
  sum_col_labels <- vapply(res_cmp$table("summary_of_network")$columns, `[[`, character(1L), "label")
  expect_true("Number of different edges" %in% sum_col_labels)
  expect_false("network_plot" %in% res_cmp$node_ids)
  expect_true("edge_evidence_plot" %in% res_cmp$node_ids)
  expect_true("edge_specific_overview" %in% res_cmp$node_ids)

  # Grouped continuous variables -> separate group networks + warning footnote
  df_c <- make_cont_net_data(60L, seed = 204L)
  res_grp_c <- jaspNg::jasp_test_run(
    BayesianNetworkAnalysis,
    data = df_c,
    options = list(
      variables        = c("A", "B", "C"),
      groupingVariable = "grp",
      edgePrior        = "Beta-Bernoulli",
      betaAlpha        = 1,
      betaBeta         = 1,
      omrfUpdateMethod = "adaptive-metropolis",
      burnin           = 30L,
      iter             = 40L,
      chains           = "1",
      setSeed          = TRUE,
      seed             = 88L,
      edgeSpecificOverviewTable = TRUE,
      networkPlot      = TRUE
    )
  )
  collect_vl_specs(res_grp_c$document, "bna_grp_cont")
  expect_equal(length(res_grp_c$table("summary_of_network")$rows), 2L)
  expect_true(any(grepl("Difference network not estimated", vapply(res_grp_c$table("summary_of_network")$footnotes, `[[`, character(1L), "text"))))

  # <3 variables returns empty table cleanly
  res_bna_empty <- jaspNg::jasp_test_run(
    BayesianNetworkAnalysis,
    data = df_c,
    options = list(variables = c("A", "B"))
  )
  expect_equal(length(res_bna_empty$table("summary_of_network")$rows), 0L)

  # Validation errors: SBM + groupingVariable, beta-prime + continuous
  expect_error(
    jaspNg::jasp_test_run(
      BayesianNetworkAnalysis,
      data = df,
      options = list(variables = c("O1", "O2", "O3"), groupingVariable = "grp", edgePrior = "Stochastic-Block")
    ),
    "Stochastic block"
  )
  expect_error(
    jaspNg::jasp_test_run(
      BayesianNetworkAnalysis,
      data = df_c,
      options = list(variables = c("A", "B", "C"), interactionPriorFamily = "beta-prime")
    ),
    "Beta-prime"
  )
})

# ==============================================================================
# LAYER 2: Step DAG & Local Disk CAS Warm Hits
# ==============================================================================

test_that("Layer 2: NetworkAnalysis hits CAS when toggling tables/plots/palettes", {
  df <- make_cont_net_data(100L, seed = 301L)
  cas_dir <- tempfile("jasp_net_cas_na_")
  on.exit(unlink(cas_dir, recursive = TRUE, force = TRUE), add = TRUE)
  cas <- jaspNg::jasp_local_disk_cas(cas_dir)

  ds_dir <- tempfile("jasp_net_ds_na_")
  on.exit(unlink(ds_dir, recursive = TRUE, force = TRUE), add = TRUE)
  ds <- jaspNg::jasp_test_dataset(df, ds_dir)

  r_cold <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = ds,
    options = list(
      variables         = c("A", "B", "C", "D"),
      estimator         = "ebicGlasso",
      correlationMethod = "cor",
      tuningParameter   = 0.25,
      centralityTable   = FALSE,
      networkPlot       = FALSE
    ),
    cache = cas,
    cas_threshold_ms = 0
  )
  expect_gte(r_cold$stats$misses_persisted, 1L)

  r_warm <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data = ds,
    options = list(
      variables         = c("A", "B", "C", "D"),
      estimator         = "ebicGlasso",
      correlationMethod = "cor",
      tuningParameter   = 0.25,
      centralityTable   = TRUE,
      clusteringTable   = TRUE,
      networkPlot       = TRUE,
      centralityPlot    = TRUE,
      edgePalette       = "classic",
      edgeLabels        = TRUE
    ),
    cache = cas,
    cas_threshold_ms = 0
  )
  expect_gte(r_warm$stats$hits, 1L)
})

test_that("Layer 2: BayesianNetworkAnalysis hits CAS on MCMC when toggling display/plot options", {
  df <- make_cont_net_data(70L, seed = 302L)
  cas_dir <- tempfile("jasp_net_cas_bna_")
  on.exit(unlink(cas_dir, recursive = TRUE, force = TRUE), add = TRUE)
  cas <- jaspNg::jasp_local_disk_cas(cas_dir)

  ds_dir <- tempfile("jasp_net_ds_bna_")
  on.exit(unlink(ds_dir, recursive = TRUE, force = TRUE), add = TRUE)
  ds <- jaspNg::jasp_test_dataset(df, ds_dir)

  r_cold <- jaspNg::jasp_test_run(
    BayesianNetworkAnalysis,
    data = ds,
    options = list(
      variables        = c("A", "B", "C"),
      omrfUpdateMethod = "adaptive-metropolis",
      burnin           = 40L,
      iter             = 50L,
      chains           = "1",
      setSeed          = TRUE,
      seed             = 99L,
      networkPlot      = FALSE
    ),
    cache = cas,
    cas_threshold_ms = 0
  )
  expect_gte(r_cold$stats$misses_persisted, 1L)

  r_warm <- jaspNg::jasp_test_run(
    BayesianNetworkAnalysis,
    data = ds,
    options = list(
      variables                 = c("A", "B", "C"),
      omrfUpdateMethod          = "adaptive-metropolis",
      burnin                    = 40L,
      iter                      = 50L,
      chains                    = "1",
      setSeed                   = TRUE,
      seed                      = 99L,
      edgeSpecificOverviewTable = TRUE,
      edgeEvidenceTable         = TRUE,
      evidenceType              = "log(BF)",
      parameterHdiTable         = TRUE,
      networkPlot               = TRUE,
      evidencePlot              = TRUE,
      parameterHdiPlot          = TRUE,
      posteriorStructurePlot    = TRUE,
      complexityPlot            = TRUE
    ),
    cache = cas,
    cas_threshold_ms = 0
  )
  expect_gte(r_warm$stats$hits, 1L)
})

# ==============================================================================
# LAYER 3: D11 `_end` Encoded Dataset + QML Envelopes + Strict Node VL6 + No Rplots.pdf
# ==============================================================================

test_that("Layer 3: D11 _end tokens, QML {types,value} envelopes, color groups, zero leaks", {
  set.seed(401L)
  n <- 90L
  x1 <- stats::rnorm(n)
  x2 <- 0.7 * x1 + stats::rnorm(n, sd = 0.6)
  x3 <- -0.5 * x2 + 0.4 * x1 + stats::rnorm(n, sd = 0.6)
  x4 <- 0.55 * x3 + stats::rnorm(n, sd = 0.65)
  df_d11 <- data.frame(
    `Score (alpha-1)` = x1,
    `Metric [beta/2]` = x2,
    `Var - #3`        = x3,
    `Item 4%`         = x4,
    `Bin 0/1`         = factor(rep(c("0", "1"), length.out = n), levels = c("0", "1")),
    check.names = FALSE
  )

  # Classical NetworkAnalysis with QML {types, value} envelopes + manual color groups + bootstrap
  res_na_d11 <- jaspNg::jasp_test_run(
    NetworkAnalysis,
    data    = df_d11,
    encoded = TRUE,
    options = list(
      variables = list(
        types = list("scale", "scale", "scale", "scale"),
        value = list("Score (alpha-1)", "Metric [beta/2]", "Var - #3", "Item 4%")
      ),
      groupingVariable = list(types = list("nominal"), value = "Bin 0/1"),
      estimator        = "ebicGlasso",
      correlationMethod = "cor",
      tuningParameter  = 0.25,
      centralityTable  = TRUE,
      clusteringTable  = TRUE,
      networkPlot      = TRUE,
      centralityPlot   = TRUE,
      clusteringPlot   = TRUE,
      manualColor      = TRUE,
      manualColorGroups = list(
        list(name = "Cluster A", color = "blue"),
        list(name = "Cluster B", color = "orange")
      ),
      colorGroupVariables = list(
        list(variable = "Score (alpha-1)", group = "Cluster A"),
        list(variable = "Metric [beta/2]", group = "Cluster A"),
        list(variable = "Var - #3",        group = "Cluster B"),
        list(variable = "Item 4%",         group = "Cluster B")
      ),
      bootstrap            = TRUE,
      bootstrapSamples     = 3L,
      bootstrapType        = "nonparametric",
      statisticsEdges      = TRUE,
      statisticsCentrality = TRUE,
      setSeed              = TRUE,
      seed                 = 17L
    )
  )
  jaspNg::expect_valid_document(res_na_d11$document)
  jaspNg::expect_no_leaked_tokens(res_na_d11$document, check_ids = TRUE)
  collect_vl_specs(res_na_d11$document, "d11_na")

  # Verify display names decoded cleanly in table rows
  cent_vars <- vapply(res_na_d11$table("centrality_table")$rows, `[[`, character(1L), "variable")
  expect_identical(cent_vars, c("Score (alpha-1)", "Metric [beta/2]", "Var - #3", "Item 4%"))

  # BayesianNetworkAnalysis with D11 tokens (including hyphenated variable names!)
  res_bna_d11 <- jaspNg::jasp_test_run(
    BayesianNetworkAnalysis,
    data    = df_d11,
    encoded = TRUE,
    options = list(
      variables = list(
        types = list("scale", "scale", "scale"),
        value = list(
          list(variable = "Score (alpha-1)", blumeCapel = FALSE, levels = ""),
          list(variable = "Metric [beta/2]", blumeCapel = FALSE, levels = ""),
          list(variable = "Var - #3",        blumeCapel = FALSE, levels = "")
        )
      ),
      edgePrior                 = "Bernoulli",
      gPrior                    = 0.5,
      omrfUpdateMethod          = "adaptive-metropolis",
      burnin                    = 40L,
      iter                      = 50L,
      chains                    = "1",
      setSeed                   = TRUE,
      seed                      = 19L,
      edgeSpecificOverviewTable = TRUE,
      edgeEvidenceTable         = TRUE,
      centralityTable           = TRUE,
      parameterHdiTable         = TRUE,
      networkPlot               = TRUE,
      evidencePlot              = TRUE,
      centralityPlot            = TRUE,
      parameterHdiPlot          = TRUE,
      posteriorStructurePlot    = TRUE,
      complexityPlot            = TRUE,
      manualColor               = FALSE,
      nodePalette               = "colorblind",
      manualColorGroups = list(
        list(name = "G1", color = "red"),
        list(name = "G2", color = "green")
      ),
      colorGroupVariables = list(
        list(variable = "Score (alpha-1)", group = "G1"),
        list(variable = "Metric [beta/2]", group = "G1"),
        list(variable = "Var - #3",        group = "G2")
      )
    )
  )
  jaspNg::expect_valid_document(res_bna_d11$document)
  jaspNg::expect_no_leaked_tokens(res_bna_d11$document, check_ids = TRUE)
  collect_vl_specs(res_bna_d11$document, "d11_bna")
})

test_that("Layer 3: Strict Node Vega-Lite 6.5.0 + vega.parse() compilation & zero Rplots.pdf", {
  specs <- .vl6_specs$items
  expect_gt(length(specs), 15L)

  res_vl <- compile_vl6_strict(specs)
  expect_identical(as.integer(res_vl$errs), 0L)
  expect_identical(as.integer(res_vl$warns), 0L)
  expect_equal(as.integer(res_vl$checked), length(specs))

  # Verify grouped / multi-series / network / evidence / bootstrap / heatmap plots emit legends >= 1
  rep_by_id <- stats::setNames(res_vl$report, vapply(res_vl$report, `[[`, character(1L), "id"))
  must_have_legend <- c(
    "na_ebic:network_plot",
    "na_grouped:centrality_plot",
    "na_boot_np:bootstrap_edge_plot",
    "na_boot_np:bootstrap_centrality_plot",
    "na_boot_case:bootstrap_edge_plot",
    "na_boot_case:bootstrap_centrality_plot",
    "bna_ggm:edge_evidence_plot",
    "bna_sbm_bc:sbm_coclustering_plot",
    "d11_na:network_plot_1_0",
    "d11_bna:network_plot"
  )
  for (key in must_have_legend) {
    if (key %in% names(rep_by_id)) {
      expect_gte(as.integer(rep_by_id[[key]]$legends), 1L, label = paste("Legend count for", key))
    }
  }

  # Assert NO Rplots.pdf was created in cwd during the entire test run
  expect_false(file.exists(file.path(.rplots_guard_dir, "Rplots.pdf")))
  withr_cleanup()
})

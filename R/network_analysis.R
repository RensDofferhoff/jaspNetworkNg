# Classical Network Analysis (`NetworkAnalysis`) for NEO JASP R NG SDK.
# Uses bootnet / qgraph / huge / IsingFit / IsingSampler / mgm with:
#   - Strict nCores = 1L (no snow/socket clusters in sandbox)
#   - Null graphics device wrapper (no Rplots.pdf writes)
#   - Safe column aliasing via jaspNg CRAN bridge (D11-safe)
#   - Content-addressed jasp_step(cache = "auto") separation between fit, centrality,
#     clustering, layout, and bootstrap
#   - Theme-free Vega-Lite v6 plots via jaspGraphsNg

# ── Typed QML Options Schema ──────────────────────────────────────────────────

NetworkAnalysisOptions <- jaspNg::jasp_options(
  variables                     = jaspNg::opt_vars(default = character(0)),
  grouping_variable             = jaspNg::opt_var(default = NULL),
  estimator                     = jaspNg::opt_enum(
    c("ebicGlasso", "cor", "pcor", "isingFit", "isingSampler", "huge", "adalasso", "mgm"),
    default = "ebicGlasso"
  ),

  # Plots & Tables toggles
  network_plot                  = jaspNg::opt_bool(default = FALSE),
  centrality_plot               = jaspNg::opt_bool(default = FALSE),
  clustering_plot               = jaspNg::opt_bool(default = FALSE),
  centrality_table              = jaspNg::opt_bool(default = FALSE),
  clustering_table              = jaspNg::opt_bool(default = FALSE),

  # Analysis options
  correlation_method            = jaspNg::opt_enum(c("auto", "cor", "cov", "npn"), default = "auto"),
  centrality_normalization      = jaspNg::opt_enum(c("normalized", "relative", "raw"), default = "normalized"),
  weighted_network              = jaspNg::opt_bool(default = TRUE),
  signed_network                = jaspNg::opt_bool(default = TRUE),
  missing_values                = jaspNg::opt_enum(c("pairwise", "listwise"), default = "pairwise"),
  sample_size                   = jaspNg::opt_enum(c("maximum", "minimim", "minimum"), default = "maximum"),
  ising_estimator               = jaspNg::opt_enum(
    c("pseudoLikelihood", "univariateRegressions", "bivariateRegressions", "logLinear"),
    default = "pseudoLikelihood"
  ),
  criterion                     = jaspNg::opt_enum(c("ebic", "ric", "stars", "cv"), default = "ebic"),
  rule                          = jaspNg::opt_enum(c("and", "or"), default = "and"),
  split                         = jaspNg::opt_enum(c("median", "mean"), default = "median"),
  tuning_parameter              = jaspNg::opt_number(default = 0.5, min = 0, max = 1),
  threshold_box                 = jaspNg::opt_enum(c("value", "method"), default = "value"),
  threshold_value               = jaspNg::opt_number(default = 0.0, min = 0),
  threshold_method              = jaspNg::opt_enum(
    c("sig", "bonferroni", "locfdr", "holm", "hochberg", "hommel", "BH", "BY", "fdr"),
    default = "sig"
  ),
  n_folds                       = jaspNg::opt_int(default = 3L, min = 2L, alias = "nFolds"),
  mgm_continuous_variables      = jaspNg::opt_vars(default = character(0)),
  mgm_categorical_variables     = jaspNg::opt_vars(default = character(0)),
  mgm_count_variables           = jaspNg::opt_vars(default = character(0)),

  # Bootstrap options
  bootstrap                     = jaspNg::opt_bool(default = FALSE),
  bootstrap_samples             = jaspNg::opt_int(default = 0L, min = 0L),
  bootstrap_parallel            = jaspNg::opt_bool(default = FALSE),
  bootstrap_type                = jaspNg::opt_enum(
    c("nonparametric", "case", "node", "parametric", "person", "jackknife"),
    default = "nonparametric"
  ),
  statistics_edges              = jaspNg::opt_bool(default = TRUE),
  statistics_centrality         = jaspNg::opt_bool(default = TRUE),

  # Graphical options
  manual_color_groups           = jaspNg::opt_list(default = list(), item_schema = ManualColorGroupSchema),
  color_group_variables         = jaspNg::opt_list(default = list(), item_schema = ColorGroupVarSchema),
  manual_color                  = jaspNg::opt_bool(default = FALSE),
  node_palette                  = jaspNg::opt_enum(
    c("rainbow", "colorblind", "pastel", "gray", "R", "ggplot2"),
    default = "colorblind"
  ),
  node_size                     = jaspNg::opt_number(default = 1.0, min = 0.01, max = 10),
  edge_size                     = jaspNg::opt_number(default = 1.0, min = 0.01),
  max_edge_strength             = jaspNg::opt_number(default = 0.0, min = -100, max = 100),
  min_edge_strength             = jaspNg::opt_number(default = 0.0, min = -100, max = 100),
  cut                           = jaspNg::opt_number(default = 0.0, min = 0, max = 10),
  details                       = jaspNg::opt_bool(default = FALSE),
  edge_labels                   = jaspNg::opt_bool(default = FALSE),
  edge_label_size               = jaspNg::opt_number(default = 1.0, min = 0, max = 10),
  edge_label_position           = jaspNg::opt_number(default = 0.5, min = 0, max = 1),
  edge_palette                  = jaspNg::opt_enum(
    c("classic", "colorblind", "gray", "hollywood", "borkulo", "teamFortress", "reddit", "fried",
      "Hollywood", "Borkulo", "TeamFortress", "Reddit", "Fried"),
    default = "colorblind"
  ),
  label_size                    = jaspNg::opt_number(default = 1.0, min = 0.01, max = 10),
  label_scale                   = jaspNg::opt_bool(default = TRUE),
  label_abbreviation            = jaspNg::opt_bool(default = FALSE),
  label_abbreviation_length     = jaspNg::opt_int(default = 4L, min = 1L),
  variable_names_shown          = jaspNg::opt_enum(c("inNodes", "inLegend"), default = "inNodes"),
  mgm_variable_type_shown       = jaspNg::opt_enum(c("hide", "nodeColor", "nodeShape"), default = "nodeShape"),
  legend                        = jaspNg::opt_enum(c("hide", "allPlots", "specificPlot"), default = "allPlots"),
  legend_specific_plot_number   = jaspNg::opt_int(default = 1L),
  legend_to_plot_ratio          = jaspNg::opt_number(default = 0.4, min = 0.001, max = 4),
  layout                        = jaspNg::opt_enum(c("spring", "circle", "data"), default = "spring"),
  layout_not_updated            = jaspNg::opt_bool(default = FALSE),
  layout_spring_repulsion       = jaspNg::opt_number(default = 1.0, min = 0.01, max = 10),
  betweenness                   = jaspNg::opt_bool(default = TRUE),
  closeness                     = jaspNg::opt_bool(default = TRUE),
  strength                      = jaspNg::opt_bool(default = TRUE),
  expected_influence            = jaspNg::opt_bool(default = TRUE),
  layout_x                      = jaspNg::opt_var(default = NULL),
  layout_y                      = jaspNg::opt_var(default = NULL),
  layout_saved_to_data          = jaspNg::opt_bool(default = FALSE),
  computed_layout_x             = jaspNg::opt_string(default = ""),
  computed_layout_y             = jaspNg::opt_string(default = ""),

  # Optional seed support (for deterministic testing / reproducible bootstrap & mgm/huge)
  set_seed                      = jaspNg::opt_bool(default = FALSE),
  seed                          = jaspNg::opt_int(default = 1L)
)

# ── Internal Helpers for bootnet Argument Preparation & Validation ────────────

.na_jasp_to_bootnet_estimator <- function(estimator) {
  switch(
    estimator,
    "ebicGlasso"   = "EBICglasso",
    "isingFit"     = "IsingFit",
    "isingSampler" = "IsingSampler",
    estimator
  )
}

.na_split_fn <- function(split_mode = c("median", "mean")) {
  split_mode <- match.arg(split_mode)
  if (identical(split_mode, "median")) {
    function(x, na.rm = TRUE) {
      if (is.numeric(x)) {
        stats::median(x, na.rm = na.rm)
      } else {
        stats::quantile(x, probs = 0.5, type = 3, na.rm = na.rm)
      }
    }
  } else {
    function(x, na.rm = TRUE) {
      if (is.numeric(x)) {
        mean(x, na.rm = na.rm)
      } else {
        mean(as.numeric(x), na.rm = na.rm)
      }
    }
  }
}

.na_prepare_group_df <- function(df_raw, vars, estimator, cor_method, qml_type_map) {
  out <- df_raw[, vars, drop = FALSE]
  for (v in vars) {
    col <- out[[v]]
    qtype <- if (v %in% names(qml_type_map)) unname(qml_type_map[[v]]) else ""
    if (estimator %in% c("ebicGlasso", "cor", "pcor") && identical(cor_method, "auto")) {
      if (identical(qtype, "ordinal") || is.ordered(col)) {
        out[[v]] <- jaspNg::jasp_to_factor(col, ordered = TRUE)
      } else if (is.factor(col)) {
        out[[v]] <- jaspNg::jasp_to_factor(col, ordered = TRUE)
      } else {
        out[[v]] <- jaspNg::jasp_to_numeric(col)
      }
    } else if (identical(estimator, "mgm")) {
      if (is.factor(col)) {
        out[[v]] <- as.integer(jaspNg::jasp_to_factor(col))
      } else if (is.character(col)) {
        out[[v]] <- as.integer(jaspNg::jasp_to_factor(col))
      } else {
        out[[v]] <- jaspNg::jasp_to_numeric(col)
      }
    } else {
      if (is.factor(col) || is.character(col)) {
        num_try <- jaspNg::jasp_to_numeric(col)
        if (!all(is.na(num_try))) {
          out[[v]] <- num_try
        } else {
          out[[v]] <- as.numeric(jaspNg::jasp_to_factor(col))
        }
      } else {
        out[[v]] <- jaspNg::jasp_to_numeric(col)
      }
    }
  }
  out
}

.na_validate_group_data <- function(groups_list, vars, display_vars, estimator, cor_method,
                                    split_mode, grp_var = NULL, mgm_types = NULL) {
  if (!is.null(grp_var) && nzchar(grp_var) && length(groups_list) < 2L) {
    jaspNg::jasp_validation_error("The split (grouping) variable must have at least 2 non-empty groups.")
  }

  for (g_idx in seq_along(groups_list)) {
    gdf <- groups_list[[g_idx]]
    g_label <- names(groups_list)[g_idx]
    ctx_sfx <- if (length(groups_list) > 1L) sprintf(" in group '%s'", g_label) else ""

    # Check entirely missing rows (matching Classic jasp-issues #1068)
    mat_na <- vapply(gdf, is.na, logical(nrow(gdf)))
    if (!is.matrix(mat_na)) mat_na <- matrix(mat_na, nrow = nrow(gdf))
    n_all_missing <- sum(rowSums(mat_na) == ncol(mat_na))
    if (n_all_missing > 0L && (nrow(gdf) - n_all_missing) < 10L) {
      jaspNg::jasp_validation_error(sprintf(
        "Too many rows with missing values%s: fewer than 10 usable rows remain.", ctx_sfx
      ))
    }
    if (n_all_missing > 0L && n_all_missing >= 0.5 * nrow(gdf)) {
      jaspNg::jasp_validation_error(sprintf(
        "Too many entirely missing rows (%d of %d rows)%s.", n_all_missing, nrow(gdf), ctx_sfx
      ))
    }
    if (nrow(gdf) < 10L) {
      jaspNg::jasp_validation_error(sprintf(
        "Too few observations (%d < 10)%s to estimate a network.", nrow(gdf), ctx_sfx
      ))
    }

    # Numeric proxy for infinity / variance / cor-cov checks
    num_df <- as.data.frame(lapply(gdf, function(col) {
      if (is.factor(col)) as.numeric(col) else as.numeric(col)
    }), stringsAsFactors = FALSE)

    for (j in seq_along(vars)) {
      col_num <- num_df[[j]]
      if (any(is.infinite(col_num))) {
        jaspNg::jasp_validation_error(sprintf(
          "Variable '%s' contains infinite values%s.", display_vars[j], ctx_sfx
        ))
      }
      v_obs <- stats::var(col_num, na.rm = TRUE)
      if (is.na(v_obs) || v_obs <= .Machine$double.eps) {
        jaspNg::jasp_validation_error(sprintf(
          "Variable '%s' has zero variance%s.", display_vars[j], ctx_sfx
        ))
      }
    }

    # Check var-cov / correlation matrix finiteness
    cor_fn <- if (identical(cor_method, "cov")) stats::cov else stats::cor
    cm <- suppressWarnings(try(cor_fn(num_df, use = "pairwise.complete.obs"), silent = TRUE))
    if (inherits(cm, "try-error") || any(!is.finite(cm))) {
      jaspNg::jasp_validation_error(sprintf(
        "The variance-covariance/correlation matrix contains missing or non-finite values%s.", ctx_sfx
      ))
    }

    # IsingFit post-binarization variance check
    if (identical(estimator, "isingFit")) {
      bin_df <- .net_with_null_device(
        suppressWarnings(bootnet::binarize(num_df, split = .na_split_fn(split_mode), verbose = FALSE, removeNArows = FALSE))
      )
      bad_vars <- character(0)
      for (j in seq_along(vars)) {
        tb <- table(bin_df[[j]])
        if (length(tb) < 2L || any(tb <= 1L)) {
          bad_vars <- c(bad_vars, display_vars[j])
        }
      }
      if (length(bad_vars) > 0L) {
        jaspNg::jasp_validation_error(sprintf(
          "After binarizing the data too little variance remained in variable(s): %s.",
          paste(bad_vars, collapse = ", ")
        ))
      }
    }

    # MGM categorical level count check
    if (identical(estimator, "mgm") && !is.null(mgm_types)) {
      for (j in which(mgm_types == "c")) {
        n_uniq <- length(unique(stats::na.omit(gdf[[j]])))
        if (n_uniq > 10L) {
          jaspNg::jasp_validation_error(sprintf(
            "Categorical MGM variable '%s' has more than 10 levels (%d)%s.",
            display_vars[j], n_uniq, ctx_sfx
          ))
        }
      }
    }
  }
  invisible(TRUE)
}

.na_build_bootnet_dots <- function(estimator, cor_method, tuning, missing_vals, ising_est,
                                   rule, n_folds, weighted, signed, split_mode, criterion,
                                   sample_size, thresh_box, thresh_val, thresh_method,
                                   mgm_types = NULL, mgm_levels = NULL) {
  bn_est <- .na_jasp_to_bootnet_estimator(estimator)
  cor_arg <- if (identical(cor_method, "auto")) "cor_auto" else cor_method
  ising_arg <- switch(
    ising_est,
    "pseudoLikelihood"      = "pl",
    "univariateRegressions" = "uni",
    "bivariateRegressions"  = "bi",
    "logLinear"             = "ll",
    "pl"
  )
  ss_arg <- if (identical(sample_size, "minimim")) "minimum" else sample_size
  thresh_arg <- if (identical(thresh_box, "value")) thresh_val else thresh_method

  dots <- list(
    corMethod  = cor_arg,
    tuning     = tuning,
    missing    = missing_vals,
    method     = ising_arg,
    rule       = toupper(rule),
    nFolds     = as.integer(n_folds),
    weighted   = isTRUE(weighted),
    signed     = isTRUE(signed),
    split      = .na_split_fn(split_mode),
    criterion  = criterion,
    sampleSize = ss_arg,
    type       = mgm_types,
    lev        = mgm_levels,
    threshold  = thresh_arg
  )

  fun_obj <- utils::getFromNamespace(paste0("bootnet_", bn_est), ns = "bootnet")
  fun_args <- formals(fun_obj)
  dots <- dots[names(dots) %in% names(fun_args)]

  if ("missing" %in% names(dots)) {
    allowed_missing <- tryCatch(eval(fun_args[["missing"]]), error = function(e) "listwise")
    if (!isTRUE("pairwise" %in% allowed_missing)) {
      dots[["missing"]] <- "listwise"
    }
  }

  if (identical(bn_est, "huge")) {
    if (identical(dots[["criterion"]], "cv")) {
      dots[["criterion"]] <- "ebic"
    }
  } else if (identical(bn_est, "mgm")) {
    dots[["criterion"]] <- toupper(dots[["criterion"]])
    allowed_crit <- tryCatch(eval(fun_args[["criterion"]]), error = function(e) c("EBIC", "CV"))
    if (!(dots[["criterion"]] %in% allowed_crit)) {
      dots[["criterion"]] <- "EBIC"
    }
  }

  list(bn_est = bn_est, dots = dots)
}

.na_resolve_mgm_types <- function(vars, mgm_cont, mgm_cat, mgm_cnt, sample_df = NULL) {
  n_var <- length(vars)
  type_vec <- character(n_var)
  type_vec[vars %in% mgm_cont] <- "g"
  type_vec[vars %in% mgm_cat]  <- "c"
  type_vec[vars %in% mgm_cnt]  <- "p"
  if (any(!nzchar(type_vec))) {
    return(list(complete = FALSE, type = type_vec, level = rep(1L, n_var)))
  }
  lev_vec <- rep(1L, n_var)
  if (!is.null(sample_df)) {
    for (i in which(type_vec == "c")) {
      col <- sample_df[[i]]
      lev_vec[i] <- max(1L, nlevels(col), length(unique(stats::na.omit(col))))
    }
  }
  list(complete = TRUE, type = type_vec, level = lev_vec)
}

# ── Cached Compute Steps (`jasp_step(cache = "auto")`) ────────────────────────

step_na_estimate_networks <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    view, vars, display_vars, grp_var, estimator, cor_method, tuning, missing_vals,
    ising_est, rule, n_folds, weighted, signed, split_mode, criterion, sample_size,
    thresh_box, thresh_val, thresh_method, mgm_cont, mgm_cat, mgm_cnt,
    qml_type_keys, qml_type_vals, set_seed, seed
) {
  if (identical(estimator, "adalasso")) {
    jaspNg::jasp_validation_error("The 'adalasso' estimator is no longer available due to the removal of parcor from CRAN.")
  }

  df <- view$to_data_frame()
  qml_type_map <- if (length(qml_type_keys) > 0L) stats::setNames(qml_type_vals, qml_type_keys) else character(0)

  # Exclude listwise if requested
  if (identical(missing_vals, "listwise")) {
    check_cols <- c(vars, if (!is.null(grp_var) && nzchar(grp_var)) grp_var)
    keep <- stats::complete.cases(df[, check_cols, drop = FALSE])
    df <- df[keep, , drop = FALSE]
  } else if (!is.null(grp_var) && nzchar(grp_var)) {
    df <- df[!is.na(df[[grp_var]]), , drop = FALSE]
  }

  sp <- .net_split_by_group(df, vars, grp_var)
  groups_prep <- lapply(sp$groups, .na_prepare_group_df,
                        vars = vars, estimator = estimator,
                        cor_method = cor_method, qml_type_map = qml_type_map)

  # MGM type specification check
  mgm_info <- NULL
  if (identical(estimator, "mgm")) {
    mgm_info <- .na_resolve_mgm_types(vars, mgm_cont, mgm_cat, mgm_cnt, groups_prep[[1L]])
    if (!isTRUE(mgm_info$complete)) {
      return(list(
        mgm_incomplete = TRUE,
        mgm_message    = "Please drag all variables to a particular type under \"Analysis options\".",
        networks       = list(),
        group_names    = sp$group_levels,
        is_grouped     = sp$is_grouped
      ))
    }
  }

  .na_validate_group_data(
    groups_prep, vars, display_vars, estimator, cor_method, split_mode,
    grp_var = grp_var, mgm_types = if (!is.null(mgm_info)) mgm_info$type else NULL
  )

  # Check if data is non-binary for Ising footnote
  was_binarized <- FALSE
  if (estimator %in% c("isingFit", "isingSampler")) {
    all_vals <- unlist(lapply(groups_prep, function(g) unlist(g, use.names = FALSE)), use.names = FALSE)
    all_vals <- all_vals[!is.na(all_vals)]
    was_binarized <- !all(all_vals %in% c(0, 1))
  }

  # Safe ASCII column aliasing via jaspNg CRAN bridge
  amap <- jaspNg::jasp_alias_map(vars, prefix = "n")
  bn_spec <- .na_build_bootnet_dots(
    estimator     = estimator,
    cor_method    = cor_method,
    tuning        = tuning,
    missing_vals  = missing_vals,
    ising_est     = ising_est,
    rule          = rule,
    n_folds       = n_folds,
    weighted      = weighted,
    signed        = signed,
    split_mode    = split_mode,
    criterion     = criterion,
    sample_size   = sample_size,
    thresh_box    = thresh_box,
    thresh_val    = thresh_val,
    thresh_method = thresh_method,
    mgm_types     = if (!is.null(mgm_info)) mgm_info$type else NULL,
    mgm_levels    = if (!is.null(mgm_info)) mgm_info$level else NULL
  )

  n_groups <- length(groups_prep)
  networks <- vector("list", n_groups)
  names(networks) <- names(groups_prep)

  jaspNg::jasp_with_optional_seed(set_seed, seed, {
    for (g_i in seq_len(n_groups)) {
      jaspNg::jasp_check_cancelled()
      g_name <- names(groups_prep)[g_i]
      gdf_safe <- jaspNg::jasp_rename_to_safe(groups_prep[[g_i]], amap)

      fit <- .net_with_null_device({
        tryCatch(
          suppressWarnings(suppressMessages({
            utils::capture.output(
              res <- bootnet::estimateNetwork(
                data    = gdf_safe,
                default = bn_spec$bn_est,
                .dots   = bn_spec$dots,
                verbose = FALSE
              ),
              type = "message"
            )
            res
          })),
          error = function(e) {
            disp_lookup <- stats::setNames(display_vars, vars)
            msg <- jaspNg::jasp_decode_aliases(conditionMessage(e), amap, data = disp_lookup)
            if (startsWith(msg, "y is constant") || endsWith(msg, "standardization step")) {
              jaspNg::jasp_validation_error(sprintf(
                "bootnet failed: %s. Please check if there are variables with little variance or few distinct observations.",
                msg
              ))
            }
            jaspNg::jasp_validation_error(sprintf("bootnet failed: %s", msg))
          }
        )
      })

      gmat <- as.matrix(fit$graph)
      dimnames(gmat) <- list(vars, vars)

      edge_col_mat <- NULL
      if (identical(estimator, "mgm")) {
        ec <- fit$results$edgecolor %||% fit$results$pairwise$edgecolor
        if (!is.null(ec)) edge_col_mat <- as.matrix(ec)
      }

      networks[[g_name]] <- list(
        graph       = gmat,
        labels      = vars,
        n_node      = nrow(gmat),
        n_person    = as.integer(fit$nPerson %||% nrow(gdf_safe)),
        edge_colors = edge_col_mat
      )
    }
  })

  list(
    mgm_incomplete = FALSE,
    mgm_types      = if (!is.null(mgm_info)) mgm_info$type else NULL,
    was_binarized  = was_binarized,
    networks       = networks,
    group_names    = names(networks),
    is_grouped     = sp$is_grouped
  )
}

step_na_compute_centrality <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    graphs_list, vars, norm_mode, weighted, signed
) {
  out <- vector("list", length(graphs_list))
  names(out) <- names(graphs_list)

  for (g_name in names(graphs_list)) {
    gmat <- graphs_list[[g_name]]
    cent <- .net_with_null_device(
      suppressWarnings(qgraph::centrality(gmat, weighted = isTRUE(weighted), signed = isTRUE(signed), all.shortest.paths = FALSE))
    )
    tb <- data.frame(
      betweenness        = as.numeric(cent$Betweenness),
      closeness          = as.numeric(cent$Closeness),
      inDegree           = as.numeric(cent$InDegree),
      outDegree          = as.numeric(cent$OutDegree),
      inExpectedInfluence  = as.numeric(cent$InExpectedInfluence),
      outExpectedInfluence = as.numeric(cent$OutExpectedInfluence),
      stringsAsFactors = FALSE
    )

    w_check <- gmat
    if (isTRUE(weighted)) w_check <- sign(w_check)
    if (isTRUE(signed))   w_check <- abs(w_check)
    is_directed <- !base::isSymmetric.matrix(w_check, tol = 1e-12)

    if (!is_directed) {
      tb$betweenness <- tb$betweenness / 2
      res_df <- data.frame(
        betweenness       = tb$betweenness,
        closeness         = tb$closeness,
        strength          = tb$outDegree,
        expectedInfluence = tb$outExpectedInfluence,
        stringsAsFactors  = FALSE
      )
    } else {
      res_df <- data.frame(
        betweenness       = tb$betweenness,
        closeness         = tb$closeness,
        strength          = tb$inDegree,
        expectedInfluence = tb$outExpectedInfluence,
        stringsAsFactors  = FALSE
      )
    }

    if (identical(norm_mode, "normalized")) {
      for (ci in seq_len(ncol(res_df))) {
        vals <- res_df[[ci]]
        valid <- is.finite(vals)
        if (sum(valid) > 0L) {
          obs <- vals[valid] - mean(vals[valid])
          stdev <- sqrt(sum(obs^2) / max(1, length(obs) - 1))
          res_df[valid, ci] <- if (stdev == 0) obs else obs / stdev
        }
      }
    } else if (identical(norm_mode, "relative")) {
      for (ci in seq_len(ncol(res_df))) {
        vals <- res_df[[ci]]
        mx <- suppressWarnings(max(abs(vals), na.rm = TRUE))
        if (is.finite(mx) && mx != 0) {
          res_df[[ci]] <- vals / mx
        }
      }
    }

    res_df$node <- vars
    res_df <- res_df[, c("node", "betweenness", "closeness", "strength", "expectedInfluence"), drop = FALSE]
    out[[g_name]] <- res_df
  }
  out
}

step_na_compute_clustering <- jaspNg::jasp_step(cache = "auto") %jasp% function(graphs_list, vars) {
  out <- vector("list", length(graphs_list))
  names(out) <- names(graphs_list)
  unstd_cols <- list()

  for (g_idx in seq_along(graphs_list)) {
    g_name <- names(graphs_list)[g_idx]
    gmat <- graphs_list[[g_name]]

    # Use safe ASCII node names so qgraph::clusteringTable never chokes on special chars
    amap <- jaspNg::jasp_alias_map(vars, prefix = "c")
    g_safe <- gmat
    dimnames(g_safe) <- list(unname(amap$to_safe), unname(amap$to_safe))

    clust_raw <- .net_with_null_device({
      tryCatch(
        suppressWarnings(qgraph::clusteringTable(g_safe, labels = unname(amap$to_safe), standardized = FALSE)),
        error = function(e) NULL
      )
    })

    if (is.null(clust_raw) || nrow(clust_raw) == 0L) {
      out[[g_name]] <- data.frame(
        node   = vars,
        Barrat = NA_real_, Onnela = NA_real_, WS = NA_real_, Zhang = NA_real_,
        stringsAsFactors = FALSE
      )
      next
    }

    wide <- reshape2::dcast(clust_raw, graph + node + type ~ measure, value.var = "value")
    tb <- wide[, setdiff(colnames(wide), c("graph", "type")), drop = FALSE]
    # Reorder rows to match vars
    row_ord <- match(unname(amap$to_safe), as.character(tb$node))
    tb <- tb[row_ord, , drop = FALSE]
    tb$node <- vars

    meas_cols <- sort(setdiff(colnames(tb), "node"))
    tb <- tb[, c("node", meas_cols), drop = FALSE]

    for (m in meas_cols) {
      v <- as.numeric(tb[[m]])
      v_centered <- v - mean(v, na.rm = TRUE)
      sdx <- stats::sd(v_centered, na.rm = TRUE)
      if (!is.na(sdx) && sdx > sqrt(.Machine$double.eps)) {
        v_centered <- v_centered / sdx
      } else {
        unstd_cols[[length(unstd_cols) + 1L]] <- paste0(m, g_idx)
      }
      if (all(is.na(v_centered) | v_centered < sqrt(.Machine$double.eps))) {
        v_centered[!is.na(v_centered)] <- 0
      }
      tb[[m]] <- v_centered
    }
    out[[g_name]] <- tb
  }

  list(tables = out, unstandardized_cols = unique(unlist(unstd_cols)))
}

step_na_compute_layout <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    graphs_list, layout_mode, repulsion
) {
  .net_compute_average_layout(graphs_list, layout_mode = layout_mode, repulsion = repulsion)
}

step_na_bootstrap <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    view, vars, display_vars, grp_var, estimator, cor_method, tuning, missing_vals,
    ising_est, rule, n_folds, weighted, signed, split_mode, criterion, sample_size,
    thresh_box, thresh_val, thresh_method, mgm_cont, mgm_cat, mgm_cnt,
    qml_type_keys, qml_type_vals, boot_samples, boot_type, set_seed, seed
) {
  df <- view$to_data_frame()
  qml_type_map <- if (length(qml_type_keys) > 0L) stats::setNames(qml_type_vals, qml_type_keys) else character(0)

  if (identical(missing_vals, "listwise")) {
    check_cols <- c(vars, if (!is.null(grp_var) && nzchar(grp_var)) grp_var)
    df <- df[stats::complete.cases(df[, check_cols, drop = FALSE]), , drop = FALSE]
  } else if (!is.null(grp_var) && nzchar(grp_var)) {
    df <- df[!is.na(df[[grp_var]]), , drop = FALSE]
  }

  sp <- .net_split_by_group(df, vars, grp_var)
  groups_prep <- lapply(sp$groups, .na_prepare_group_df,
                        vars = vars, estimator = estimator,
                        cor_method = cor_method, qml_type_map = qml_type_map)

  mgm_info <- if (identical(estimator, "mgm")) {
    .na_resolve_mgm_types(vars, mgm_cont, mgm_cat, mgm_cnt, groups_prep[[1L]])
  } else {
    NULL
  }

  amap <- jaspNg::jasp_alias_map(vars, prefix = "n")
  safe_to_disp <- stats::setNames(display_vars, unname(amap$to_safe))

  bn_spec <- .na_build_bootnet_dots(
    estimator     = estimator,
    cor_method    = cor_method,
    tuning        = tuning,
    missing_vals  = missing_vals,
    ising_est     = ising_est,
    rule          = rule,
    n_folds       = n_folds,
    weighted      = weighted,
    signed        = signed,
    split_mode    = split_mode,
    criterion     = criterion,
    sample_size   = sample_size,
    thresh_box    = thresh_box,
    thresh_val    = thresh_val,
    thresh_method = thresh_method,
    mgm_types     = if (!is.null(mgm_info)) mgm_info$type else NULL,
    mgm_levels    = if (!is.null(mgm_info)) mgm_info$level else NULL
  )

  is_subset_boot <- boot_type %in% c("case", "person", "node")
  boot_results <- list()

  jaspNg::jasp_with_optional_seed(set_seed, seed, {
    for (g_name in names(groups_prep)) {
      jaspNg::jasp_check_cancelled()
      gdf_safe <- jaspNg::jasp_rename_to_safe(groups_prep[[g_name]], amap)

      bt_res <- .net_with_null_device({
        tryCatch(
          suppressWarnings(suppressMessages({
            utils::capture.output({
              net_obj <- bootnet::estimateNetwork(
                data    = gdf_safe,
                default = bn_spec$bn_est,
                .dots   = bn_spec$dots,
                verbose = FALSE
              )
              # ALWAYS pin nCores = 1L (no snow clusters inside OS sandbox!)
              bt <- bootnet::bootnet(
                data       = net_obj,
                nBoots     = as.integer(boot_samples),
                type       = boot_type,
                nCores     = 1L,
                statistics = c("edge", "strength", "closeness", "betweenness"),
                verbose    = FALSE
              )
            }, type = "message")
            list(ok = TRUE, bt = bt, n_person = nrow(gdf_safe), n_node = ncol(gdf_safe))
          })),
          error = function(e) list(ok = FALSE, error = conditionMessage(e))
        )
      })

      if (!isTRUE(bt_res$ok)) {
        boot_results[[g_name]] <- list(ok = FALSE, error = bt_res$error)
        next
      }

      bt <- bt_res$bt
      entry <- list(
        ok             = TRUE,
        is_subset_boot = is_subset_boot,
        boot_type      = boot_type,
        n_person       = bt_res$n_person,
        n_node         = bt_res$n_node
      )

      if (is_subset_boot) {
        # Case/person/node-dropping stability summaries + CS-coefficients
        cs_vals <- tryCatch(
          suppressWarnings(bootnet::corStability(bt, verbose = FALSE)),
          error = function(e) NULL
        )
        entry$cs_coeff <- if (!is.null(cs_vals)) as.list(cs_vals) else NULL

        extract_stab <- function(stats_vec) {
          sm <- tryCatch(
            suppressWarnings(as.data.frame(summary(bt, statistics = stats_vec))),
            error = function(e) NULL
          )
          if (is.null(sm) || nrow(sm) == 0L) return(NULL)
          denom <- if (identical(boot_type, "node")) bt_res$n_node else bt_res$n_person
          num_col <- if (identical(boot_type, "node")) sm$nNode else sm$nPerson
          out_df <- data.frame(
            statistic = .net_firstup(as.character(sm$type)),
            pct       = 100 * as.numeric(num_col) / max(1, denom),
            mean_cor  = as.numeric(sm$mean),
            ci_lower  = as.numeric(sm$q2.5),
            ci_upper  = as.numeric(sm$q97.5),
            stringsAsFactors = FALSE
          )
          out_df[is.finite(out_df$mean_cor) & is.finite(out_df$ci_lower) & is.finite(out_df$ci_upper), , drop = FALSE]
        }

        entry$edge_stability <- extract_stab("edge")
        entry$cent_stability <- extract_stab(c("strength", "closeness", "betweenness"))
      } else {
        # Nonparametric / parametric / jackknife: edge accuracy CI + centrality difference matrix
        edge_sm <- tryCatch(
          suppressWarnings(as.data.frame(summary(bt, statistics = "edge"))),
          error = function(e) NULL
        )
        if (!is.null(edge_sm) && nrow(edge_sm) > 0L) {
          n1_disp <- unname(safe_to_disp[as.character(edge_sm$node1)])
          n2_disp <- unname(safe_to_disp[as.character(edge_sm$node2)])
          n1_disp[is.na(n1_disp)] <- as.character(edge_sm$node1)[is.na(n1_disp)]
          n2_disp[is.na(n2_disp)] <- as.character(edge_sm$node2)[is.na(n2_disp)]
          entry$edge_accuracy <- data.frame(
            edge_label = paste0(n1_disp, " - ", n2_disp),
            sample     = as.numeric(edge_sm$sample),
            boot_mean  = as.numeric(edge_sm$mean),
            ci_lower   = as.numeric(edge_sm$q2.5),
            ci_upper   = as.numeric(edge_sm$q97.5),
            stringsAsFactors = FALSE
          )
        }

        # Pairwise bootstrap difference matrices for strength / betweenness / closeness
        diff_panels <- list()
        bt_samp <- bt$sampleTable
        bt_boot <- bt$bootTable
        for (st in c("strength", "betweenness", "closeness")) {
          sub_s <- bt_samp[bt_samp$type == st, , drop = FALSE]
          sub_b <- bt_boot[bt_boot$type == st, , drop = FALSE]
          if (nrow(sub_s) == 0L || nrow(sub_b) == 0L) next

          # Order nodes by sample value (ascending like bootnet order = "sample")
          sub_s <- sub_s[order(sub_s$value, decreasing = FALSE), , drop = FALSE]
          ids_safe <- as.character(sub_s$id)
          ids_disp <- unname(safe_to_disp[ids_safe])
          ids_disp[is.na(ids_disp)] <- ids_safe[is.na(ids_disp)]
          samp_vals <- stats::setNames(as.numeric(sub_s$value), ids_safe)

          # Compute bootstrap quantile 95% CI of (val_i - val_j) for each pair
          boot_wide <- tryCatch(
            reshape2::dcast(sub_b, name ~ id, value.var = "value", fun.aggregate = mean),
            error = function(e) NULL
          )
          if (is.null(boot_wide) || nrow(boot_wide) == 0L) next

          grid_rows <- list()
          r_k <- 0L
          for (i in seq_along(ids_safe)) {
            for (j in seq_along(ids_safe)) {
              r_k <- r_k + 1L
              id_i <- ids_safe[i]
              id_j <- ids_safe[j]
              if (i == j) {
                grid_rows[[r_k]] <- list(
                  id1        = ids_disp[i],
                  id2        = ids_disp[j],
                  status     = "Sample value",
                  diag_label = sprintf("%.2f", samp_vals[[id_i]]),
                  detail     = sprintf("Sample = %.3f", samp_vals[[id_i]])
                )
              } else {
                vi <- if (id_i %in% names(boot_wide)) as.numeric(boot_wide[[id_i]]) else NA_real_
                vj <- if (id_j %in% names(boot_wide)) as.numeric(boot_wide[[id_j]]) else NA_real_
                diffs <- vi - vj
                diffs <- diffs[is.finite(diffs)]
                is_sig <- FALSE
                ci_txt <- "NA"
                if (length(diffs) >= 2L) {
                  qs <- stats::quantile(diffs, probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE)
                  is_sig <- (qs[1L] > 0) || (qs[2L] < 0)
                  ci_txt <- sprintf("95%% diff CI [%.3f, %.3f]", qs[1L], qs[2L])
                }
                grid_rows[[r_k]] <- list(
                  id1        = ids_disp[i],
                  id2        = ids_disp[j],
                  status     = if (is_sig) "Significant (p < .05)" else "Not significant",
                  diag_label = "",
                  detail     = ci_txt
                )
              }
            }
          }
          diff_panels[[.net_firstup(st)]] <- do.call(rbind, lapply(grid_rows, as.data.frame, stringsAsFactors = FALSE))
        }
        entry$cent_difference <- diff_panels
      }

      boot_results[[g_name]] <- entry
    }
  })

  boot_results
}

# ── Main Exported Analysis Entry Point ────────────────────────────────────────

#' Classical Network Analysis (`NetworkAnalysis`) for NEO JASP.
#' @export
NetworkAnalysis <- jaspNg::jasp_analysis(
  "NetworkAnalysis",
  options    = NetworkAnalysisOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()
  vars <- opts$variables
  grp_var <- opts$grouping_variable
  if (!is.null(grp_var) && !nzchar(grp_var)) grp_var <- NULL

  # Empty placeholder summary table when < 3 variables selected (matches Classic)
  if (length(vars) < 3L) {
    report$table(
      id      = "summary_of_network",
      title   = "Summary of Network",
      columns = list(
        jaspNg::jasp_col("nodes",    "Number of nodes",          "int"),
        jaspNg::jasp_col("non_zero", "Number of non-zero edges", "string"),
        jaspNg::jasp_col("sparsity", "Sparsity",                 "number")
      ),
      rows = list()
    )
    return(report)
  }

  display_vars <- .net_display_names(vars, data = data)
  qml_tmap <- jaspNg::jasp_qml_type_map(opts, "variables")

  # Select ONLY required columns for minimal Arrow I/O and tight CAS key
  sel_cols <- unique(c(
    vars,
    if (!is.null(grp_var)) grp_var
  ))
  view <- data$select(sel_cols)

  # Step 1: Estimate networks (cached)
  est <- step_na_estimate_networks(
    view          = view,
    vars          = vars,
    display_vars  = display_vars,
    grp_var       = grp_var %||% "",
    estimator     = opts$estimator,
    cor_method    = opts$correlation_method,
    tuning        = opts$tuning_parameter,
    missing_vals  = opts$missing_values,
    ising_est     = opts$ising_estimator,
    rule          = opts$rule,
    n_folds       = opts$n_folds,
    weighted      = opts$weighted_network,
    signed        = opts$signed_network,
    split_mode    = opts$split,
    criterion     = opts$criterion,
    sample_size   = opts$sample_size,
    thresh_box    = opts$threshold_box,
    thresh_val    = opts$threshold_value,
    thresh_method = opts$threshold_method,
    mgm_cont      = opts$mgm_continuous_variables,
    mgm_cat       = opts$mgm_categorical_variables,
    mgm_cnt       = opts$mgm_count_variables,
    qml_type_keys = names(qml_tmap),
    qml_type_vals = unname(as.character(qml_tmap)),
    set_seed      = opts$set_seed,
    seed          = opts$seed
  )

  # If MGM variables are not yet categorized, show empty summary table + footnote
  if (isTRUE(est$mgm_incomplete)) {
    report$table(
      id        = "summary_of_network",
      title     = "Summary of Network",
      columns   = list(
        jaspNg::jasp_col("nodes",    "Number of nodes",          "int"),
        jaspNg::jasp_col("non_zero", "Number of non-zero edges", "string"),
        jaspNg::jasp_col("sparsity", "Sparsity",                 "number")
      ),
      rows      = list(),
      footnotes = c(est$mgm_message)
    )
    return(report)
  }

  networks    <- est$networks
  group_names <- est$group_names
  n_graphs    <- length(networks)
  graphs_list <- lapply(networks, `[[`, "graph")

  # Layout resolution (user data layout vs cached spring/circle)
  layout_msg <- NULL
  layout_mat <- NULL
  if (identical(opts$layout, "data") &&
      !is.null(opts$layout_x) && nzchar(opts$layout_x) &&
      !is.null(opts$layout_y) && nzchar(opts$layout_y)) {
    lay_df <- data$select(c(opts$layout_x, opts$layout_y))$to_data_frame()
    lay_df <- lay_df[stats::complete.cases(lay_df), , drop = FALSE]
    u_lay <- .net_sanitize_layout_data(
      variables     = vars,
      layout_x_data = lay_df[[1L]],
      layout_y_data = lay_df[[2L]],
      name_x        = opts$layout_x,
      name_y        = opts$layout_y,
      data          = data
    )
    if (!isTRUE(u_lay$layout_invalid) && !is.null(u_lay$layout_data)) {
      layout_mat <- u_lay$layout_data
    } else {
      layout_msg <- u_lay$message
      layout_mat <- step_na_compute_layout(graphs_list, "circle", opts$layout_spring_repulsion)
    }
  } else {
    eff_layout <- if (identical(opts$layout, "data")) "circle" else opts$layout
    layout_mat <- step_na_compute_layout(graphs_list, eff_layout, opts$layout_spring_repulsion)
  }

  # ── 1. Summary of Network Table ─────────────────────────────────────────────
  summary_footnotes <- character(0)
  if (isTRUE(est$was_binarized)) {
    summary_footnotes <- c(summary_footnotes, sprintf("Data was binarized using %s.", opts$split))
  }
  if (!is.null(layout_msg)) {
    summary_footnotes <- c(summary_footnotes, paste("Warning:", layout_msg))
  }
  if (opts$min_edge_strength != 0) {
    ignored <- vapply(graphs_list, function(g) all(abs(g) <= opts$min_edge_strength), logical(1L))
    if (any(ignored)) {
      if (n_graphs == 1L) {
        summary_footnotes <- c(summary_footnotes,
          "Warning: Minimum edge strength ignored in the network plot because it was larger than the absolute value of the strongest edge.")
      } else {
        summary_footnotes <- c(summary_footnotes, sprintf(
          "Warning: Minimum edge strength ignored in the network plot of group%s %s because it was larger than the absolute value of the strongest edge.",
          if (sum(ignored) > 1L) "s" else "",
          paste(group_names[ignored], collapse = ", ")
        ))
      }
    }
  }
  if (xor(isTRUE(opts$bootstrap), opts$bootstrap_samples > 0L)) {
    summary_footnotes <- c(summary_footnotes,
      "Warning: Bootstrapping is only done when 'Bootstrap network' is ticked and 'Number of bootstraps' is larger than 0.")
  }

  # Save layout columns to dataset if requested
  if (isTRUE(opts$layout_saved_to_data) && !identical(opts$layout, "data") && !is.null(layout_mat)) {
    if (!nzchar(trimws(opts$computed_layout_x)) || !nzchar(trimws(opts$computed_layout_y))) {
      summary_footnotes <- c(summary_footnotes, "Please supply a name for both the x and y-coordinates of the layout.")
    } else {
      n_rows_ds <- data$num_rows %||% nrow(view$to_data_frame())
      n_emit <- min(length(vars), n_rows_ds)
      if (n_emit > 0L) {
        base_rids <- view$to_data_frame(include_row_id = TRUE)[["__row_id"]]
        emit_rids <- if (!is.null(base_rids) && length(base_rids) >= n_emit) base_rids[seq_len(n_emit)] else seq_len(n_emit) - 1L
        report$output_column(
          key         = "layout_x",
          name        = opts$computed_layout_x,
          values      = paste(display_vars[seq_len(n_emit)], "=", signif(layout_mat[seq_len(n_emit), 1L], 6)),
          column_type = "nominal",
          row_ids     = emit_rids
        )
        report$output_column(
          key         = "layout_y",
          name        = opts$computed_layout_y,
          values      = paste(display_vars[seq_len(n_emit)], "=", signif(layout_mat[seq_len(n_emit), 2L], 6)),
          column_type = "nominal",
          row_ids     = emit_rids
        )
      }
    }
  }

  summary_cols <- list()
  if (n_graphs > 1L) {
    summary_cols[[length(summary_cols) + 1L]] <- jaspNg::jasp_col("info", "Network", "string")
  }
  summary_cols <- c(summary_cols, list(
    jaspNg::jasp_col("nodes",    "Number of nodes",          "int"),
    jaspNg::jasp_col("non_zero", "Number of non-zero edges", "string"),
    jaspNg::jasp_col("sparsity", "Sparsity",                 "number")
  ))

  n_var <- length(vars)
  n_possible <- (n_var * (n_var - 1L)) %/% 2L
  summary_rows <- lapply(seq_len(n_graphs), function(i) {
    g <- graphs_list[[i]]
    ut <- g[upper.tri(g, diag = FALSE)]
    row <- list(
      nodes    = as.integer(nrow(g)),
      non_zero = paste(sum(ut != 0), "/", n_possible),
      sparsity = mean(ut == 0)
    )
    if (n_graphs > 1L) row <- c(list(info = group_names[i]), row)
    row
  })

  report$table(
    id        = "summary_of_network",
    title     = "Summary of Network",
    columns   = summary_cols,
    rows      = summary_rows,
    footnotes = if (length(summary_footnotes) > 0L) summary_footnotes else NULL
  )

  # ── 2. Centrality Table & Plot ──────────────────────────────────────────────
  need_centrality <- isTRUE(opts$centrality_table) || isTRUE(opts$centrality_plot)
  cent_list <- if (need_centrality) {
    step_na_compute_centrality(
      graphs_list = graphs_list,
      vars        = vars,
      norm_mode   = opts$centrality_normalization,
      weighted    = opts$weighted_network,
      signed      = opts$signed_network
    )
  } else {
    NULL
  }

  if (isTRUE(opts$centrality_table) && !is.null(cent_list)) {
    cent_cols <- list(jaspNg::jasp_col("variable", "Variable", "string"))
    for (i in seq_len(n_graphs)) {
      ot <- group_names[i]
      cent_cols <- c(cent_cols, list(
        jaspNg::jasp_col(paste0("betweenness_", i),       "Betweenness",        "number", overtitle = ot),
        jaspNg::jasp_col(paste0("closeness_", i),         "Closeness",          "number", overtitle = ot),
        jaspNg::jasp_col(paste0("strength_", i),          "Strength",           "number", overtitle = ot),
        jaspNg::jasp_col(paste0("expected_influence_", i), "Expected influence", "number", overtitle = ot)
      ))
    }
    cent_rows <- lapply(seq_len(n_var), function(r) {
      row <- list(variable = display_vars[r])
      for (i in seq_len(n_graphs)) {
        cdf <- cent_list[[i]]
        row[[paste0("betweenness_", i)]]        <- cdf$betweenness[r]
        row[[paste0("closeness_", i)]]          <- cdf$closeness[r]
        row[[paste0("strength_", i)]]           <- cdf$strength[r]
        row[[paste0("expected_influence_", i)]] <- cdf$expectedInfluence[r]
      }
      row
    })
    report$table(
      id      = "centrality_table",
      title   = "Centrality measures per variable",
      columns = cent_cols,
      rows    = cent_rows
    )
  }

  # ── 3. Clustering Table & Plot ──────────────────────────────────────────────
  need_clustering <- isTRUE(opts$clustering_table) || isTRUE(opts$clustering_plot)
  clust_res <- if (need_clustering) {
    step_na_compute_clustering(graphs_list = graphs_list, vars = vars)
  } else {
    NULL
  }

  if (isTRUE(opts$clustering_table) && !is.null(clust_res)) {
    clust_tables <- clust_res$tables
    clust_cols <- list(jaspNg::jasp_col("variable", "Variable", "string"))
    meas_per_graph <- lapply(clust_tables, function(tb) setdiff(colnames(tb), "node"))
    for (i in seq_len(n_graphs)) {
      ot <- group_names[i]
      for (m in meas_per_graph[[i]]) {
        clust_cols[[length(clust_cols) + 1L]] <- jaspNg::jasp_col(paste0(m, "_", i), m, "number", overtitle = ot)
      }
    }
    clust_rows <- lapply(seq_len(n_var), function(r) {
      row <- list(variable = display_vars[r])
      for (i in seq_len(n_graphs)) {
        tb <- clust_tables[[i]]
        for (m in meas_per_graph[[i]]) {
          row[[paste0(m, "_", i)]] <- tb[[m]][r]
        }
      }
      row
    })
    clust_fn <- character(0)
    if (length(clust_res$unstandardized_cols) > 0L) {
      clust_fn <- c(clust_fn, "Coefficient could not be standardized because the variance is too small.")
    }
    report$table(
      id        = "clustering_table",
      title     = "Clustering measures per variable",
      columns   = clust_cols,
      rows      = clust_rows,
      footnotes = if (length(clust_fn) > 0L) clust_fn else NULL
    )
  }

  # ── 4. Network Plot(s) ──────────────────────────────────────────────────────
  if (isTRUE(opts$network_plot)) {
    node_groups <- .net_resolve_node_groups(vars, opts)
    leg_flags <- .net_legend_flags(n_graphs, opts$legend, opts$legend_specific_plot_number, has_legend_content = TRUE)
    for (i in seq_len(n_graphs)) {
      g_name <- group_names[i]
      pid <- if (n_graphs == 1L) "network_plot" else paste0("network_plot_", i, "_", jaspNg::jasp_slug_id(g_name))
      ptitle <- if (n_graphs == 1L) "Network Plot" else paste0("Network Plot — ", g_name)
      spec <- .plot_network_graph(
        w_mat          = graphs_list[[i]],
        layout         = layout_mat,
        display_labels = display_vars,
        opts           = opts,
        show_legend    = leg_flags[i],
        node_groups    = node_groups,
        mgm_types      = est$mgm_types,
        method         = "frequentist"
      )
      report$plot(pid, ptitle, spec, width = 460L, height = 400L)
    }
  }

  # ── 5. Centrality Plot ──────────────────────────────────────────────────────
  if (isTRUE(opts$centrality_plot) && !is.null(cent_list)) {
    sel_flags <- c(
      Betweenness          = isTRUE(opts$betweenness),
      Closeness            = isTRUE(opts$closeness),
      Strength             = isTRUE(opts$strength),
      `Expected Influence` = isTRUE(opts$expected_influence)
    )
    sel_measures <- names(sel_flags)[sel_flags]
    if (length(sel_measures) > 0L) {
      long_rows <- list()
      for (i in seq_len(n_graphs)) {
        cdf <- cent_list[[i]]
        g_lbl <- group_names[i]
        m_map <- c(
          Betweenness          = "betweenness",
          Closeness            = "closeness",
          Strength             = "strength",
          `Expected Influence` = "expectedInfluence"
        )
        for (m_lbl in sel_measures) {
          long_rows[[length(long_rows) + 1L]] <- data.frame(
            node    = display_vars,
            measure = m_lbl,
            value   = as.numeric(cdf[[m_map[[m_lbl]]]]),
            group   = g_lbl,
            stringsAsFactors = FALSE
          )
        }
      }
      long_df <- do.call(rbind, long_rows)
      grp_title <- if (!is.null(grp_var)) .net_display_names(grp_var, data = data)[1L] else "Network"
      spec_cent <- .plot_centrality_or_clustering(long_df, sel_measures, opts, group_title = grp_title, has_ci = FALSE)
      report$plot("centrality_plot", "Centrality Plot", spec_cent, width = as.integer(200L + 130L * length(sel_measures)), height = 340L)
    }
  }

  # ── 6. Clustering Plot ──────────────────────────────────────────────────────
  if (isTRUE(opts$clustering_plot) && !is.null(clust_res)) {
    clust_tables <- clust_res$tables
    all_meas <- unique(unlist(lapply(clust_tables, function(tb) setdiff(colnames(tb), "node"))))
    if (length(all_meas) > 0L) {
      long_rows <- list()
      for (i in seq_len(n_graphs)) {
        tb <- clust_tables[[i]]
        g_lbl <- group_names[i]
        for (m in all_meas) {
          vals <- if (m %in% colnames(tb)) as.numeric(tb[[m]]) else rep(NA_real_, n_var)
          long_rows[[length(long_rows) + 1L]] <- data.frame(
            node    = display_vars,
            measure = m,
            value   = vals,
            group   = g_lbl,
            stringsAsFactors = FALSE
          )
        }
      }
      long_df <- do.call(rbind, long_rows)
      grp_title <- if (!is.null(grp_var)) .net_display_names(grp_var, data = data)[1L] else "Network"
      spec_clust <- .plot_centrality_or_clustering(long_df, all_meas, opts, group_title = grp_title, has_ci = FALSE)
      report$plot("clustering_plot", "Clustering Plot", spec_clust, width = 560L, height = 340L)
    }
  }

  # ── 7. Bootstrap Summary Table & Plots ──────────────────────────────────────
  if (isTRUE(opts$bootstrap) && opts$bootstrap_samples > 0L) {
    boot_res <- step_na_bootstrap(
      view          = view,
      vars          = vars,
      display_vars  = display_vars,
      grp_var       = grp_var %||% "",
      estimator     = opts$estimator,
      cor_method    = opts$correlation_method,
      tuning        = opts$tuning_parameter,
      missing_vals  = opts$missing_values,
      ising_est     = opts$ising_estimator,
      rule          = opts$rule,
      n_folds       = opts$n_folds,
      weighted      = opts$weighted_network,
      signed        = opts$signed_network,
      split_mode    = opts$split,
      criterion     = opts$criterion,
      sample_size   = opts$sample_size,
      thresh_box    = opts$threshold_box,
      thresh_val    = opts$threshold_value,
      thresh_method = opts$threshold_method,
      mgm_cont      = opts$mgm_continuous_variables,
      mgm_cat       = opts$mgm_categorical_variables,
      mgm_cnt       = opts$mgm_count_variables,
      qml_type_keys = names(qml_tmap),
      qml_type_vals = unname(as.character(qml_tmap)),
      boot_samples  = opts$bootstrap_samples,
      boot_type     = opts$bootstrap_type,
      set_seed      = opts$set_seed,
      seed          = opts$seed
    )

    bt_label <- .net_firstup(opts$bootstrap_type)
    report$table(
      id      = "bootstrap_summary",
      title   = "Bootstrap summary of Network",
      columns = list(
        jaspNg::jasp_col("type",              "Type",                 "string"),
        jaspNg::jasp_col("bootstrap_samples", "Number of bootstraps", "int")
      ),
      rows = list(list(
        type              = bt_label,
        bootstrap_samples = as.integer(opts$bootstrap_samples)
      ))
    )

    # Emit CS-coefficient table if case/person/node bootstrap returned CS values
    is_subset <- opts$bootstrap_type %in% c("case", "person", "node")
    if (is_subset) {
      cs_rows <- list()
      for (g_name in names(boot_res)) {
        br <- boot_res[[g_name]]
        if (isTRUE(br$ok) && !is.null(br$cs_coeff) && length(br$cs_coeff) > 0L) {
          for (st_nm in names(br$cs_coeff)) {
            row <- list(
              statistic = .net_firstup(st_nm),
              cs_cor_07 = as.numeric(br$cs_coeff[[st_nm]])
            )
            if (n_graphs > 1L) row <- c(list(network = g_name), row)
            cs_rows[[length(cs_rows) + 1L]] <- row
          }
        }
      }
      if (length(cs_rows) > 0L) {
        cs_cols <- list()
        if (n_graphs > 1L) cs_cols[[1L]] <- jaspNg::jasp_col("network", "Network", "string")
        cs_cols <- c(cs_cols, list(
          jaspNg::jasp_col("statistic", "Statistic",          "string"),
          jaspNg::jasp_col("cs_cor_07", "CS-coefficient (0.7)", "number")
        ))
        report$table(
          id      = "bootstrap_cs_table",
          title   = "Correlation Stability (CS) Coefficients",
          columns = cs_cols,
          rows    = cs_rows,
          footnotes = c("Maximum drop proportion to retain correlation >= 0.7 with 95% probability.")
        )
      }
    }

    # Edge bootstrap plots
    if (isTRUE(opts$statistics_edges)) {
      for (i in seq_len(n_graphs)) {
        g_name <- group_names[i]
        br <- boot_res[[g_name]]
        pid <- if (n_graphs == 1L) "bootstrap_edge_plot" else paste0("bootstrap_edge_plot_", i, "_", jaspNg::jasp_slug_id(g_name))
        ptitle <- if (n_graphs == 1L) "Edge Stability" else paste0("Edge Stability — ", g_name)

        if (!isTRUE(br$ok)) {
          report$callout(pid, paste("Bootstrap failed:", br$error), level = "warning", title = ptitle)
          next
        }
        if (isTRUE(br$is_subset_boot)) {
          if (!is.null(br$edge_stability) && nrow(br$edge_stability) > 0L) {
            x_ttl <- if (identical(opts$bootstrap_type, "node")) "Sampled nodes (%)" else "Sampled cases (%)"
            cs_edge <- if (!is.null(br$cs_coeff$edge)) sprintf("CS(cor = 0.7) = %.3f", as.numeric(br$cs_coeff$edge)) else NULL
            spec <- .plot_bootstrap_stability(br$edge_stability, x_title = x_ttl, subtitle_text = cs_edge)
            report$plot(pid, ptitle, spec, width = 500L, height = 340L)
          }
        } else {
          if (!is.null(br$edge_accuracy) && nrow(br$edge_accuracy) > 0L) {
            spec <- .plot_bootstrap_edge_accuracy(br$edge_accuracy)
            report$plot(pid, ptitle, spec, width = 500L, height = max(280L, min(680L, as.integer(22L * nrow(br$edge_accuracy) + 70L))))
          }
        }
      }
    }

    # Centrality bootstrap plots
    if (isTRUE(opts$statistics_centrality)) {
      for (i in seq_len(n_graphs)) {
        g_name <- group_names[i]
        br <- boot_res[[g_name]]
        pid <- if (n_graphs == 1L) "bootstrap_centrality_plot" else paste0("bootstrap_centrality_plot_", i, "_", jaspNg::jasp_slug_id(g_name))
        ptitle <- if (n_graphs == 1L) "Centrality Stability" else paste0("Centrality Stability — ", g_name)

        if (!isTRUE(br$ok)) {
          report$callout(pid, paste("Bootstrap failed:", br$error), level = "warning", title = ptitle)
          next
        }
        if (isTRUE(br$is_subset_boot)) {
          if (!is.null(br$cent_stability) && nrow(br$cent_stability) > 0L) {
            x_ttl <- if (identical(opts$bootstrap_type, "node")) "Sampled nodes (%)" else "Sampled cases (%)"
            cs_parts <- character(0)
            if (!is.null(br$cs_coeff)) {
              for (nm in intersect(c("strength", "closeness", "betweenness"), names(br$cs_coeff))) {
                cs_parts <- c(cs_parts, sprintf("%s: %.2f", .net_firstup(nm), as.numeric(br$cs_coeff[[nm]])))
              }
            }
            sub_txt <- if (length(cs_parts) > 0L) paste("CS(cor = 0.7) —", paste(cs_parts, collapse = ", ")) else NULL
            spec <- .plot_bootstrap_stability(br$cent_stability, x_title = x_ttl, subtitle_text = sub_txt)
            report$plot(pid, ptitle, spec, width = 500L, height = 340L)
          }
        } else {
          if (!is.null(br$cent_difference) && length(br$cent_difference) > 0L) {
            spec <- .plot_bootstrap_difference(br$cent_difference)
            report$plot(pid, ptitle, spec, width = 620L, height = 320L)
          }
        }
      }
    }
  }

  report
}

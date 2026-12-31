# Classical Network Analysis (`NetworkAnalysis`) for NEO JASP R NG SDK.
# Uses bootnet / qgraph / huge with:
#   - Strict nCores = 1L and jaspNg::jasp_with_sandbox_guards()
#   - Safe column aliasing via jaspNg CRAN bridge (D11-safe)
#   - Content-addressed jasp_step(cache = "auto") separation between fit, centrality,
#     clustering, layout, and bootstrap
#   - Scale-invariant checks/standardization via jaspStatsNg and Vega-Lite v6 plots via jaspGraphsNg

# ── Typed QML Options Schema ──────────────────────────────────────────────────

NetworkAnalysisOptions <- do.call(jaspNg::jasp_options, c(
  list(
    variables                 = jaspNg::opt_vars(default = character(0)),
    grouping_variable         = jaspNg::opt_var(default = NULL),
    estimator                 = jaspNg::opt_enum(
      c("ebicGlasso", "cor", "pcor", "isingFit", "isingSampler", "huge", "adalasso", "mgm"),
      default = "ebicGlasso"
    ),

    # Plots & Tables toggles
    network_plot              = jaspNg::opt_bool(default = FALSE),
    centrality_plot           = jaspNg::opt_bool(default = FALSE),
    clustering_plot           = jaspNg::opt_bool(default = FALSE),
    centrality_table          = jaspNg::opt_bool(default = FALSE),
    clustering_table          = jaspNg::opt_bool(default = FALSE),

    # Analysis options
    correlation_method        = jaspNg::opt_enum(c("auto", "cor", "cov", "npn"), default = "auto"),
    centrality_normalization  = jaspNg::opt_enum(c("normalized", "relative", "raw"), default = "normalized"),
    weighted_network          = jaspNg::opt_bool(default = TRUE),
    signed_network            = jaspNg::opt_bool(default = TRUE),
    missing_values            = jaspNg::opt_enum(c("pairwise", "listwise"), default = "pairwise"),
    sample_size               = jaspNg::opt_enum(c("maximum", "minimim", "minimum"), default = "maximum"),
    ising_estimator           = jaspNg::opt_enum(
      c("pseudoLikelihood", "univariateRegressions", "bivariateRegressions", "logLinear"),
      default = "pseudoLikelihood"
    ),
    criterion                 = jaspNg::opt_enum(c("ebic", "ric", "stars", "cv"), default = "ebic"),
    rule                      = jaspNg::opt_enum(c("and", "or"), default = "and"),
    split                     = jaspNg::opt_enum(c("median", "mean"), default = "median"),
    tuning_parameter          = jaspNg::opt_number(default = 0.5, min = 0, max = 1),
    threshold_box             = jaspNg::opt_enum(c("value", "method"), default = "value"),
    threshold_value           = jaspNg::opt_number(default = 0.0, min = 0),
    threshold_method          = jaspNg::opt_enum(
      c("sig", "bonferroni", "locfdr", "holm", "hochberg", "hommel", "BH", "BY", "fdr"),
      default = "sig"
    ),
    n_folds                   = jaspNg::opt_int(default = 3L, min = 2L, alias = "nFolds"),
    mgm_continuous_variables  = jaspNg::opt_vars(default = character(0)),
    mgm_categorical_variables = jaspNg::opt_vars(default = character(0)),
    mgm_count_variables       = jaspNg::opt_vars(default = character(0)),

    # Bootstrap options
    bootstrap                 = jaspNg::opt_bool(default = FALSE),
    bootstrap_samples         = jaspNg::opt_int(default = 0L, min = 0L),
    bootstrap_parallel        = jaspNg::opt_bool(default = FALSE),
    bootstrap_type            = jaspNg::opt_enum(
      c("nonparametric", "case", "node", "parametric", "person", "jackknife"),
      default = "nonparametric"
    ),
    statistics_edges          = jaspNg::opt_bool(default = TRUE),
    statistics_centrality     = jaspNg::opt_bool(default = TRUE),

    # NetworkAnalysis-specific graphical & layout options
    max_edge_strength         = jaspNg::opt_number(default = 0.0, min = -100, max = 100),
    min_edge_strength         = jaspNg::opt_number(default = 0.0, min = -100, max = 100),
    mgm_variable_type_shown   = jaspNg::opt_enum(c("hide", "nodeColor", "nodeShape"), default = "nodeShape"),
    layout                    = jaspNg::opt_enum(c("spring", "circle", "data"), default = "spring"),
    layout_not_updated        = jaspNg::opt_bool(default = FALSE),
    betweenness               = jaspNg::opt_bool(default = TRUE),
    closeness                 = jaspNg::opt_bool(default = TRUE),
    strength                  = jaspNg::opt_bool(default = TRUE),
    expected_influence        = jaspNg::opt_bool(default = TRUE),
    layout_x                  = jaspNg::opt_var(default = NULL),
    layout_y                  = jaspNg::opt_var(default = NULL),
    layout_saved_to_data      = jaspNg::opt_bool(default = FALSE),
    computed_layout_x         = jaspNg::opt_string(default = ""),
    computed_layout_y         = jaspNg::opt_string(default = "")
  ),
  .net_common_graphical_options()
))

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
      if (is.numeric(x)) stats::median(x, na.rm = na.rm) else stats::quantile(x, probs = 0.5, type = 3, na.rm = na.rm)
    }
  } else {
    function(x, na.rm = TRUE) mean(as.numeric(x), na.rm = na.rm)
  }
}

.na_prepare_group_df <- function(df_raw, vars, estimator, cor_method, qml_type_map) {
  out <- df_raw[, vars, drop = FALSE]
  auto_ord_est <- estimator %in% c("ebicGlasso", "cor", "pcor") && identical(cor_method, "auto")
  for (v in vars) {
    col <- out[[v]]
    qtype <- jaspNg::jasp_safe_lookup(qml_type_map, v, default = "")
    if (auto_ord_est) {
      out[[v]] <- if (identical(qtype, "ordinal") || is.factor(col)) {
        jaspNg::jasp_to_factor(col, ordered = TRUE)
      } else {
        jaspNg::jasp_to_numeric(col)
      }
    } else if (identical(estimator, "mgm")) {
      out[[v]] <- if (is.factor(col) || is.character(col)) {
        as.integer(jaspNg::jasp_to_factor(col))
      } else {
        jaspNg::jasp_to_numeric(col)
      }
    } else if (is.factor(col) || is.character(col)) {
      num_try <- jaspNg::jasp_to_numeric(col)
      out[[v]] <- if (!all(is.na(num_try))) num_try else as.numeric(jaspNg::jasp_to_factor(col))
    } else {
      out[[v]] <- jaspNg::jasp_to_numeric(col)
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
    ctx_sfx <- if (length(groups_list) > 1L) sprintf(" in group '%s'", names(groups_list)[g_idx]) else ""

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

    num_df <- as.data.frame(lapply(gdf, as.numeric), stringsAsFactors = FALSE)
    for (j in seq_along(vars)) {
      col_num <- num_df[[j]]
      if (any(is.infinite(col_num))) {
        jaspNg::jasp_validation_error(sprintf("Variable '%s' contains infinite values%s.", display_vars[j], ctx_sfx))
      }
      v_obs <- jaspStatsNg::js_safe_var(col_num)
      if (is.na(v_obs) || v_obs <= .Machine$double.eps) {
        jaspNg::jasp_validation_error(sprintf("Variable '%s' has zero variance%s.", display_vars[j], ctx_sfx))
      }
    }

    cm <- if (identical(cor_method, "cov")) {
      suppressWarnings(try(stats::cov(num_df, use = "pairwise.complete.obs"), silent = TRUE))
    } else {
      try(jaspStatsNg::js_safe_cor_matrix(num_df), silent = TRUE)
    }
    if (inherits(cm, "try-error") || any(!is.finite(cm))) {
      jaspNg::jasp_validation_error(sprintf(
        "The variance-covariance/correlation matrix contains missing or non-finite values%s.", ctx_sfx
      ))
    }

    if (identical(estimator, "isingFit")) {
      bin_df <- jaspNg::jasp_with_sandbox_guards(
        bootnet::binarize(num_df, split = .na_split_fn(split_mode), verbose = FALSE, removeNArows = FALSE),
        suppress_warnings = TRUE
      )
      bad_vars <- display_vars[vapply(seq_along(vars), function(j) {
        tb <- table(bin_df[[j]])
        length(tb) < 2L || any(tb <= 1L)
      }, logical(1L))]
      if (length(bad_vars) > 0L) {
        jaspNg::jasp_validation_error(sprintf(
          "After binarizing the data too little variance remained in variable(s): %s.",
          paste(bad_vars, collapse = ", ")
        ))
      }
    }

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
  ising_arg <- switch(
    ising_est,
    "pseudoLikelihood"      = "pl",
    "univariateRegressions" = "uni",
    "bivariateRegressions"  = "bi",
    "logLinear"             = "ll",
    "pl"
  )
  dots <- list(
    corMethod  = if (identical(cor_method, "auto")) "cor_auto" else cor_method,
    tuning     = tuning,
    missing    = missing_vals,
    method     = ising_arg,
    rule       = toupper(rule),
    nFolds     = as.integer(n_folds),
    weighted   = isTRUE(weighted),
    signed     = isTRUE(signed),
    split      = .na_split_fn(split_mode),
    criterion  = criterion,
    sampleSize = if (identical(sample_size, "minimim")) "minimum" else sample_size,
    type       = mgm_types,
    lev        = mgm_levels,
    threshold  = if (identical(thresh_box, "value")) thresh_val else thresh_method
  )

  fun_args <- formals(utils::getFromNamespace(paste0("bootnet_", bn_est), ns = "bootnet"))
  dots <- dots[names(dots) %in% names(fun_args)]

  if ("missing" %in% names(dots)) {
    allowed_missing <- tryCatch(eval(fun_args[["missing"]]), error = function(e) "listwise")
    if (!isTRUE("pairwise" %in% allowed_missing)) dots[["missing"]] <- "listwise"
  }
  if (identical(bn_est, "huge") && identical(dots[["criterion"]], "cv")) {
    dots[["criterion"]] <- "ebic"
  } else if (identical(bn_est, "mgm")) {
    dots[["criterion"]] <- toupper(dots[["criterion"]])
    allowed_crit <- tryCatch(eval(fun_args[["criterion"]]), error = function(e) c("EBIC", "CV"))
    if (!(dots[["criterion"]] %in% allowed_crit)) dots[["criterion"]] <- "EBIC"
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

# Shared input preparation called inside step_na_estimate_networks & step_na_bootstrap
.na_prepare_estimation_inputs <- function(
    view, vars, grp_var, estimator, cor_method, tuning, missing_vals, ising_est,
    rule, n_folds, weighted, signed, split_mode, criterion, sample_size,
    thresh_box, thresh_val, thresh_method, mgm_cont, mgm_cat, mgm_cnt,
    qml_type_keys, qml_type_vals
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
  bn_spec <- if (is.null(mgm_info) || isTRUE(mgm_info$complete)) {
    .na_build_bootnet_dots(
      estimator = estimator, cor_method = cor_method, tuning = tuning,
      missing_vals = missing_vals, ising_est = ising_est, rule = rule,
      n_folds = n_folds, weighted = weighted, signed = signed,
      split_mode = split_mode, criterion = criterion, sample_size = sample_size,
      thresh_box = thresh_box, thresh_val = thresh_val, thresh_method = thresh_method,
      mgm_types  = if (!is.null(mgm_info)) mgm_info$type  else NULL,
      mgm_levels = if (!is.null(mgm_info)) mgm_info$level else NULL
    )
  } else {
    NULL
  }
  list(sp = sp, groups_prep = groups_prep, mgm_info = mgm_info, amap = amap, bn_spec = bn_spec)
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

  prep <- .na_prepare_estimation_inputs(
    view, vars, grp_var, estimator, cor_method, tuning, missing_vals, ising_est,
    rule, n_folds, weighted, signed, split_mode, criterion, sample_size,
    thresh_box, thresh_val, thresh_method, mgm_cont, mgm_cat, mgm_cnt,
    qml_type_keys, qml_type_vals
  )
  if (!is.null(prep$mgm_info) && !isTRUE(prep$mgm_info$complete)) {
    return(list(
      mgm_incomplete = TRUE,
      mgm_message    = "Please drag all variables to a particular type under \"Analysis options\".",
      networks       = list(),
      group_names    = prep$sp$group_levels,
      is_grouped     = prep$sp$is_grouped
    ))
  }

  .na_validate_group_data(
    prep$groups_prep, vars, display_vars, estimator, cor_method, split_mode,
    grp_var = grp_var, mgm_types = if (!is.null(prep$mgm_info)) prep$mgm_info$type else NULL
  )

  was_binarized <- FALSE
  if (estimator %in% c("isingFit", "isingSampler")) {
    all_vals <- unlist(lapply(prep$groups_prep, unlist, use.names = FALSE), use.names = FALSE)
    was_binarized <- !all(all_vals[!is.na(all_vals)] %in% c(0, 1))
  }

  networks <- stats::setNames(vector("list", length(prep$groups_prep)), names(prep$groups_prep))
  jaspNg::jasp_with_optional_seed(set_seed, seed, {
    for (g_name in names(prep$groups_prep)) {
      jaspNg::jasp_check_cancelled()
      gdf_safe <- jaspNg::jasp_rename_to_safe(prep$groups_prep[[g_name]], prep$amap)

      fit <- jaspNg::jasp_with_sandbox_guards(
        tryCatch(
          bootnet::estimateNetwork(
            data    = gdf_safe,
            default = prep$bn_spec$bn_est,
            .dots   = prep$bn_spec$dots,
            verbose = FALSE
          ),
          error = function(e) {
            msg <- jaspNg::jasp_decode_aliases(conditionMessage(e), prep$amap, data = stats::setNames(display_vars, vars))
            if (startsWith(msg, "y is constant") || endsWith(msg, "standardization step")) {
              jaspNg::jasp_validation_error(sprintf(
                "bootnet failed: %s. Please check if there are variables with little variance or few distinct observations.",
                msg
              ))
            }
            jaspNg::jasp_validation_error(sprintf("bootnet failed: %s", msg))
          }
        ),
        single_core = TRUE, null_device = TRUE, quiet = TRUE, suppress_warnings = TRUE
      )

      gmat <- as.matrix(fit$graph)
      dimnames(gmat) <- list(vars, vars)
      networks[[g_name]] <- list(
        graph    = gmat,
        labels   = vars,
        n_node   = nrow(gmat),
        n_person = as.integer(fit$nPerson %||% nrow(gdf_safe))
      )
    }
  })

  list(
    mgm_incomplete = FALSE,
    mgm_types      = if (!is.null(prep$mgm_info)) prep$mgm_info$type else NULL,
    was_binarized  = was_binarized,
    networks       = networks,
    group_names    = names(networks),
    is_grouped     = prep$sp$is_grouped
  )
}

step_na_compute_centrality <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    graphs_list, vars, norm_mode, weighted, signed
) {
  stats::setNames(lapply(graphs_list, function(gmat) {
    cent <- jaspNg::jasp_with_sandbox_guards(
      qgraph::centrality(gmat, weighted = isTRUE(weighted), signed = isTRUE(signed), all.shortest.paths = FALSE),
      suppress_warnings = TRUE
    )
    w_check <- gmat
    if (isTRUE(weighted)) w_check <- sign(w_check)
    if (isTRUE(signed))   w_check <- abs(w_check)
    is_directed <- !base::isSymmetric.matrix(w_check, tol = 1e-12)

    res_df <- data.frame(
      betweenness       = as.numeric(cent$Betweenness) / if (is_directed) 1 else 2,
      closeness         = as.numeric(cent$Closeness),
      strength          = as.numeric(if (is_directed) cent$InDegree else cent$OutDegree),
      expectedInfluence = as.numeric(cent$OutExpectedInfluence),
      stringsAsFactors  = FALSE
    )

    if (identical(norm_mode, "normalized")) {
      res_df[] <- lapply(res_df, .net_zscore)
    } else if (identical(norm_mode, "relative")) {
      res_df[] <- lapply(res_df, function(vals) {
        mx <- suppressWarnings(max(abs(vals), na.rm = TRUE))
        if (is.finite(mx) && mx != 0) vals / mx else vals
      })
    }
    cbind(data.frame(node = vars, stringsAsFactors = FALSE), res_df)
  }), names(graphs_list))
}

step_na_compute_clustering <- jaspNg::jasp_step(cache = "auto") %jasp% function(graphs_list, vars) {
  out <- stats::setNames(vector("list", length(graphs_list)), names(graphs_list))
  unstd_cols <- character(0)
  amap <- jaspNg::jasp_alias_map(vars, prefix = "c")
  safe_nodes <- unname(amap$to_safe)
  eps_tol <- sqrt(.Machine$double.eps)

  for (g_idx in seq_along(graphs_list)) {
    g_name <- names(graphs_list)[g_idx]
    g_safe <- graphs_list[[g_name]]
    dimnames(g_safe) <- list(safe_nodes, safe_nodes)

    clust_raw <- jaspNg::jasp_with_sandbox_guards(
      tryCatch(qgraph::clusteringTable(g_safe, labels = safe_nodes, standardized = FALSE), error = function(e) NULL),
      suppress_warnings = TRUE
    )
    if (is.null(clust_raw) || nrow(clust_raw) == 0L) {
      out[[g_name]] <- data.frame(
        node = vars, Barrat = NA_real_, Onnela = NA_real_, WS = NA_real_, Zhang = NA_real_,
        stringsAsFactors = FALSE
      )
      next
    }

    meas_cols <- sort(unique(as.character(clust_raw$measure)))
    tb <- data.frame(node = vars, stringsAsFactors = FALSE)
    for (m in meas_cols) {
      sub_m <- clust_raw[clust_raw$measure == m, , drop = FALSE]
      v <- as.numeric(sub_m$value[match(safe_nodes, as.character(sub_m$node))])
      ms <- jaspStatsNg::js_safe_mean_and_std(v)
      v_c <- v - ms$mean
      if (is.finite(ms$sd) && ms$sd > eps_tol) {
        v_c <- v_c / ms$sd
      } else {
        unstd_cols <- c(unstd_cols, paste0(m, g_idx))
      }
      if (all(is.na(v_c) | v_c < eps_tol)) v_c[!is.na(v_c)] <- 0
      tb[[m]] <- v_c
    }
    out[[g_name]] <- tb
  }

  list(tables = out, unstandardized_cols = unique(unstd_cols))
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
  prep <- .na_prepare_estimation_inputs(
    view, vars, grp_var, estimator, cor_method, tuning, missing_vals, ising_est,
    rule, n_folds, weighted, signed, split_mode, criterion, sample_size,
    thresh_box, thresh_val, thresh_method, mgm_cont, mgm_cat, mgm_cnt,
    qml_type_keys, qml_type_vals
  )
  safe_to_disp <- stats::setNames(display_vars, unname(prep$amap$to_safe))
  is_subset_boot <- boot_type %in% c("case", "person", "node")
  boot_results <- list()

  jaspNg::jasp_with_optional_seed(set_seed, seed, {
    for (g_name in names(prep$groups_prep)) {
      jaspNg::jasp_check_cancelled()
      gdf_safe <- jaspNg::jasp_rename_to_safe(prep$groups_prep[[g_name]], prep$amap)

      bt_res <- jaspNg::jasp_with_sandbox_guards(
        tryCatch({
          net_obj <- bootnet::estimateNetwork(
            data    = gdf_safe,
            default = prep$bn_spec$bn_est,
            .dots   = prep$bn_spec$dots,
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
          list(ok = TRUE, bt = bt, n_person = nrow(gdf_safe), n_node = ncol(gdf_safe))
        }, error = function(e) list(ok = FALSE, error = conditionMessage(e))),
        single_core = TRUE, null_device = TRUE, quiet = TRUE, suppress_warnings = TRUE
      )

      if (!isTRUE(bt_res$ok)) {
        boot_results[[g_name]] <- list(ok = FALSE, error = bt_res$error)
        next
      }

      bt <- bt_res$bt
      entry <- list(
        ok = TRUE, is_subset_boot = is_subset_boot, boot_type = boot_type,
        n_person = bt_res$n_person, n_node = bt_res$n_node
      )

      if (is_subset_boot) {
        cs_vals <- jaspNg::jasp_with_sandbox_guards(
          tryCatch(bootnet::corStability(bt, verbose = FALSE), error = function(e) NULL),
          suppress_warnings = TRUE
        )
        entry$cs_coeff <- if (!is.null(cs_vals)) as.list(cs_vals) else NULL

        extract_stab <- function(stats_vec) {
          sm <- tryCatch(suppressWarnings(as.data.frame(summary(bt, statistics = stats_vec))), error = function(e) NULL)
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
        edge_sm <- tryCatch(suppressWarnings(as.data.frame(summary(bt, statistics = "edge"))), error = function(e) NULL)
        if (!is.null(edge_sm) && nrow(edge_sm) > 0L) {
          n1_s <- as.character(edge_sm$node1); n2_s <- as.character(edge_sm$node2)
          n1_d <- ifelse(n1_s %in% names(safe_to_disp), unname(safe_to_disp[n1_s]), n1_s)
          n2_d <- ifelse(n2_s %in% names(safe_to_disp), unname(safe_to_disp[n2_s]), n2_s)
          entry$edge_accuracy <- data.frame(
            edge_label = paste0(n1_d, " - ", n2_d),
            sample     = as.numeric(edge_sm$sample),
            boot_mean  = as.numeric(edge_sm$mean),
            ci_lower   = as.numeric(edge_sm$q2.5),
            ci_upper   = as.numeric(edge_sm$q97.5),
            stringsAsFactors = FALSE
          )
        }

        diff_panels <- list()
        for (st in c("strength", "betweenness", "closeness")) {
          sub_s <- bt$sampleTable[bt$sampleTable$type == st, , drop = FALSE]
          sub_b <- bt$bootTable[bt$bootTable$type == st, , drop = FALSE]
          if (nrow(sub_s) == 0L || nrow(sub_b) == 0L) next

          sub_s <- sub_s[order(sub_s$value, decreasing = FALSE), , drop = FALSE]
          ids_safe <- as.character(sub_s$id)
          ids_disp <- ifelse(ids_safe %in% names(safe_to_disp), unname(safe_to_disp[ids_safe]), ids_safe)
          samp_vals <- stats::setNames(as.numeric(sub_s$value), ids_safe)

          boot_mat <- tryCatch(
            tapply(as.numeric(sub_b$value), list(sub_b$name, sub_b$id), mean, na.rm = TRUE),
            error = function(e) NULL
          )
          if (is.null(boot_mat) || nrow(boot_mat) == 0L) next

          m_n <- length(ids_safe)
          grid <- expand.grid(i = seq_len(m_n), j = seq_len(m_n))
          n_g <- nrow(grid)
          status_v <- character(n_g); diag_v <- character(n_g); detail_v <- character(n_g)
          for (r_k in seq_len(n_g)) {
            ii <- grid$i[r_k]; jj <- grid$j[r_k]
            id_i <- ids_safe[ii]; id_j <- ids_safe[jj]
            if (ii == jj) {
              status_v[r_k] <- "Sample value"
              diag_v[r_k]   <- sprintf("%.2f", samp_vals[[id_i]])
              detail_v[r_k] <- sprintf("Sample = %.3f", samp_vals[[id_i]])
            } else {
              vi <- if (id_i %in% colnames(boot_mat)) as.numeric(boot_mat[, id_i]) else NA_real_
              vj <- if (id_j %in% colnames(boot_mat)) as.numeric(boot_mat[, id_j]) else NA_real_
              diffs <- vi - vj
              diffs <- diffs[is.finite(diffs)]
              if (length(diffs) >= 2L) {
                qs <- stats::quantile(diffs, probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE)
                status_v[r_k] <- if ((qs[1L] > 0) || (qs[2L] < 0)) "Significant (p < .05)" else "Not significant"
                detail_v[r_k] <- sprintf("95%% diff CI [%.3f, %.3f]", qs[1L], qs[2L])
              } else {
                status_v[r_k] <- "Not significant"
                detail_v[r_k] <- "NA"
              }
            }
          }
          diff_panels[[.net_firstup(st)]] <- data.frame(
            id1 = ids_disp[grid$i], id2 = ids_disp[grid$j],
            status = status_v, diag_label = diag_v, detail = detail_v,
            stringsAsFactors = FALSE
          )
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

  empty_summary <- function(footnotes = NULL) {
    report$table(
      id        = "summary_of_network",
      title     = "Summary of Network",
      columns   = list(
        jaspNg::jasp_col("nodes",    "Number of nodes",          "int"),
        jaspNg::jasp_col("non_zero", "Number of non-zero edges", "string"),
        jaspNg::jasp_col("sparsity", "Sparsity",                 "number")
      ),
      rows      = list(),
      footnotes = footnotes
    )
    report
  }
  if (length(vars) < 3L) return(empty_summary())

  display_vars <- .net_display_names(vars, data = data)
  qml_tmap <- jaspNg::jasp_qml_type_map(opts, "variables")
  view <- data$select(unique(c(vars, grp_var)))

  # Step 1: Estimate networks (cached)
  est <- step_na_estimate_networks(
    view = view, vars = vars, display_vars = display_vars, grp_var = grp_var %||% "",
    estimator = opts$estimator, cor_method = opts$correlation_method,
    tuning = opts$tuning_parameter, missing_vals = opts$missing_values,
    ising_est = opts$ising_estimator, rule = opts$rule, n_folds = opts$n_folds,
    weighted = opts$weighted_network, signed = opts$signed_network,
    split_mode = opts$split, criterion = opts$criterion, sample_size = opts$sample_size,
    thresh_box = opts$threshold_box, thresh_val = opts$threshold_value,
    thresh_method = opts$threshold_method, mgm_cont = opts$mgm_continuous_variables,
    mgm_cat = opts$mgm_categorical_variables, mgm_cnt = opts$mgm_count_variables,
    qml_type_keys = names(qml_tmap), qml_type_vals = unname(as.character(qml_tmap)),
    set_seed = opts$set_seed, seed = opts$seed
  )
  if (isTRUE(est$mgm_incomplete)) return(empty_summary(c(est$mgm_message)))

  group_names <- est$group_names
  n_graphs    <- length(est$networks)
  graphs_list <- lapply(est$networks, `[[`, "graph")

  # Layout resolution (user data layout vs cached spring/circle)
  layout_msg <- NULL
  layout_mat <- NULL
  if (identical(opts$layout, "data") &&
      !is.null(opts$layout_x) && nzchar(opts$layout_x) &&
      !is.null(opts$layout_y) && nzchar(opts$layout_y)) {
    lay_df <- data$select(c(opts$layout_x, opts$layout_y))$to_data_frame()
    lay_df <- lay_df[stats::complete.cases(lay_df), , drop = FALSE]
    u_lay <- .net_sanitize_layout_data(vars, lay_df[[1L]], lay_df[[2L]], opts$layout_x, opts$layout_y, data = data)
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

  # ── 1. Summary of Network Table & Optional Layout Export ────────────────────
  summary_footnotes <- c(
    if (isTRUE(est$was_binarized)) sprintf("Data was binarized using %s.", opts$split),
    if (!is.null(layout_msg)) paste("Warning:", layout_msg)
  )
  if (opts$min_edge_strength != 0) {
    ignored <- vapply(graphs_list, function(g) all(abs(g) <= opts$min_edge_strength), logical(1L))
    if (any(ignored)) {
      summary_footnotes <- c(summary_footnotes, if (n_graphs == 1L) {
        "Warning: Minimum edge strength ignored in the network plot because it was larger than the absolute value of the strongest edge."
      } else {
        sprintf(
          "Warning: Minimum edge strength ignored in the network plot of group%s %s because it was larger than the absolute value of the strongest edge.",
          if (sum(ignored) > 1L) "s" else "", paste(group_names[ignored], collapse = ", ")
        )
      })
    }
  }
  if (xor(isTRUE(opts$bootstrap), opts$bootstrap_samples > 0L)) {
    summary_footnotes <- c(summary_footnotes,
      "Warning: Bootstrapping is only done when 'Bootstrap network' is ticked and 'Number of bootstraps' is larger than 0.")
  }

  if (isTRUE(opts$layout_saved_to_data) && !identical(opts$layout, "data") && !is.null(layout_mat)) {
    if (!nzchar(trimws(opts$computed_layout_x)) || !nzchar(trimws(opts$computed_layout_y))) {
      summary_footnotes <- c(summary_footnotes, "Please supply a name for both the x and y-coordinates of the layout.")
    } else {
      n_rows_ds <- data$num_rows %||% nrow(view$to_data_frame())
      n_emit <- min(length(vars), n_rows_ds)
      if (n_emit > 0L) {
        base_rids <- view$to_data_frame(include_row_id = TRUE)[["__row_id"]]
        emit_rids <- if (!is.null(base_rids) && length(base_rids) >= n_emit) base_rids[seq_len(n_emit)] else seq_len(n_emit) - 1L
        jaspNg::jasp_emit_output_column(
          report = report, target = data, key = "layout_x", name = opts$computed_layout_x,
          values = paste(display_vars[seq_len(n_emit)], "=", signif(layout_mat[seq_len(n_emit), 1L], 6)),
          row_ids = emit_rids, column_type = "nominal"
        )
        jaspNg::jasp_emit_output_column(
          report = report, target = data, key = "layout_y", name = opts$computed_layout_y,
          values = paste(display_vars[seq_len(n_emit)], "=", signif(layout_mat[seq_len(n_emit), 2L], 6)),
          row_ids = emit_rids, column_type = "nominal"
        )
      }
    }
  }

  summary_cols <- c(
    if (n_graphs > 1L) list(jaspNg::jasp_col("info", "Network", "string")),
    list(
      jaspNg::jasp_col("nodes",    "Number of nodes",          "int"),
      jaspNg::jasp_col("non_zero", "Number of non-zero edges", "string"),
      jaspNg::jasp_col("sparsity", "Sparsity",                 "number")
    )
  )
  n_var <- length(vars)
  n_possible <- (n_var * (n_var - 1L)) %/% 2L
  summary_rows <- lapply(seq_len(n_graphs), function(i) {
    g <- graphs_list[[i]]
    ut <- g[upper.tri(g, diag = FALSE)]
    c(
      if (n_graphs > 1L) list(info = group_names[i]),
      list(
        nodes    = jaspNg::jasp_cell_int(nrow(g)),
        non_zero = paste(sum(ut != 0), "/", n_possible),
        sparsity = jaspNg::jasp_cell_num(mean(ut == 0))
      )
    )
  })
  report$table(
    id = "summary_of_network", title = "Summary of Network",
    columns = summary_cols, rows = summary_rows,
    footnotes = if (length(summary_footnotes) > 0L) summary_footnotes else NULL
  )

  # ── 2. Centrality Table & Plot ──────────────────────────────────────────────
  cent_list <- if (isTRUE(opts$centrality_table) || isTRUE(opts$centrality_plot)) {
    step_na_compute_centrality(graphs_list, vars, opts$centrality_normalization, opts$weighted_network, opts$signed_network)
  } else {
    NULL
  }

  if (isTRUE(opts$centrality_table) && !is.null(cent_list)) {
    cent_cols <- list(jaspNg::jasp_col("variable", "Variable", "string"))
    cent_df <- data.frame(variable = display_vars, stringsAsFactors = FALSE)
    for (i in seq_len(n_graphs)) {
      ot <- group_names[i]
      cdf <- cent_list[[i]]
      cent_cols <- c(cent_cols, list(
        jaspNg::jasp_col(paste0("betweenness_", i),        "Betweenness",        "number", overtitle = ot),
        jaspNg::jasp_col(paste0("closeness_", i),          "Closeness",          "number", overtitle = ot),
        jaspNg::jasp_col(paste0("strength_", i),           "Strength",           "number", overtitle = ot),
        jaspNg::jasp_col(paste0("expected_influence_", i), "Expected influence", "number", overtitle = ot)
      ))
      cent_df[[paste0("betweenness_", i)]]        <- cdf$betweenness
      cent_df[[paste0("closeness_", i)]]          <- cdf$closeness
      cent_df[[paste0("strength_", i)]]           <- cdf$strength
      cent_df[[paste0("expected_influence_", i)]] <- cdf$expectedInfluence
    }
    report$table(
      id = "centrality_table", title = "Centrality measures per variable",
      columns = cent_cols, rows = jaspNg::jasp_df_to_rows(cent_df)
    )
  }

  # ── 3. Clustering Table & Plot ──────────────────────────────────────────────
  clust_res <- if (isTRUE(opts$clustering_table) || isTRUE(opts$clustering_plot)) {
    step_na_compute_clustering(graphs_list, vars)
  } else {
    NULL
  }

  if (isTRUE(opts$clustering_table) && !is.null(clust_res)) {
    clust_cols <- list(jaspNg::jasp_col("variable", "Variable", "string"))
    clust_df <- data.frame(variable = display_vars, stringsAsFactors = FALSE)
    for (i in seq_len(n_graphs)) {
      tb <- clust_res$tables[[i]]
      for (m in setdiff(colnames(tb), "node")) {
        ck <- paste0(m, "_", i)
        clust_cols[[length(clust_cols) + 1L]] <- jaspNg::jasp_col(ck, m, "number", overtitle = group_names[i])
        clust_df[[ck]] <- tb[[m]]
      }
    }
    clust_fn <- if (length(clust_res$unstandardized_cols) > 0L) {
      c("Coefficient could not be standardized because the variance is too small.")
    } else {
      NULL
    }
    report$table(
      id = "clustering_table", title = "Clustering measures per variable",
      columns = clust_cols, rows = jaspNg::jasp_df_to_rows(clust_df), footnotes = clust_fn
    )
  }

  # ── 4. Network Plot(s) ──────────────────────────────────────────────────────
  if (isTRUE(opts$network_plot)) {
    node_groups <- .net_resolve_node_groups(vars, opts)
    leg_flags <- .net_legend_flags(n_graphs, opts$legend, opts$legend_specific_plot_number, has_legend_content = TRUE)
    for (i in seq_len(n_graphs)) {
      g_name <- group_names[i]
      pid <- .net_node_id("network_plot", i, g_name, n_graphs)
      ptitle <- if (n_graphs == 1L) "Network Plot" else paste0("Network Plot — ", g_name)
      spec <- .plot_network_graph(
        w_mat = graphs_list[[i]], layout = layout_mat, display_labels = display_vars,
        opts = opts, show_legend = leg_flags[i], node_groups = node_groups,
        mgm_types = est$mgm_types, method = "frequentist"
      )
      report$plot(pid, ptitle, spec, width = 460L, height = 400L)
    }
  }

  # ── 5 & 6. Centrality & Clustering Plots ────────────────────────────────────
  grp_title <- if (!is.null(grp_var)) .net_display_names(grp_var, data = data)[1L] else "Network"

  if (isTRUE(opts$centrality_plot) && !is.null(cent_list)) {
    m_map <- c(
      Betweenness          = "betweenness",
      Closeness            = "closeness",
      Strength             = "strength",
      `Expected Influence` = "expectedInfluence"
    )
    sel_measures <- names(m_map)[c(isTRUE(opts$betweenness), isTRUE(opts$closeness),
                                   isTRUE(opts$strength), isTRUE(opts$expected_influence))]
    if (length(sel_measures) > 0L) {
      long_df <- do.call(rbind, unlist(lapply(seq_len(n_graphs), function(i) {
        lapply(sel_measures, function(m_lbl) {
          data.frame(node = display_vars, measure = m_lbl, value = as.numeric(cent_list[[i]][[m_map[[m_lbl]]]]),
                     group = group_names[i], stringsAsFactors = FALSE)
        })
      }), recursive = FALSE))
      spec_cent <- .plot_centrality_or_clustering(long_df, sel_measures, opts, group_title = grp_title, has_ci = FALSE)
      report$plot("centrality_plot", "Centrality Plot", spec_cent,
                  width = as.integer(200L + 130L * length(sel_measures)), height = 340L)
    }
  }

  if (isTRUE(opts$clustering_plot) && !is.null(clust_res)) {
    all_meas <- unique(unlist(lapply(clust_res$tables, function(tb) setdiff(colnames(tb), "node"))))
    if (length(all_meas) > 0L) {
      long_df <- do.call(rbind, unlist(lapply(seq_len(n_graphs), function(i) {
        tb <- clust_res$tables[[i]]
        lapply(all_meas, function(m) {
          data.frame(node = display_vars, measure = m,
                     value = if (m %in% colnames(tb)) as.numeric(tb[[m]]) else rep(NA_real_, n_var),
                     group = group_names[i], stringsAsFactors = FALSE)
        })
      }), recursive = FALSE))
      spec_clust <- .plot_centrality_or_clustering(long_df, all_meas, opts, group_title = grp_title, has_ci = FALSE)
      report$plot("clustering_plot", "Clustering Plot", spec_clust, width = 560L, height = 340L)
    }
  }

  # ── 7. Bootstrap Summary Table & Plots ──────────────────────────────────────
  if (isTRUE(opts$bootstrap) && opts$bootstrap_samples > 0L) {
    boot_res <- step_na_bootstrap(
      view = view, vars = vars, display_vars = display_vars, grp_var = grp_var %||% "",
      estimator = opts$estimator, cor_method = opts$correlation_method,
      tuning = opts$tuning_parameter, missing_vals = opts$missing_values,
      ising_est = opts$ising_estimator, rule = opts$rule, n_folds = opts$n_folds,
      weighted = opts$weighted_network, signed = opts$signed_network,
      split_mode = opts$split, criterion = opts$criterion, sample_size = opts$sample_size,
      thresh_box = opts$threshold_box, thresh_val = opts$threshold_value,
      thresh_method = opts$threshold_method, mgm_cont = opts$mgm_continuous_variables,
      mgm_cat = opts$mgm_categorical_variables, mgm_cnt = opts$mgm_count_variables,
      qml_type_keys = names(qml_tmap), qml_type_vals = unname(as.character(qml_tmap)),
      boot_samples = opts$bootstrap_samples, boot_type = opts$bootstrap_type,
      set_seed = opts$set_seed, seed = opts$seed
    )

    report$table(
      id      = "bootstrap_summary",
      title   = "Bootstrap summary of Network",
      columns = list(
        jaspNg::jasp_col("type",              "Type",                 "string"),
        jaspNg::jasp_col("bootstrap_samples", "Number of bootstraps", "int")
      ),
      rows = list(list(
        type              = .net_firstup(opts$bootstrap_type),
        bootstrap_samples = jaspNg::jasp_cell_int(opts$bootstrap_samples)
      ))
    )

    if (opts$bootstrap_type %in% c("case", "person", "node")) {
      cs_rows <- unlist(lapply(names(boot_res), function(g_name) {
        br <- boot_res[[g_name]]
        if (!isTRUE(br$ok) || is.null(br$cs_coeff) || length(br$cs_coeff) == 0L) return(list())
        lapply(names(br$cs_coeff), function(st_nm) {
          c(
            if (n_graphs > 1L) list(network = g_name),
            list(statistic = .net_firstup(st_nm), cs_cor_07 = jaspNg::jasp_cell_num(br$cs_coeff[[st_nm]]))
          )
        })
      }), recursive = FALSE)
      if (length(cs_rows) > 0L) {
        cs_cols <- c(
          if (n_graphs > 1L) list(jaspNg::jasp_col("network", "Network", "string")),
          list(
            jaspNg::jasp_col("statistic", "Statistic",            "string"),
            jaspNg::jasp_col("cs_cor_07", "CS-coefficient (0.7)", "number")
          )
        )
        report$table(
          id = "bootstrap_cs_table", title = "Correlation Stability (CS) Coefficients",
          columns = cs_cols, rows = cs_rows,
          footnotes = c("Maximum drop proportion to retain correlation >= 0.7 with 95% probability.")
        )
      }
    }

    x_ttl <- if (identical(opts$bootstrap_type, "node")) "Sampled nodes (%)" else "Sampled cases (%)"

    if (isTRUE(opts$statistics_edges)) {
      for (i in seq_len(n_graphs)) {
        g_name <- group_names[i]; br <- boot_res[[g_name]]
        pid <- .net_node_id("bootstrap_edge_plot", i, g_name, n_graphs)
        ptitle <- if (n_graphs == 1L) "Edge Stability" else paste0("Edge Stability — ", g_name)
        if (!isTRUE(br$ok)) {
          report$callout(pid, paste("Bootstrap failed:", br$error), level = "warning", title = ptitle)
        } else if (isTRUE(br$is_subset_boot) && !is.null(br$edge_stability) && nrow(br$edge_stability) > 0L) {
          cs_edge <- if (!is.null(br$cs_coeff$edge)) sprintf("CS(cor = 0.7) = %.3f", as.numeric(br$cs_coeff$edge)) else NULL
          report$plot(pid, ptitle, .plot_bootstrap_stability(br$edge_stability, x_title = x_ttl, subtitle_text = cs_edge),
                      width = 500L, height = 340L)
        } else if (!isTRUE(br$is_subset_boot) && !is.null(br$edge_accuracy) && nrow(br$edge_accuracy) > 0L) {
          report$plot(pid, ptitle, .plot_bootstrap_edge_accuracy(br$edge_accuracy),
                      width = 500L, height = max(280L, min(680L, as.integer(22L * nrow(br$edge_accuracy) + 70L))))
        }
      }
    }

    if (isTRUE(opts$statistics_centrality)) {
      for (i in seq_len(n_graphs)) {
        g_name <- group_names[i]; br <- boot_res[[g_name]]
        pid <- .net_node_id("bootstrap_centrality_plot", i, g_name, n_graphs)
        ptitle <- if (n_graphs == 1L) "Centrality Stability" else paste0("Centrality Stability — ", g_name)
        if (!isTRUE(br$ok)) {
          report$callout(pid, paste("Bootstrap failed:", br$error), level = "warning", title = ptitle)
        } else if (isTRUE(br$is_subset_boot) && !is.null(br$cent_stability) && nrow(br$cent_stability) > 0L) {
          cs_nms <- if (!is.null(br$cs_coeff)) intersect(c("strength", "closeness", "betweenness"), names(br$cs_coeff)) else character(0)
          sub_txt <- if (length(cs_nms) > 0L) {
            paste("CS(cor = 0.7) —", paste(sprintf("%s: %.2f", .net_firstup(cs_nms), vapply(cs_nms, function(nm) as.numeric(br$cs_coeff[[nm]]), numeric(1L))), collapse = ", "))
          } else {
            NULL
          }
          report$plot(pid, ptitle, .plot_bootstrap_stability(br$cent_stability, x_title = x_ttl, subtitle_text = sub_txt),
                      width = 500L, height = 340L)
        } else if (!isTRUE(br$is_subset_boot) && !is.null(br$cent_difference) && length(br$cent_difference) > 0L) {
          report$plot(pid, ptitle, .plot_bootstrap_difference(br$cent_difference), width = 620L, height = 320L)
        }
      }
    }
  }

  report
}

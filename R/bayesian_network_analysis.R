# Bayesian Network Analysis (`BayesianNetworkAnalysis`) for NEO JASP R NG SDK.
# Uses bgms (>= 0.2.0.0) & easybgm (>= 0.5.1) + HDInterval + qgraph with:
#   - Strict cores = 1L (no parallel sockets/subprocesses inside OS sandbox)
#   - Cooperative cancellation via progress_callback -> jasp_check_cancelled()
#   - Safe ASCII column aliasing via jaspNg CRAN bridge (immune to hyphens & D11 tokens)
#   - Content-addressed jasp_step(cache = "auto") separating MCMC, centrality, and layout
#   - Theme-free Vega-Lite v6 plots via jaspGraphsNg

# ── Typed QML Options Schema ──────────────────────────────────────────────────

BayesianVarRowSchema <- jaspNg::jasp_options(
  variable    = jaspNg::opt_string(default = ""),
  blume_capel = jaspNg::opt_bool(default = FALSE),
  levels      = jaspNg::opt_string(default = "")
)

BayesianNetworkAnalysisOptions <- jaspNg::jasp_options(
  # Accepts either QML row objects [{variable, blumeCapel, levels}] or plain character vectors
  variables                                 = jaspNg::opt_any(default = list()),
  # Helper schema so jasp_check validates nested rowComponent controls (blumeCapel, levels)
  variables_blume_capel                     = jaspNg::opt_list(default = list(), item_schema = BayesianVarRowSchema),
  grouping_variable                         = jaspNg::opt_var(default = NULL),

  # Plots
  network_plot                              = jaspNg::opt_bool(default = FALSE),
  network_plot_inclusion_criteria           = jaspNg::opt_number(default = 10, min = 1),
  evidence_plot                             = jaspNg::opt_bool(default = FALSE),
  edge_inclusion_criteria                   = jaspNg::opt_number(default = 10, min = 1),
  edge_inclusion                            = jaspNg::opt_bool(default = TRUE),
  edge_exclusion                            = jaspNg::opt_bool(default = TRUE),
  edge_absence                              = jaspNg::opt_bool(default = TRUE),
  centrality_plot                           = jaspNg::opt_bool(default = FALSE),
  credibility_interval                      = jaspNg::opt_bool(default = FALSE),
  parameter_hdi_plot                        = jaspNg::opt_bool(default = FALSE),
  parameter_hdi_plot_coverage               = jaspNg::opt_ci(default = 0.95),
  coclustering_plot                         = jaspNg::opt_bool(default = FALSE),
  posterior_structure_plot                  = jaspNg::opt_bool(default = FALSE),
  complexity_plot                           = jaspNg::opt_bool(default = FALSE),

  # Tables
  edge_specific_overview_table              = jaspNg::opt_bool(default = FALSE),
  edge_specific_overview_inclusion_criteria = jaspNg::opt_number(default = 10, min = 1),
  show_interpretative_scale_estimates       = jaspNg::opt_bool(default = FALSE),
  edge_evidence_table                       = jaspNg::opt_bool(default = FALSE),
  evidence_type                             = jaspNg::opt_enum(
    c("inclusionProbability", "BF10", "BF01", "log(BF)"),
    default = "inclusionProbability"
  ),
  centrality_table                          = jaspNg::opt_bool(default = FALSE),
  parameter_hdi_table                       = jaspNg::opt_bool(default = FALSE),
  parameter_hdi_table_coverage              = jaspNg::opt_ci(default = 0.95),

  # SBM Clustering Overview
  cluster_allocations_table                 = jaspNg::opt_bool(default = FALSE),
  cluster_allocations_type                  = jaspNg::opt_enum(c("mean", "mode"), default = "mean"),
  posterior_num_blocks_table                = jaspNg::opt_bool(default = FALSE),
  posterior_coclustering_matrix_table       = jaspNg::opt_bool(default = FALSE),
  cluster_bayes_factor                      = jaspNg::opt_bool(default = FALSE),
  cluster_bayes_factor_type                 = jaspNg::opt_enum(c("complement", "point"), default = "complement"),
  cluster_bayes_factor_b1                   = jaspNg::opt_int(default = 1L, min = 1L, alias = "clusterBayesFactorB1"),
  cluster_bayes_factor_b2                   = jaspNg::opt_int(default = 1L, min = 1L, alias = "clusterBayesFactorB2"),

  # Prior Specification — Edge Priors
  edge_prior                                = jaspNg::opt_enum(
    c("Bernoulli", "Beta-Bernoulli", "Stochastic-Block"),
    default = "Bernoulli"
  ),
  g_prior                                   = jaspNg::opt_number(default = 0.5, min = 1e-6, max = 1 - 1e-6),
  beta_alpha                                = jaspNg::opt_number(default = 1.0, min = 1e-6),
  beta_beta                                 = jaspNg::opt_number(default = 1.0, min = 1e-6),
  beta_alpha_between                        = jaspNg::opt_number(default = 1.0, min = 1e-6, alias = "betaAlpha_between"),
  beta_beta_between                         = jaspNg::opt_number(default = 1.0, min = 1e-6, alias = "betaBeta_between"),
  lambda                                    = jaspNg::opt_number(default = 1.0, min = 1e-6),
  dirichlet_alpha                           = jaspNg::opt_number(default = 1.0, min = 1e-6),

  # Prior Specification — Parameter Priors
  interaction_prior_family                  = jaspNg::opt_enum(c("normal", "cauchy", "beta-prime"), default = "normal"),
  interaction_alpha                         = jaspNg::opt_number(default = 0.5, min = 1e-6),
  interaction_beta                          = jaspNg::opt_number(default = 0.5, min = 1e-6),
  interaction_scale_baseline                = jaspNg::opt_number(default = 1.0, min = 1e-6),
  difference_prior_family                   = jaspNg::opt_enum(c("normal", "cauchy"), default = "normal"),
  interaction_scale                         = jaspNg::opt_number(default = 1.0, min = 1e-6),
  threshold_prior_family                    = jaspNg::opt_enum(c("beta-prime", "cauchy", "normal"), default = "beta-prime"),
  threshold_alpha                           = jaspNg::opt_number(default = 0.5, min = 1e-6),
  threshold_beta                            = jaspNg::opt_number(default = 0.5, min = 1e-6),
  threshold_scale                           = jaspNg::opt_number(default = 1.0, min = 1e-6),

  # Sampling Options (allow small iter/burnin in tests; QML default is 2000)
  burnin                                    = jaspNg::opt_int(default = 2000L, min = 1L),
  iter                                      = jaspNg::opt_int(default = 2000L, min = 1L),
  chains                                    = jaspNg::opt_enum(c("1", "2", "3", "4"), default = "4"),
  omrf_update_method                        = jaspNg::opt_enum(c("nuts", "adaptive-metropolis", "gibbs"), default = "nuts"),
  set_seed                                  = jaspNg::opt_bool(default = FALSE),
  seed                                      = jaspNg::opt_int(default = 1L),

  # Graphical Options
  manual_color_groups                       = jaspNg::opt_list(default = list(), item_schema = ManualColorGroupSchema),
  color_group_variables                     = jaspNg::opt_list(default = list(), item_schema = ColorGroupVarSchema),
  manual_color                              = jaspNg::opt_bool(default = FALSE),
  node_palette                              = jaspNg::opt_enum(
    c("rainbow", "colorblind", "pastel", "gray", "R", "ggplot2"),
    default = "colorblind"
  ),
  node_size                                 = jaspNg::opt_number(default = 1.0, min = 0.01, max = 10),
  edge_size                                 = jaspNg::opt_number(default = 1.0, min = 0.01),
  max_edge_strength                         = jaspNg::opt_number(default = 0.0, min = 0, max = 10),
  min_edge_strength                         = jaspNg::opt_number(default = 0.0, min = 0, max = 10),
  cut                                       = jaspNg::opt_number(default = 0.0, min = 0, max = 10),
  details                                   = jaspNg::opt_bool(default = FALSE),
  edge_labels                               = jaspNg::opt_bool(default = FALSE),
  edge_label_size                           = jaspNg::opt_number(default = 1.0, min = 0, max = 10),
  edge_label_position                       = jaspNg::opt_number(default = 0.5, min = 0, max = 1),
  edge_palette                              = jaspNg::opt_enum(
    c("classic", "colorblind", "gray", "Hollywood", "Borkulo", "TeamFortress", "Reddit", "Fried",
      "hollywood", "borkulo", "teamFortress", "reddit", "fried"),
    default = "colorblind"
  ),
  label_size                                = jaspNg::opt_number(default = 1.0, min = 0.01, max = 10),
  label_scale                               = jaspNg::opt_bool(default = TRUE),
  label_abbreviation                        = jaspNg::opt_bool(default = FALSE),
  label_abbreviation_length                 = jaspNg::opt_int(default = 4L, min = 1L),
  variable_names_shown                      = jaspNg::opt_enum(c("inNodes", "inLegend"), default = "inNodes"),
  legend                                    = jaspNg::opt_enum(c("hide", "allPlots", "specificPlot"), default = "allPlots"),
  legend_specific_plot_number               = jaspNg::opt_int(default = 1L),
  legend_to_plot_ratio                      = jaspNg::opt_number(default = 0.4, min = 0.001, max = 4),
  layout                                    = jaspNg::opt_enum(c("spring", "circle"), default = "spring"),
  layout_spring_repulsion                   = jaspNg::opt_number(default = 1.0, min = 0.01, max = 10),
  betweenness                               = jaspNg::opt_bool(default = FALSE),
  closeness                                 = jaspNg::opt_bool(default = FALSE),
  strength                                  = jaspNg::opt_bool(default = TRUE),
  expected_influence                        = jaspNg::opt_bool(default = FALSE)
)

# ── Internal Normalization & Canonical Alignment Helpers ──────────────────────

.bna_parse_variables_input <- function(opts) {
  raw_vars <- opts$variables
  raw_qml_types <- jaspNg::jasp_qml_types(opts, "variables")
  vars <- character(0)
  bc_entries <- list()
  type_map <- character(0)

  if (is.character(raw_vars)) {
    vars <- raw_vars[!is.na(raw_vars) & nzchar(raw_vars)]
    if (length(raw_qml_types) == length(vars)) {
      type_map <- stats::setNames(raw_qml_types, vars)
    }
  } else if (is.list(raw_vars) && length(raw_vars) > 0L) {
    # Could be list of strings OR list of QML row objects {variable, blumeCapel, levels, variable.types}
    for (i in seq_along(raw_vars)) {
      el <- raw_vars[[i]]
      if (is.character(el) && length(el) == 1L && !is.na(el) && nzchar(el)) {
        vars <- c(vars, el)
        if (i <= length(raw_qml_types) && nzchar(raw_qml_types[i])) {
          type_map[[el]] <- raw_qml_types[i]
        }
      } else if (is.list(el) && !is.null(el$variable)) {
        vn <- as.character(el$variable)[1L]
        if (is.na(vn) || !nzchar(vn)) next
        vars <- c(vars, vn)
        vt <- el[["variable.types"]] %||% el[["type"]] %||%
          (if (i <= length(raw_qml_types)) raw_qml_types[i] else NULL)
        if (!is.null(vt) && length(vt) >= 1L && !is.na(vt[1L]) && nzchar(as.character(vt)[1L])) {
          type_map[[vn]] <- as.character(vt)[1L]
        }
        is_bc <- isTRUE(el$blumeCapel) || isTRUE(el$blume_capel)
        if (is_bc) {
          lv <- el$levels %||% ""
          bc_entries[[length(bc_entries) + 1L]] <- list(variable = vn, levels = as.character(lv)[1L])
        }
      }
    }
  }

  # Also merge any explicit variables_blume_capel rows if passed separately
  extra_bc <- opts$variables_blume_capel
  if (is.list(extra_bc) && length(extra_bc) > 0L) {
    existing_bc_vars <- vapply(bc_entries, `[[`, character(1L), "variable")
    for (row in extra_bc) {
      vn <- as.character(row$variable %||% "")[1L]
      if (nzchar(vn) && !(vn %in% existing_bc_vars)) {
        bc_entries[[length(bc_entries) + 1L]] <- list(
          variable = vn,
          levels   = as.character(row$levels %||% "")[1L]
        )
      }
    }
  }

  list(variables = vars, blume_capel = bc_entries, qml_type_map = type_map)
}

.bna_resolve_baseline_category <- function(var_display, col_data, baseline_val) {
  if (is.null(baseline_val) || length(baseline_val) == 0L || identical(as.character(baseline_val)[1L], "")) {
    return(1L)
  }
  if (is.factor(col_data)) {
    lvls <- jaspNg::jasp_factor_levels(col_data)
    pos <- match(as.character(baseline_val)[1L], lvls)
    if (!is.na(pos)) return(as.integer(pos))
  }
  b_int <- suppressWarnings(as.integer(baseline_val))
  n_cat <- if (is.factor(col_data)) length(jaspNg::jasp_factor_levels(col_data)) else NA_integer_
  if (!is.na(b_int) && b_int >= 1L && (is.na(n_cat) || b_int <= n_cat)) {
    return(b_int)
  }
  jaspNg::jasp_validation_error(sprintf("Could not determine the baseline category for variable '%s'.", var_display))
}

.bna_build_variable_spec <- function(df, vars, display_vars, bc_entries, qml_type_map) {
  n_var <- length(vars)
  inferred <- vapply(seq_len(n_var), function(i) {
    v <- vars[i]
    qtype <- if (v %in% names(qml_type_map)) unname(qml_type_map[[v]]) else ""
    if (identical(qtype, "ordinal") || is.factor(df[[v]]) || is.character(df[[v]])) {
      "ordinal"
    } else {
      "continuous"
    }
  }, character(1L))
  names(inferred) <- vars

  baselines <- stats::setNames(rep(1L, n_var), vars)

  for (entry in bc_entries) {
    vn <- entry$variable
    if (!(vn %in% vars)) {
      jaspNg::jasp_validation_error(sprintf(
        "Blume-Capel assignment refers to variable '%s' which is not part of the analysis.",
        jaspNg::jasp_decode(vn)
      ))
    }
    idx <- match(vn, vars)
    if (!identical(inferred[[vn]], "ordinal")) {
      jaspNg::jasp_validation_error(sprintf(
        "Variable '%s' cannot be treated as Blume-Capel because it is not ordinal.",
        display_vars[idx]
      ))
    }
    col_fac <- jaspNg::jasp_to_factor(df[[vn]], ordered = TRUE)
    inferred[[vn]] <- "blume-capel"
    baselines[[vn]] <- .bna_resolve_baseline_category(display_vars[idx], col_fac, entry$levels)
  }

  list(type = unname(inferred[vars]), baseline_category = unname(baselines[vars]))
}

.bna_prepare_bgms_df <- function(df, vars, var_types) {
  out <- df[, vars, drop = FALSE]
  for (i in seq_along(vars)) {
    v <- vars[i]
    if (var_types[i] %in% c("ordinal", "blume-capel")) {
      fac <- jaspNg::jasp_to_factor(out[[v]], ordered = TRUE)
      out[[v]] <- as.integer(fac)
    } else {
      out[[v]] <- jaspNg::jasp_to_numeric(out[[v]])
    }
  }
  out
}

.bna_upper_tri_index <- function(n_var) {
  idx <- which(upper.tri(matrix(0L, n_var, n_var)), arr.ind = TRUE)
  idx[order(idx[, 1L], idx[, 2L]), , drop = FALSE]
}

.bna_edge_names <- function(variables) {
  idx <- .bna_upper_tri_index(length(variables))
  paste0(variables[idx[, 1L]], "-", variables[idx[, 2L]])
}

.bna_canonical_edge_order <- function(edge_names, variables) {
  n_var <- length(variables)
  if (is.null(edge_names) || length(edge_names) != (n_var * (n_var - 1L)) %/% 2L) {
    return(NULL)
  }
  idx <- .bna_upper_tri_index(n_var)
  fwd <- paste0(variables[idx[, 1L]], "-", variables[idx[, 2L]])
  rev_e <- paste0(variables[idx[, 2L]], "-", variables[idx[, 1L]])
  pos <- match(fwd, edge_names)
  pos[is.na(pos)] <- match(rev_e[is.na(pos)], edge_names)
  if (anyNA(pos) || anyDuplicated(pos)) return(NULL)
  pos
}

.bna_pairwise_indicator_positions <- function(n_var) {
  pos <- integer(0)
  cursor <- 0L
  for (i in seq_len(n_var)) {
    cursor <- cursor + 1L
    n_pairs <- n_var - i
    if (n_pairs > 0L) pos <- c(pos, cursor + seq_len(n_pairs))
    cursor <- cursor + n_pairs
  }
  pos
}

.bna_reduce_pairwise_indicators <- function(sample_graphs, graph_weights, n_var) {
  unchanged <- list(sample_graphs = sample_graphs, graph_weights = graph_weights)
  if (is.null(sample_graphs) || length(sample_graphs) == 0L || is.null(graph_weights)) {
    return(unchanged)
  }
  n_edges <- (n_var * (n_var - 1L)) %/% 2L
  if (!all(nchar(sample_graphs) == n_edges + n_var)) {
    return(unchanged)
  }
  keep <- .bna_pairwise_indicator_positions(n_var)
  reduced <- vapply(
    strsplit(as.character(sample_graphs), "", fixed = TRUE),
    function(ind) paste0(ind[keep], collapse = ""),
    character(1L)
  )
  w <- tapply(as.numeric(graph_weights), reduced, sum)
  list(sample_graphs = names(w), graph_weights = as.integer(w))
}

.bna_evidence_category <- function(bf, threshold) {
  cat_vec <- rep("inconclusive", length(bf))
  cat_vec[which(!is.na(bf) & bf <= 1 / threshold)] <- "excluded"
  cat_vec[which(!is.na(bf) & bf >= threshold)]     <- "included"
  if (!is.null(dim(bf))) dim(cat_vec) <- dim(bf)
  cat_vec
}

.bna_rhat_fallback <- function(samples, n_chains = 1L) {
  n <- length(samples)
  if (n < 4L) return(NA_real_)
  n_seg <- if (n_chains >= 2L) as.integer(n_chains) else 2L
  seg_len <- n %/% n_seg
  if (seg_len < 2L) return(NA_real_)
  segs <- lapply(seq_len(n_seg), function(i) samples[((i - 1L) * seg_len + 1L):(i * seg_len)])
  m_c <- vapply(segs, mean, numeric(1L))
  v_c <- vapply(segs, stats::var, numeric(1L))
  W <- mean(v_c)
  B <- seg_len * stats::var(m_c)
  if (!is.finite(W) || W < .Machine$double.eps) return(NA_real_)
  varhat <- ((seg_len - 1L) / seg_len) * W + (1L / seg_len) * B
  sqrt(varhat / W)
}

.bna_build_param_prior <- function(family, scale, alpha, beta) {
  switch(
    tolower(family),
    "normal"     = bgms::normal_prior(scale = scale),
    "cauchy"     = bgms::cauchy_prior(scale = scale),
    "beta-prime" = bgms::beta_prime_prior(alpha = alpha, beta = beta),
    bgms::normal_prior(scale = scale)
  )
}

.bna_build_edge_prior <- function(edge_prior, g_prior, beta_alpha, beta_beta,
                                  beta_alpha_between, beta_beta_between,
                                  dirichlet_alpha, lambda) {
  switch(
    edge_prior,
    "Bernoulli"        = bgms::bernoulli_prior(inclusion_probability = g_prior),
    "Beta-Bernoulli"   = bgms::beta_bernoulli_prior(alpha = beta_alpha, beta = beta_beta),
    "Stochastic-Block" = bgms::sbm_prior(
      alpha           = beta_alpha,
      beta            = beta_beta,
      alpha_between   = beta_alpha_between,
      beta_between    = beta_beta_between,
      dirichlet_alpha = dirichlet_alpha,
      lambda          = lambda
    )
  )
}

.bna_make_cancel_callback <- function(label = "Sampling Bayesian network") {
  pb <- NULL
  function(done, total_iter) {
    jaspNg::jasp_check_cancelled()
    if (is.null(pb) && is.numeric(total_iter) && total_iter > 0) {
      pb <<- jaspNg::jasp_progress(label, total = total_iter, min_interval_s = 0.5)
    }
    if (!is.null(pb)) pb$set(done)
  }
}

.bna_extract_fit <- function(fit, safe_vars, orig_vars, var_types, baselines,
                             edge_prior, sbm_allowed, is_diff = FALSE,
                             lambda = 1, dirichlet_alpha = 1) {
  n_var <- length(safe_vars)
  remap_mat <- function(m) {
    if (is.null(m)) return(NULL)
    mm <- as.matrix(m)
    if (!is.null(rownames(mm)) && all(safe_vars %in% rownames(mm))) {
      mm <- mm[safe_vars, , drop = FALSE]
    }
    if (!is.null(colnames(mm)) && all(safe_vars %in% colnames(mm))) {
      mm <- mm[, safe_vars, drop = FALSE]
    }
    if (nrow(mm) == n_var && ncol(mm) == n_var) {
      dimnames(mm) <- list(orig_vars, orig_vars)
    }
    mm
  }

  inc_probs <- remap_mat(fit$inc_probs)
  inc_bf    <- remap_mat(fit$inc_BF)
  structure <- remap_mat(fit$structure)
  estimates <- if (is.null(fit$parameters)) {
    matrix(NA_real_, n_var, n_var, dimnames = list(orig_vars, orig_vars))
  } else {
    remap_mat(fit$parameters)
  }
  graph <- estimates * structure

  # Reorder posterior samples to canonical row-major upper-triangle order
  samples_post <- fit$samples_posterior
  if (!is.null(samples_post)) {
    samples_post <- as.matrix(samples_post)
    if (!is.null(colnames(samples_post))) {
      pos <- .bna_canonical_edge_order(colnames(samples_post), safe_vars)
      if (!is.null(pos)) {
        samples_post <- samples_post[, pos, drop = FALSE]
        colnames(samples_post) <- .bna_edge_names(orig_vars)
      }
    }
  }

  # Canonical convergence R-hat
  conv <- fit$convergence_parameter
  conv_canon <- NULL
  if (!is.null(conv)) {
    e_names <- names(conv)
    if (!is.null(fit$group_estimates) && length(conv) == nrow(fit$group_estimates)) {
      e_names <- rownames(fit$group_estimates)
    }
    pos <- .bna_canonical_edge_order(e_names, safe_vars)
    if (!is.null(pos)) conv_canon <- unname(as.numeric(conv[pos]))
  }

  # Group estimates / pairwise group differences (difference fit)
  remap_edge_rows <- function(x) {
    if (is.null(x)) return(NULL)
    xm <- as.matrix(x)
    pos <- .bna_canonical_edge_order(rownames(xm), safe_vars)
    if (is.null(pos)) return(NULL)
    xm <- xm[pos, , drop = FALSE]
    rownames(xm) <- .bna_edge_names(orig_vars)
    xm
  }

  reduced <- .bna_reduce_pairwise_indicators(fit$sample_graph, fit$graph_weights, n_var)

  # Blume-Capel parameters (remap safe variable names back to orig_vars)
  bc_df <- fit$blume_capel_parameters
  if (!is.null(bc_df) && is.data.frame(bc_df) && nrow(bc_df) > 0L && "Variable" %in% names(bc_df)) {
    bc_df <- as.data.frame(bc_df, stringsAsFactors = FALSE)
    s2o <- stats::setNames(orig_vars, safe_vars)
    mapped_v <- unname(s2o[as.character(bc_df$Variable)])
    bc_df$Variable <- ifelse(is.na(mapped_v), as.character(bc_df$Variable), mapped_v)
  } else {
    bc_df <- NULL
  }

  # SBM canonical summaries (plain R objects — zero externalptr for clean CAS!)
  sbm_out <- NULL
  if (identical(edge_prior, "Stochastic-Block") && isTRUE(sbm_allowed) && !is.null(fit$sbm)) {
    sbm <- fit$sbm
    coc <- as.matrix(sbm$posterior_mean_coclustering_matrix)
    r_ord <- match(safe_vars, rownames(coc))
    c_ord <- match(safe_vars, colnames(coc))
    if (!anyNA(r_ord) && !anyNA(c_ord)) {
      coc_ord <- coc[r_ord, c_ord, drop = FALSE]
      dimnames(coc_ord) <- list(orig_vars, orig_vars)

      map_alloc <- function(al) {
        al_nms <- names(al) %||% rownames(coc)
        ord <- match(safe_vars, al_nms)
        stats::setNames(as.integer(al[ord]), orig_vars)
      }

      sbm_out <- list(
        posterior_mean_allocations         = map_alloc(sbm$posterior_mean_allocations),
        posterior_mode_allocations         = map_alloc(sbm$posterior_mode_allocations),
        posterior_num_blocks               = as.data.frame(sbm$posterior_num_blocks),
        posterior_mean_coclustering_matrix = coc_ord,
        lambda                             = lambda,
        dirichlet_alpha                    = dirichlet_alpha
      )
    }
  }

  out <- list(
    inclusion_probs      = inc_probs,
    bf                   = inc_bf,
    structure            = structure,
    estimates            = estimates,
    graph                = graph,
    variable_type        = var_types,
    baseline_category    = baselines,
    log_odds             = remap_mat(fit$log_odds),
    precision_matrix     = remap_mat(fit$precision_matrix),
    partial_correlations = remap_mat(fit$partial_correlations),
    blume_capel_params   = bc_df,
    convergence          = conv_canon,
    sample_graphs        = reduced$sample_graphs,
    graph_weights        = reduced$graph_weights,
    sbm                  = sbm_out
  )

  if (isTRUE(is_diff)) {
    out$baseline_samples_posterior <- samples_post
    out$convergence_is_baseline    <- TRUE
    out$group_estimates            <- remap_edge_rows(fit$group_estimates)
    out$pairwise_group_differences <- remap_edge_rows(fit$pairwise_group_differences)
  } else {
    out$samples_posterior <- samples_post
  }

  out
}

# Pure qgraph::centrality z-score helper (0 ggplot2, exact match to centralityPlot z-scores)
.bna_centrality_zscores <- function(w_mat, labels) {
  cent <- .net_with_null_device(
    suppressWarnings(qgraph::centrality(as.matrix(w_mat), weighted = TRUE, signed = TRUE, all.shortest.paths = FALSE))
  )
  zscore <- function(v) {
    v <- as.numeric(v)
    v[!is.finite(v)] <- NA_real_
    ok <- !is.na(v)
    res <- rep(0, length(v))
    if (sum(ok) >= 2L) {
      s <- stats::sd(v[ok])
      if (is.finite(s) && s > 0) res[ok] <- (v[ok] - mean(v[ok])) / s
    }
    res
  }
  measures <- c("Closeness", "Betweenness", "Strength", "ExpectedInfluence")
  vals <- c(
    zscore(cent$Closeness),
    zscore(cent$Betweenness / 2),
    zscore(cent$OutDegree),
    zscore(cent$OutExpectedInfluence)
  )
  data.frame(
    node    = rep(labels, times = length(measures)),
    measure = rep(measures, each = length(labels)),
    value   = vals,
    stringsAsFactors = FALSE
  )
}

# ── Cached Compute Steps (`jasp_step(cache = "auto")`) ────────────────────────

step_bna_fit_networks <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    view, vars, display_vars, grp_var, bc_vars, bc_levels, qml_type_keys, qml_type_vals,
    edge_prior, g_prior, beta_alpha, beta_beta, beta_alpha_between, beta_beta_between,
    lambda, dirichlet_alpha, inter_family, inter_scale, inter_scale_base, inter_alpha,
    inter_beta, diff_family, thresh_family, thresh_alpha, thresh_beta, thresh_scale,
    burnin, iter, chains, update_method, set_seed, seed
) {
  has_group <- !is.null(grp_var) && nzchar(grp_var)
  sbm_allowed <- !has_group

  if (identical(edge_prior, "Stochastic-Block") && !sbm_allowed) {
    jaspNg::jasp_validation_error(
      "The Stochastic block model edge prior is not available when Split is selected. Please use Bernoulli or Beta-binomial."
    )
  }

  df <- view$to_data_frame()
  check_cols <- c(vars, if (has_group) grp_var)
  df <- df[stats::complete.cases(df[, check_cols, drop = FALSE]), , drop = FALSE]

  if (nrow(df) < 3L) {
    jaspNg::jasp_validation_error("At least 3 complete observations are required to estimate a Bayesian network.")
  }

  sp <- .net_split_by_group(df, vars, if (has_group) grp_var else NULL)
  if (has_group && length(sp$groups) < 2L) {
    jaspNg::jasp_validation_error("At least 2 groups are required when comparing networks across groups.")
  }
  for (g_nm in names(sp$groups)) {
    if (nrow(sp$groups[[g_nm]]) < 3L) {
      jaspNg::jasp_validation_error(sprintf(
        "At least 3 complete observations are required in every group (group '%s' has %d).",
        g_nm, nrow(sp$groups[[g_nm]])
      ))
    }
  }

  bc_entries <- lapply(seq_along(bc_vars), function(i) list(variable = bc_vars[i], levels = bc_levels[i]))
  qml_tmap <- if (length(qml_type_keys) > 0L) stats::setNames(qml_type_vals, qml_type_keys) else character(0)

  # Verify Blume-Capel >= 3 observed categories per group
  if (length(bc_vars) > 0L) {
    too_few <- list()
    for (g_nm in names(sp$groups)) {
      gdf <- sp$groups[[g_nm]]
      bad <- bc_vars[vapply(bc_vars, function(v) length(unique(stats::na.omit(gdf[[v]]))) < 3L, logical(1L))]
      if (length(bad) > 0L) too_few[[g_nm]] <- bad
    }
    if (length(too_few) > 0L) {
      offending <- unique(unlist(too_few, use.names = FALSE))
      off_disp <- display_vars[match(offending, vars)]
      jaspNg::jasp_validation_error(sprintf(
        "The Blume-Capel model requires at least three observed categories, but fewer were observed for %s. Please uncheck B-C to treat this variable as ordinal.",
        paste(off_disp, collapse = ", ")
      ))
    }
  }

  pooled_df <- do.call(rbind, sp$groups)
  pooled_spec <- .bna_build_variable_spec(pooled_df, vars, display_vars, bc_entries, qml_tmap)

  if (identical(inter_family, "beta-prime") && any(pooled_spec$type == "continuous")) {
    jaspNg::jasp_validation_error(
      "The Beta-prime prior on the partial association parameters is not available when continuous variables are included. Please select Normal or Cauchy."
    )
  }

  # Safe ASCII column aliasing (prevents hyphen / D11 token clashes inside bgms)
  amap <- jaspNg::jasp_alias_map(vars, prefix = "b")
  safe_vars <- unname(amap$to_safe[vars])

  n_groups <- length(sp$groups)
  group_names <- sp$group_levels
  use_compare <- has_group && n_groups >= 2L && all(pooled_spec$type %in% c("ordinal", "blume-capel"))

  # Guard Gibbs update method when non-continuous variables or compare mode are active
  eff_update <- update_method
  if (identical(eff_update, "gibbs") && !all(pooled_spec$type == "continuous")) {
    eff_update <- "nuts"
  }

  n_chains <- as.integer(chains)
  eff_seed <- if (isTRUE(set_seed)) as.integer(seed) else NULL

  single_inter_scale <- if (has_group) inter_scale_base else inter_scale
  inter_prior <- .bna_build_param_prior(inter_family, single_inter_scale, inter_alpha, inter_beta)
  thresh_prior <- .bna_build_param_prior(thresh_family, thresh_scale, thresh_alpha, thresh_beta)
  edge_prior_obj <- .bna_build_edge_prior(
    edge_prior, g_prior, beta_alpha, beta_beta,
    beta_alpha_between, beta_beta_between, dirichlet_alpha, lambda
  )

  fit_one <- function(sub_df, spec, lbl) {
    jaspNg::jasp_check_cancelled()
    df_prep <- .bna_prepare_bgms_df(sub_df, vars, spec$type)
    df_safe <- jaspNg::jasp_rename_to_safe(df_prep, amap)
    fit <- tryCatch(
      suppressWarnings(suppressMessages(
        easybgm::easybgm(
          data              = df_safe,
          type              = spec$type,
          baseline_category = spec$baseline_category,
          package           = "bgms",
          iter              = as.integer(iter),
          warmup            = as.integer(burnin),
          chains            = n_chains,
          cores             = 1L,
          seed              = eff_seed,
          save              = TRUE,
          centrality        = FALSE,
          progress          = FALSE,
          verbose           = FALSE,
          update_method     = eff_update,
          interaction_prior = inter_prior,
          threshold_prior   = thresh_prior,
          edge_prior        = edge_prior_obj,
          progress_callback = .bna_make_cancel_callback(lbl)
        )
      )),
      error = function(e) {
        disp_lookup <- stats::setNames(display_vars, vars)
        msg <- jaspNg::jasp_decode_aliases(conditionMessage(e), amap, data = disp_lookup)
        jaspNg::jasp_validation_error(sprintf("Bayesian network estimation failed: %s", msg))
      }
    )
    .bna_extract_fit(
      fit, safe_vars, vars, spec$type, spec$baseline_category,
      edge_prior = edge_prior, sbm_allowed = sbm_allowed,
      is_diff = FALSE, lambda = lambda, dirichlet_alpha = dirichlet_alpha
    )
  }

  networks <- list()

  jaspNg::jasp_with_optional_seed(set_seed, seed, {
    if (isTRUE(use_compare)) {
      jaspNg::jasp_check_cancelled()
      grp_ind <- rep(seq_len(n_groups), times = vapply(sp$groups, nrow, integer(1L)))
      pooled_prep <- .bna_prepare_bgms_df(pooled_df, vars, pooled_spec$type)
      pooled_safe <- jaspNg::jasp_rename_to_safe(pooled_prep, amap)

      diff_prior_obj <- .bna_build_edge_prior(
        edge_prior, g_prior, beta_alpha, beta_beta,
        beta_alpha_between, beta_beta_between, dirichlet_alpha, lambda
      )
      diff_fam_str <- if (identical(tolower(diff_family), "cauchy")) "Cauchy" else "Normal"

      cmp_fit <- tryCatch(
        suppressWarnings(suppressMessages(
          easybgm::easybgm_compare(
            data              = pooled_safe,
            package           = "bgms",
            group_indicator   = grp_ind,
            type              = pooled_spec$type,
            baseline_category = pooled_spec$baseline_category,
            iter              = as.integer(iter),
            warmup            = as.integer(burnin),
            chains            = n_chains,
            cores             = 1L,
            seed              = eff_seed,
            save              = TRUE,
            progress          = FALSE,
            verbose           = FALSE,
            update_method     = if (identical(eff_update, "gibbs")) "nuts" else eff_update,
            interaction_prior = inter_prior,
            threshold_prior   = thresh_prior,
            difference_prior  = diff_prior_obj,
            difference_family = diff_fam_str,
            difference_scale  = inter_scale,
            progress_callback = .bna_make_cancel_callback("Estimating group comparison")
          )
        )),
        error = function(e) jaspNg::jasp_validation_error(sprintf("Group comparison failed: %s", conditionMessage(e)))
      )

      diff_net <- .bna_extract_fit(
        cmp_fit, safe_vars, vars, pooled_spec$type, pooled_spec$baseline_category,
        edge_prior = edge_prior, sbm_allowed = FALSE, is_diff = TRUE
      )
      diff_net$label <- "Differences"
      diff_net$role  <- "differences"
      networks[["differences"]] <- diff_net

      pooled_net <- fit_one(pooled_df, pooled_spec, "Estimating pooled network")
      pooled_net$label <- "Pooled"
      pooled_net$role  <- "pooled"
      networks[["pooled"]] <- pooled_net
    }

    for (g_i in seq_len(n_groups)) {
      g_spec <- .bna_build_variable_spec(sp$groups[[g_i]], vars, display_vars, bc_entries, qml_tmap)
      lbl <- if (n_groups > 1L) sprintf("Estimating %s", group_names[g_i]) else "Estimating network"
      g_net <- fit_one(sp$groups[[g_i]], g_spec, lbl)
      g_net$label <- group_names[g_i]
      g_net$role  <- "group"
      networks[[paste0("group", g_i)]] <- g_net
    }
  })

  compare_unavailable_reason <- if (!use_compare && has_group && n_groups >= 2L) {
    "Difference network not estimated: all selected variables must be ordinal or Blume-Capel. Showing separate group estimates instead."
  } else {
    NULL
  }

  list(
    networks                   = networks,
    has_differences            = isTRUE(use_compare),
    compare_unavailable_reason = compare_unavailable_reason
  )
}

step_bna_centrality <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    est_list, samples_list, vars, with_ci
) {
  out <- vector("list", length(est_list))
  names(out) <- names(est_list)
  n_var <- length(vars)

  for (nm in names(est_list)) {
    jaspNg::jasp_check_cancelled()
    est_m <- est_list[[nm]]
    pt <- .bna_centrality_zscores(est_m, vars)
    colnames(pt)[3L] <- "posterior_mean"

    if (isTRUE(with_ci) && !is.null(samples_list[[nm]]) && nrow(samples_list[[nm]]) > 0L) {
      s_mat <- as.matrix(samples_list[[nm]])
      n_draws <- nrow(s_mat)
      draws <- matrix(0, nrow = nrow(pt), ncol = n_draws)
      for (d in seq_len(n_draws)) {
        if (d %% 50L == 0L) jaspNg::jasp_check_cancelled()
        g_d <- .net_vec_to_symmat(s_mat[d, ], n_var, labels = vars)
        draws[, d] <- .bna_centrality_zscores(g_d, vars)$value
      }
      p_means <- rowMeans(draws)
      hdi_m <- apply(draws, 1L, function(x) {
        if (length(unique(x)) <= 1L) return(c(lower = x[1L], upper = x[1L]))
        HDInterval::hdi(x, allowSplit = FALSE)
      })
      out[[nm]] <- data.frame(
        node           = pt$node,
        measure        = pt$measure,
        posterior_mean = p_means,
        lower          = as.numeric(hdi_m["lower", ]),
        upper          = as.numeric(hdi_m["upper", ]),
        stringsAsFactors = FALSE
      )
    } else {
      out[[nm]] <- pt
    }
  }
  out
}

step_bna_layout <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    graphs_list, layout_mode, repulsion
) {
  .net_compute_average_layout(graphs_list, layout_mode = layout_mode, repulsion = repulsion)
}

# ── Parameter HDI & Convergence Helpers ───────────────────────────────────────

.bna_compute_parameter_hdi <- function(nw, vars, display_vars, coverage, abbr_flag = FALSE, abbr_len = 4L) {
  s_post <- nw$samples_posterior
  if (is.null(s_post)) return(NULL)
  n_var <- length(vars)
  idx <- .bna_upper_tri_index(n_var)
  edge_labels <- paste0(display_vars[idx[, 2L]], "-", display_vars[idx[, 1L]])
  if (isTRUE(abbr_flag)) {
    edge_labels <- .net_abbreviate(edge_labels, TRUE, abbr_len)
  }

  hdi_mat <- apply(s_post, 2L, function(x) {
    if (length(unique(x)) <= 1L) return(c(lower = x[1L], upper = x[1L]))
    HDInterval::hdi(x, credMass = coverage)
  })
  p_means <- colMeans(s_post)
  mpm <- if (!is.null(nw$graph)) nw$graph[idx] else rep(NA_real_, nrow(idx))

  df <- data.frame(
    mean                      = as.numeric(p_means),
    lower                     = as.numeric(hdi_mat["lower", ]),
    upper                     = as.numeric(hdi_mat["upper", ]),
    medianProbabilityEstimate = as.numeric(mpm),
    edge                      = as.character(edge_labels),
    stringsAsFactors          = FALSE
  )
  df[order(df$mean), , drop = FALSE]
}

.bna_edge_convergence <- function(nw, n_var, n_chains) {
  n_edges <- (n_var * (n_var - 1L)) %/% 2L
  if (is.numeric(nw$convergence) && length(nw$convergence) >= n_edges) {
    return(as.numeric(nw$convergence[seq_len(n_edges)]))
  }
  s_post <- nw$samples_posterior %||% nw$baseline_samples_posterior
  if (is.null(s_post) || ncol(s_post) < n_edges || nrow(s_post) < 4L) return(NULL)
  vapply(seq_len(n_edges), function(k) .bna_rhat_fallback(s_post[, k], n_chains), numeric(1L))
}

.bna_mask_mpm <- function(mat, inc_probs) {
  if (is.null(mat) || is.null(inc_probs)) return(mat)
  mm <- as.matrix(mat)
  ip <- as.matrix(inc_probs)
  if (all(dim(mm) == dim(ip))) {
    mask <- ip <= 0.5
    mask[is.na(mask)] <- FALSE
    mm[mask] <- 0
  }
  mm
}

# ── Main Exported Analysis Entry Point ────────────────────────────────────────

#' Bayesian Network Analysis (`BayesianNetworkAnalysis`) for NEO JASP.
#' @export
BayesianNetworkAnalysis <- jaspNg::jasp_analysis(
  "BayesianNetworkAnalysis",
  options    = BayesianNetworkAnalysisOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  parsed <- .bna_parse_variables_input(opts)
  vars <- parsed$variables
  bc_entries <- parsed$blume_capel
  qml_tmap <- parsed$qml_type_map
  grp_var <- opts$grouping_variable
  if (!is.null(grp_var) && !nzchar(grp_var)) grp_var <- NULL
  has_group <- !is.null(grp_var)

  if (length(vars) < 3L) {
    report$table(
      id      = "summary_of_network",
      title   = "Summary of Network",
      columns = list(
        jaspNg::jasp_col("nodes",        "Number of nodes",                            "int"),
        jaspNg::jasp_col("included",     "Number of included edges",                   "string"),
        jaspNg::jasp_col("excluded",     "Number of excluded edges",                   "int"),
        jaspNg::jasp_col("inconclusive", "Number of edges with inconclusive evidence", "int"),
        jaspNg::jasp_col("sparsity",     "Sparsity",                                   "number")
      ),
      rows = list(),
      footnotes = c("Edge categorization is based on the inclusion criteria BF: included (BF10 >= threshold), excluded (BF10 <= 1/threshold), inconclusive (otherwise).")
    )
    return(report)
  }

  display_vars <- .net_display_names(vars, data = data)
  sel_cols <- unique(c(vars, if (has_group) grp_var))
  view <- data$select(sel_cols)

  bc_vars   <- if (length(bc_entries) > 0L) vapply(bc_entries, `[[`, character(1L), "variable") else character(0)
  bc_levels <- if (length(bc_entries) > 0L) vapply(bc_entries, `[[`, character(1L), "levels") else character(0)

  # Step 1: MCMC Network Estimation (cached)
  fit_res <- step_bna_fit_networks(
    view               = view,
    vars               = vars,
    display_vars       = display_vars,
    grp_var            = grp_var %||% "",
    bc_vars            = bc_vars,
    bc_levels          = bc_levels,
    qml_type_keys      = names(qml_tmap),
    qml_type_vals      = unname(as.character(qml_tmap)),
    edge_prior         = opts$edge_prior,
    g_prior            = opts$g_prior,
    beta_alpha         = opts$beta_alpha,
    beta_beta          = opts$beta_beta,
    beta_alpha_between = opts$beta_alpha_between,
    beta_beta_between  = opts$beta_beta_between,
    lambda             = opts$lambda,
    dirichlet_alpha    = opts$dirichlet_alpha,
    inter_family       = opts$interaction_prior_family,
    inter_scale        = opts$interaction_scale,
    inter_scale_base   = opts$interaction_scale_baseline,
    inter_alpha        = opts$interaction_alpha,
    inter_beta         = opts$interaction_beta,
    diff_family        = opts$difference_prior_family,
    thresh_family      = opts$threshold_prior_family,
    thresh_alpha       = opts$threshold_alpha,
    thresh_beta        = opts$threshold_beta,
    thresh_scale       = opts$threshold_scale,
    burnin             = opts$burnin,
    iter               = opts$iter,
    chains             = opts$chains,
    update_method      = opts$omrf_update_method,
    set_seed           = opts$set_seed,
    seed               = opts$seed
  )

  all_networks    <- fit_res$networks
  has_differences <- isTRUE(fit_res$has_differences)
  n_graphs        <- length(all_networks)
  n_var           <- length(vars)
  n_edges         <- (n_var * (n_var - 1L)) %/% 2L
  n_chains        <- as.integer(opts$chains)
  nw_labels       <- unname(vapply(all_networks, function(nw) nw$label %||% "Network", character(1L)))
  nw_roles        <- unname(vapply(all_networks, function(nw) nw$role %||% "group", character(1L)))

  # Layout (cached separately from MCMC)
  need_layout <- isTRUE(opts$network_plot) || isTRUE(opts$evidence_plot)
  layout_mat <- if (need_layout) {
    step_bna_layout(
      graphs_list = lapply(all_networks, `[[`, "graph"),
      layout_mode = opts$layout,
      repulsion   = opts$layout_spring_repulsion
    )
  } else {
    NULL
  }

  # ── 1. Summary of Network Table ─────────────────────────────────────────────
  threshold_ov <- opts$edge_specific_overview_inclusion_criteria
  sum_footnotes <- c("Edge categorization is based on the inclusion criteria BF: included (BF10 >= threshold), excluded (BF10 <= 1/threshold), inconclusive (otherwise).")
  if (opts$min_edge_strength != 0) {
    ignored <- vapply(all_networks, function(nw) !anyNA(nw$graph) && all(abs(nw$graph) <= opts$min_edge_strength), logical(1L))
    if (any(ignored)) {
      sum_footnotes <- c(sum_footnotes,
        "Warning: Minimum edge strength ignored in the network plot because it was larger than the absolute value of the strongest edge.")
    }
  }
  if (!is.null(fit_res$compare_unavailable_reason)) {
    sum_footnotes <- c(sum_footnotes, paste("Warning:", fit_res$compare_unavailable_reason))
  }

  if (has_differences) {
    nw_diff <- all_networks[["differences"]]
    ev <- .bna_evidence_category(nw_diff$bf[upper.tri(nw_diff$bf, diag = FALSE)], threshold_ov)
    report$table(
      id      = "summary_of_network",
      title   = "Summary of Network",
      columns = list(
        jaspNg::jasp_col("nodes",        "Number of nodes",                            "int"),
        jaspNg::jasp_col("included",     "Number of different edges",                  "string"),
        jaspNg::jasp_col("excluded",     "Number of equal edges",                      "int"),
        jaspNg::jasp_col("inconclusive", "Number of edges with inconclusive evidence", "int")
      ),
      rows = list(list(
        nodes        = as.integer(n_var),
        included     = paste(sum(ev == "included"), "/", n_edges),
        excluded     = as.integer(sum(ev == "excluded")),
        inconclusive = as.integer(sum(ev == "inconclusive"))
      )),
      footnotes = sum_footnotes
    )
  } else {
    sum_cols <- list()
    if (n_graphs > 1L) sum_cols[[1L]] <- jaspNg::jasp_col("info", "Network", "string")
    sum_cols <- c(sum_cols, list(
      jaspNg::jasp_col("nodes",        "Number of nodes",                            "int"),
      jaspNg::jasp_col("included",     "Number of included edges",                   "string"),
      jaspNg::jasp_col("excluded",     "Number of excluded edges",                   "int"),
      jaspNg::jasp_col("inconclusive", "Number of edges with inconclusive evidence", "int"),
      jaspNg::jasp_col("sparsity",     "Sparsity",                                   "number")
    ))
    sum_rows <- lapply(seq_len(n_graphs), function(i) {
      nw <- all_networks[[i]]
      ev <- .bna_evidence_category(nw$bf[upper.tri(nw$bf, diag = FALSE)], threshold_ov)
      n_inc <- sum(ev == "included")
      row <- list(
        nodes        = as.integer(n_var),
        included     = paste(n_inc, "/", n_edges),
        excluded     = as.integer(sum(ev == "excluded")),
        inconclusive = as.integer(sum(ev == "inconclusive")),
        sparsity     = 1 - n_inc / n_edges
      )
      if (n_graphs > 1L) row <- c(list(info = nw_labels[i]), row)
      row
    })
    report$table(
      id        = "summary_of_network",
      title     = "Summary of Network",
      columns   = sum_cols,
      rows      = sum_rows,
      footnotes = sum_footnotes
    )
  }

  # ── 2. Edge Specific Overview Table ─────────────────────────────────────────
  if (isTRUE(opts$edge_specific_overview_table)) {
    ut_idx <- .bna_upper_tri_index(n_var)
    relations <- paste0(display_vars[ut_idx[, 2L]], "-", display_vars[ut_idx[, 1L]])

    if (has_differences) {
      nw_diff <- all_networks[["differences"]]
      inc_p <- nw_diff$inclusion_probs[ut_idx]
      inc_bf <- nw_diff$bf[ut_idx]
      cat_map <- c(included = "difference", excluded = "equal", inconclusive = "inconclusive")
      cats <- unname(cat_map[.bna_evidence_category(inc_bf, threshold_ov)])
      in_model <- !is.na(inc_p) & inc_p > 0.5
      grp_labels <- unname(nw_labels[nw_roles == "group"])

      cols <- list(jaspNg::jasp_col("relation", "Relation", "string"))
      row_mat <- list(relation = relations)

      g_diffs <- nw_diff$pairwise_group_differences
      if (!is.null(g_diffs) && ncol(g_diffs) > 0L) {
        g_pairs <- utils::combn(length(grp_labels), 2L)
        for (k in seq_len(ncol(g_pairs))) {
          cname <- paste0("difference_", k)
          ctitle <- sprintf("%s - %s", grp_labels[g_pairs[2L, k]], grp_labels[g_pairs[1L, k]])
          cols[[length(cols) + 1L]] <- jaspNg::jasp_col(cname, ctitle, "number", overtitle = "Difference")
          row_mat[[cname]] <- ifelse(in_model, as.numeric(g_diffs[, k]), 0)
        }
      } else {
        cols[[length(cols) + 1L]] <- jaspNg::jasp_col("difference_1", "Difference Estimate", "number")
        row_mat[["difference_1"]] <- ifelse(in_model, as.numeric(nw_diff$estimates[ut_idx]), 0)
      }

      cols <- c(cols, list(
        jaspNg::jasp_col("inclusion_prob", "Posterior Diff. Prob.", "number"),
        jaspNg::jasp_col("inclusion_bf",   "Difference BF",         "number"),
        jaspNg::jasp_col("category",       "Category",              "string")
      ))
      row_mat$inclusion_prob <- as.numeric(inc_p)
      row_mat$inclusion_bf   <- as.numeric(inc_bf)
      row_mat$category       <- cats

      conv <- .bna_edge_convergence(nw_diff, n_var, n_chains)
      if (!is.null(conv)) {
        cols[[length(cols) + 1L]] <- jaspNg::jasp_col("convergence", "Convergence (baseline)", "number")
        row_mat$convergence <- conv
      }

      g_est <- nw_diff$group_estimates
      if (!is.null(g_est)) {
        for (g in seq_len(ncol(g_est))) {
          cname <- paste0("group_estimate_", g)
          cols[[length(cols) + 1L]] <- jaspNg::jasp_col(cname, "Estimate", "number", overtitle = grp_labels[g])
          row_mat[[cname]] <- as.numeric(g_est[, g])
        }
      }

      if ("pooled" %in% names(all_networks)) {
        cols[[length(cols) + 1L]] <- jaspNg::jasp_col("pooled_estimate", "Estimate", "number", overtitle = "Pooled")
        row_mat$pooled_estimate <- as.numeric(all_networks[["pooled"]]$graph[ut_idx])
      }

      rows_list <- lapply(seq_len(n_edges), function(r) lapply(row_mat, `[[`, r))
      report$table(
        id        = "edge_specific_overview",
        title     = "Edge Specific Overview",
        columns   = cols,
        rows      = rows_list,
        footnotes = c(
          "Difference estimates are based on the median probability model: edges with a posterior difference probability <= 0.5 are set to zero.",
          "Group estimates are posterior means of the joint model used for the group comparison.",
          "Bayes factors with values of infinity indicate that the estimated posterior difference probability is either 1 or 0."
        )
      )
    } else {
      for (i in seq_len(n_graphs)) {
        nw <- all_networks[[i]]
        inc_p <- as.numeric(nw$inclusion_probs[ut_idx])
        inc_bf <- as.numeric(nw$bf[ut_idx])
        est_v <- as.numeric(nw$graph[ut_idx])
        cat_map <- c(included = "included", excluded = "excluded", inconclusive = "inconclusive")
        cats <- unname(cat_map[.bna_evidence_category(inc_bf, threshold_ov)])
        conv <- .bna_edge_convergence(nw, n_var, n_chains)

        cols <- list(
          jaspNg::jasp_col("relation",       "Relation",              "string"),
          jaspNg::jasp_col("estimate",       "Estimate",              "number"),
          jaspNg::jasp_col("inclusion_prob", "Posterior Incl. Prob.", "number"),
          jaspNg::jasp_col("inclusion_bf",   "Inclusion BF",          "number"),
          jaspNg::jasp_col("category",       "Category",              "string")
        )
        if (!is.null(conv)) {
          cols[[length(cols) + 1L]] <- jaspNg::jasp_col("convergence", "Convergence", "number")
        }

        rows_list <- lapply(seq_len(n_edges), function(r) {
          row <- list(
            relation       = relations[r],
            estimate       = est_v[r],
            inclusion_prob = inc_p[r],
            inclusion_bf   = inc_bf[r],
            category       = cats[r]
          )
          if (!is.null(conv)) row$convergence <- conv[r]
          row
        })

        tid <- if (n_graphs == 1L) "edge_specific_overview" else paste0("edge_specific_overview_", i, "_", jaspNg::jasp_slug_id(nw_labels[i]))
        ttitle <- if (n_graphs == 1L) "Edge Specific Overview" else paste0("Edge Specific Overview — ", nw_labels[i])
        report$table(
          id        = tid,
          title     = ttitle,
          columns   = cols,
          rows      = rows_list,
          footnotes = c(
            "Estimates are based on the median probability model: edges with a posterior inclusion probability <= 0.5 are set to zero.",
            "Bayes factors with values of infinity indicate that the estimated posterior inclusion probability is either 1 or 0."
          )
        )
      }
    }

    # Blume-Capel Main Effects Table(s)
    if (length(bc_entries) > 0L) {
      bc_nws <- Filter(function(nw) is.data.frame(nw$blume_capel_params) && nrow(nw$blume_capel_params) > 0L, all_networks)
      for (idx_bc in seq_along(bc_nws)) {
        nw_bc <- bc_nws[[idx_bc]]
        bc <- nw_bc$blume_capel_params
        get_bc_col <- function(nm, def = NA_real_) if (nm %in% names(bc)) bc[[nm]] else rep(def, nrow(bc))
        eff_raw <- as.character(get_bc_col("Effect", NA_character_))
        eff_lbl <- ifelse(eff_raw == "linear", "Linear", ifelse(eff_raw == "quadratic", "Quadratic", eff_raw))
        v_disp <- .net_display_names(as.character(get_bc_col("Variable", NA_character_)), data = data)

        rows_bc <- lapply(seq_len(nrow(bc)), function(r) {
          list(
            variable    = v_disp[r],
            effect      = eff_lbl[r],
            baseline    = as.integer(get_bc_col("Baseline Category")[r]),
            estimate    = as.numeric(get_bc_col("Estimate")[r]),
            sd          = as.numeric(get_bc_col("Posterior SD")[r]),
            lower       = as.numeric(get_bc_col("Lower 2.5%")[r]),
            upper       = as.numeric(get_bc_col("Upper 97.5%")[r]),
            convergence = as.numeric(get_bc_col("Convergence")[r])
          )
        })
        tid <- if (length(bc_nws) == 1L) "blume_capel_table" else paste0("blume_capel_table_", idx_bc, "_", jaspNg::jasp_slug_id(nw_bc$label %||% idx_bc))
        ttitle <- if (length(bc_nws) == 1L) "Blume-Capel Main Effects" else paste0("Blume-Capel Main Effects — ", nw_bc$label)
        report$table(
          id      = tid,
          title   = ttitle,
          columns = list(
            jaspNg::jasp_col("variable",    "Variable",          "string"),
            jaspNg::jasp_col("effect",      "Effect",            "string"),
            jaspNg::jasp_col("baseline",    "Baseline Category", "int"),
            jaspNg::jasp_col("estimate",    "Estimate",          "number"),
            jaspNg::jasp_col("sd",          "Posterior SD",      "number"),
            jaspNg::jasp_col("lower",       "Lower",             "number", overtitle = "95% Credible Interval"),
            jaspNg::jasp_col("upper",       "Upper",             "number", overtitle = "95% Credible Interval"),
            jaspNg::jasp_col("convergence", "Convergence",       "number")
          ),
          rows      = rows_bc,
          footnotes = c("The linear and quadratic contributions of the Blume-Capel model for the category thresholds, reported relative to the baseline category.")
        )
      }
    }

    # Interpretative Scale Tables (Log-odds / Partial Correlations)
    if (isTRUE(opts$show_interpretative_scale_estimates) && !has_group) {
      nw1 <- all_networks[[1L]]
      emit_mat_table <- function(mat, tid, ttitle) {
        if (is.null(mat)) return(invisible(NULL))
        masked <- .bna_mask_mpm(mat, nw1$inclusion_probs)
        col_keys <- paste0("v_", seq_len(ncol(masked)))
        cols <- c(
          list(jaspNg::jasp_col("variable", "Variable", "string")),
          lapply(seq_len(ncol(masked)), function(j) jaspNg::jasp_col(col_keys[j], display_vars[j], "number"))
        )
        rows_m <- lapply(seq_len(nrow(masked)), function(r) {
          row <- list(variable = display_vars[r])
          for (j in seq_len(ncol(masked))) row[[col_keys[j]]] <- as.numeric(masked[r, j])
          row
        })
        report$table(id = tid, title = ttitle, columns = cols, rows = rows_m)
      }
      emit_mat_table(nw1$log_odds,             "interpretative_log_odds",  "Log-odds")
      emit_mat_table(nw1$partial_correlations, "interpretative_pcor",      "Partial Correlations")
    }
  }

  # ── 3. Parameter HDI Table ──────────────────────────────────────────────────
  if (isTRUE(opts$parameter_hdi_table) && !has_group) {
    cov_tbl <- opts$parameter_hdi_table_coverage
    cov_pct <- round(cov_tbl * 100)
    nw1 <- all_networks[[1L]]
    post_df <- .bna_compute_parameter_hdi(nw1, vars, display_vars, cov_tbl, opts$label_abbreviation, opts$label_abbreviation_length)
    if (!is.null(post_df)) {
      post_desc <- post_df[order(post_df$mean, decreasing = TRUE), , drop = FALSE]
      rows_hdi <- lapply(seq_len(nrow(post_desc)), function(r) {
        list(
          relation = post_desc$edge[r],
          mean     = post_desc$mean[r],
          lower    = post_desc$lower[r],
          upper    = post_desc$upper[r],
          mpm      = post_desc$medianProbabilityEstimate[r]
        )
      })
      report$table(
        id      = "parameter_hdi_table",
        title   = "Parameter HDI Table",
        columns = list(
          jaspNg::jasp_col("relation", "Relation",                          "string"),
          jaspNg::jasp_col("mean",     "Posterior Mean",                    "number"),
          jaspNg::jasp_col("lower",    "Lower",                             "number", overtitle = sprintf("%d%% HDI", cov_pct)),
          jaspNg::jasp_col("upper",    "Upper",                             "number", overtitle = sprintf("%d%% HDI", cov_pct)),
          jaspNg::jasp_col("mpm",      "Median Probability Model Estimate", "number")
        ),
        rows      = rows_hdi,
        footnotes = c("The posterior mean averages over all posterior samples. The median probability model estimate sets edges with posterior inclusion probability <= 0.5 to zero.")
      )
    }
  }

  # ── 4. Edge Evidence Probability Table ──────────────────────────────────────
  if (isTRUE(opts$edge_evidence_table)) {
    ev_cols <- list(jaspNg::jasp_col("variable", "Variable", "string"))
    for (i in seq_len(n_graphs)) {
      ot <- nw_labels[i]
      for (v_i in seq_len(n_var)) {
        ev_cols[[length(ev_cols) + 1L]] <- jaspNg::jasp_col(
          paste0("v_", i, "_", v_i), display_vars[v_i], "number", overtitle = ot
        )
      }
    }
    mats <- lapply(all_networks, function(nw) {
      if (identical(opts$evidence_type, "inclusionProbability")) {
        nw$inclusion_probs
      } else if (identical(opts$evidence_type, "BF10")) {
        nw$bf
      } else if (identical(opts$evidence_type, "BF01")) {
        1 / nw$bf
      } else {
        log(nw$bf)
      }
    })
    ev_rows <- lapply(seq_len(n_var), function(r) {
      row <- list(variable = display_vars[r])
      for (i in seq_len(n_graphs)) {
        m <- mats[[i]]
        for (v_i in seq_len(n_var)) {
          row[[paste0("v_", i, "_", v_i)]] <- as.numeric(m[r, v_i])
        }
      }
      row
    })
    ev_fn <- if (opts$evidence_type %in% c("BF10", "BF01")) {
      c("Bayes factors with values of infinity indicate that the estimated posterior inclusion probability is either 1 or 0.")
    } else {
      NULL
    }
    report$table(
      id        = "edge_evidence_table",
      title     = "Edge evidence probability table",
      columns   = ev_cols,
      rows      = ev_rows,
      footnotes = ev_fn
    )
  }

  # ── 5. Centrality Table & Plot (ungrouped only) ─────────────────────────────
  need_cent <- !has_group && (isTRUE(opts$centrality_table) || isTRUE(opts$centrality_plot))
  cent_list <- if (need_cent) {
    step_bna_centrality(
      est_list     = lapply(all_networks, `[[`, "estimates"),
      samples_list = lapply(all_networks, `[[`, "samples_posterior"),
      vars         = vars,
      with_ci      = isTRUE(opts$credibility_interval)
    )
  } else {
    NULL
  }

  if (isTRUE(opts$centrality_table) && !has_group && !is.null(cent_list)) {
    cdf <- cent_list[[1L]]
    get_m <- function(m_nm) {
      sub <- cdf[cdf$measure == m_nm, , drop = FALSE]
      sub$posterior_mean[match(vars, sub$node)]
    }
    cent_rows <- lapply(seq_len(n_var), function(r) {
      list(
        variable           = display_vars[r],
        betweenness        = get_m("Betweenness")[r],
        closeness          = get_m("Closeness")[r],
        strength           = get_m("Strength")[r],
        expected_influence = get_m("ExpectedInfluence")[r]
      )
    })
    cent_fn <- if (isTRUE(opts$credibility_interval)) {
      "Centrality measures are standardized to z-scores across nodes and averaged over the networks sampled from the posterior."
    } else {
      "Centrality measures are standardized to z-scores across nodes and computed on the posterior mean network."
    }
    report$table(
      id      = "centrality_table",
      title   = "Centrality measures per variable",
      columns = list(
        jaspNg::jasp_col("variable",           "Variable",           "string"),
        jaspNg::jasp_col("betweenness",        "Betweenness",        "number", overtitle = nw_labels[1L]),
        jaspNg::jasp_col("closeness",          "Closeness",          "number", overtitle = nw_labels[1L]),
        jaspNg::jasp_col("strength",           "Strength",           "number", overtitle = nw_labels[1L]),
        jaspNg::jasp_col("expected_influence", "Expected influence", "number", overtitle = nw_labels[1L])
      ),
      rows      = cent_rows,
      footnotes = c(cent_fn)
    )
  }

  # ── 6. Stochastic Block Model Tables (when SBM & ungrouped) ─────────────────
  sbm_active <- identical(opts$edge_prior, "Stochastic-Block") && !has_group
  nw_sbm <- if (sbm_active) all_networks[[1L]]$sbm else NULL

  if (sbm_active && !is.null(nw_sbm)) {
    if (isTRUE(opts$cluster_allocations_table)) {
      is_mean <- identical(opts$cluster_allocations_type, "mean")
      alloc_vec <- if (is_mean) nw_sbm$posterior_mean_allocations else nw_sbm$posterior_mode_allocations
      t_title <- if (is_mean) "Cluster Allocations (Posterior Mean)" else "Cluster Allocations (Posterior Mode)"
      rows_al <- lapply(seq_len(n_var), function(r) {
        list(variable = display_vars[r], allocation = as.integer(alloc_vec[r]))
      })
      report$table(
        id      = "sbm_allocations_table",
        title   = t_title,
        columns = list(
          jaspNg::jasp_col("variable",   "Variable", "string"),
          jaspNg::jasp_col("allocation", "Cluster",  "int")
        ),
        rows = rows_al
      )
    }

    if (isTRUE(opts$posterior_num_blocks_table)) {
      pnb <- nw_sbm$posterior_num_blocks
      probs <- as.numeric(pnb[[1L]])
      rows_nb <- lapply(seq_along(probs), function(k) {
        list(num_blocks = as.integer(k), probability = probs[k])
      })
      report$table(
        id      = "sbm_num_blocks_table",
        title   = "Posterior Probabilities for the Number of Clusters",
        columns = list(
          jaspNg::jasp_col("num_blocks",  "Number of blocks",      "int"),
          jaspNg::jasp_col("probability", "Posterior probability", "number")
        ),
        rows = rows_nb
      )
    }

    if (isTRUE(opts$posterior_coclustering_matrix_table)) {
      coc <- nw_sbm$posterior_mean_coclustering_matrix
      col_keys <- paste0("v_", seq_len(n_var))
      cols_cc <- c(
        list(jaspNg::jasp_col("variable", "Variable", "string")),
        lapply(seq_len(n_var), function(j) jaspNg::jasp_col(col_keys[j], display_vars[j], "number"))
      )
      rows_cc <- lapply(seq_len(n_var), function(r) {
        row <- list(variable = display_vars[r])
        for (j in seq_len(n_var)) row[[col_keys[j]]] <- as.numeric(coc[r, j])
        row
      })
      report$table(
        id      = "sbm_coclustering_table",
        title   = "Posterior Co-clustering Matrix",
        columns = cols_cc,
        rows    = rows_cc
      )
    }

    if (isTRUE(opts$cluster_bayes_factor)) {
      # Reconstruct lightweight easybgm-compatible shell (no external pointers!)
      sbm_shell <- structure(
        list(
          fit_arguments = list(lambda = nw_sbm$lambda, dirichlet_alpha = nw_sbm$dirichlet_alpha),
          sbm           = list(posterior_num_blocks = nw_sbm$posterior_num_blocks)
        ),
        class = "easybgm"
      )
      if (identical(opts$cluster_bayes_factor_type, "complement")) {
        bf_val <- tryCatch(
          suppressWarnings(as.numeric(easybgm::clusterBayesfactor(sbm_shell, type = "complement"))),
          error = function(e) NA_real_
        )
        report$table(
          id      = "sbm_cluster_bf_table",
          title   = "Cluster Bayes Factor",
          columns = list(
            jaspNg::jasp_col("hypothesis", "Hypothesis",   "string"),
            jaspNg::jasp_col("bf",         "Bayes factor", "number")
          ),
          rows = list(list(hypothesis = "Clustering vs. no clustering", bf = bf_val))
        )
      } else {
        b1 <- min(as.integer(opts$cluster_bayes_factor_b1), n_var)
        b2 <- min(as.integer(opts$cluster_bayes_factor_b2), n_var)
        bf_val <- tryCatch(
          suppressWarnings(as.numeric(easybgm::clusterBayesfactor(sbm_shell, type = "point", b1 = b1, b2 = b2))),
          error = function(e) NA_real_
        )
        report$table(
          id      = "sbm_cluster_bf_table",
          title   = "Cluster Bayes Factor",
          columns = list(
            jaspNg::jasp_col("b1", "H1",   "int"),
            jaspNg::jasp_col("b2", "H2",   "int"),
            jaspNg::jasp_col("bf", "BF12", "number")
          ),
          rows = list(list(b1 = b1, b2 = b2, bf = bf_val))
        )
      }
    }
  }

  # ── 7. Vega-Lite v6 Plots ───────────────────────────────────────────────────
  node_groups <- .net_resolve_node_groups(vars, opts)

  # 7a. Network Plot (only when NOT comparing networks with differences)
  if (isTRUE(opts$network_plot) && !has_differences) {
    leg_flags <- .net_legend_flags(n_graphs, opts$legend, opts$legend_specific_plot_number, has_legend_content = TRUE)
    for (i in seq_len(n_graphs)) {
      nw <- all_networks[[i]]
      pid <- if (n_graphs == 1L) "network_plot" else paste0("network_plot_", i, "_", jaspNg::jasp_slug_id(nw_labels[i]))
      ptitle <- if (n_graphs == 1L) "Network Plot" else paste0("Network Plot — ", nw_labels[i])
      spec <- .plot_network_graph(
        w_mat          = nw$graph,
        layout         = layout_mat,
        display_labels = display_vars,
        opts           = opts,
        show_legend    = leg_flags[i],
        node_groups    = node_groups,
        bayesian_bf    = nw$bf,
        method         = "Bayesian"
      )
      report$plot(pid, ptitle, spec, width = 460L, height = 400L)
    }
  }

  # 7b. Edge Evidence Plot
  if (isTRUE(opts$evidence_plot)) {
    ev_nets <- if (has_differences) all_networks["differences"] else all_networks
    ev_lbls <- vapply(ev_nets, function(nw) nw$label %||% "Network", character(1L))
    n_ev <- length(ev_nets)
    leg_flags <- .net_legend_flags(n_ev, opts$legend, opts$legend_specific_plot_number, has_legend_content = TRUE)
    for (i in seq_len(n_ev)) {
      nw <- ev_nets[[i]]
      pid <- if (n_ev == 1L) "edge_evidence_plot" else paste0("edge_evidence_plot_", i, "_", jaspNg::jasp_slug_id(ev_lbls[i]))
      ptitle <- if (n_ev == 1L) "Edge Evidence Plot" else paste0("Edge Evidence Plot — ", ev_lbls[i])
      spec <- .plot_evidence_network(
        bf_mat         = nw$bf,
        layout         = layout_mat,
        display_labels = display_vars,
        opts           = opts,
        show_legend    = leg_flags[i],
        node_groups    = node_groups
      )
      report$plot(pid, ptitle, spec, width = 460L, height = 400L)
    }
  }

  # 7c. Centrality Plot (ungrouped only)
  if (isTRUE(opts$centrality_plot) && !has_group && !is.null(cent_list)) {
    sel_flags <- c(
      Betweenness       = isTRUE(opts$betweenness),
      Closeness         = isTRUE(opts$closeness),
      Strength          = isTRUE(opts$strength),
      ExpectedInfluence = isTRUE(opts$expected_influence)
    )
    sel_keys <- names(sel_flags)[sel_flags]
    if (length(sel_keys) > 0L) {
      pretty_map <- c(
        Betweenness       = "Betweenness",
        Closeness         = "Closeness",
        Strength          = "Strength",
        ExpectedInfluence = "Expected Influence"
      )
      cdf <- cent_list[[1L]]
      sub <- cdf[cdf$measure %in% sel_keys, , drop = FALSE]
      v_map <- stats::setNames(display_vars, vars)
      long_df <- data.frame(
        node    = unname(v_map[sub$node]),
        measure = unname(pretty_map[sub$measure]),
        value   = as.numeric(sub$posterior_mean),
        group   = nw_labels[1L],
        stringsAsFactors = FALSE
      )
      has_ci <- isTRUE(opts$credibility_interval) && all(c("lower", "upper") %in% names(sub))
      if (has_ci) {
        long_df$lower <- as.numeric(sub$lower)
        long_df$upper <- as.numeric(sub$upper)
      }
      sel_pretty <- unname(pretty_map[sel_keys])
      spec_c <- .plot_centrality_or_clustering(long_df, sel_pretty, opts, group_title = "Network", has_ci = has_ci)
      report$plot("centrality_plot", "Centrality Plot", spec_c, width = as.integer(200L + 130L * length(sel_pretty)), height = 340L)
    }
  }

  # 7d. Parameter HDI Plot (ungrouped only)
  if (isTRUE(opts$parameter_hdi_plot) && !has_group) {
    cov_plt <- opts$parameter_hdi_plot_coverage
    nw1 <- all_networks[[1L]]
    post_df <- .bna_compute_parameter_hdi(nw1, vars, display_vars, cov_plt, opts$label_abbreviation, opts$label_abbreviation_length)
    if (!is.null(post_df) && nrow(post_df) > 0L) {
      spec_hdi <- .plot_parameter_hdi(post_df, coverage = cov_plt)
      report$plot("parameter_hdi_plot", "Parameter HDI Plot", spec_hdi, width = 500L, height = max(280L, min(680L, as.integer(26L * nrow(post_df) + 70L))))
    }
  }

  # 7e. Posterior Structure Probability Plot
  if (isTRUE(opts$posterior_structure_plot) && !has_group) {
    nw1 <- all_networks[[1L]]
    if (!is.null(nw1$graph_weights) && length(nw1$graph_weights) > 0L) {
      spec_ps <- .plot_posterior_structure(nw1$graph_weights)
      report$plot("posterior_structure_plot", "Posterior Probability Structure Plot", spec_ps, width = 460L, height = 320L)
    }
  }

  # 7f. Posterior Complexity Probability Plot
  if (isTRUE(opts$complexity_plot) && !has_group) {
    nw1 <- all_networks[[1L]]
    if (!is.null(nw1$sample_graphs) && length(nw1$sample_graphs) > 0L) {
      spec_cx <- .plot_posterior_complexity(nw1$sample_graphs, nw1$graph_weights)
      report$plot("posterior_complexity_plot", "Posterior Complexity Probability Plot", spec_cx, width = 460L, height = 320L)
    }
  }

  # 7g. SBM Co-clustering Matrix Plot
  if (isTRUE(opts$coclustering_plot) && sbm_active && !is.null(nw_sbm)) {
    spec_cc <- .plot_coclustering_heatmap(nw_sbm$posterior_mean_coclustering_matrix, display_vars)
    report$plot("sbm_coclustering_plot", "Co-clustering Matrix Plot", spec_cc, width = 440L, height = 400L)
  }

  report
}

# Theme-free Vega-Lite v6 plot builders for jaspNetworkNg via jaspGraphsNg.
# Rules enforced on every chart:
#   - Never hardcode backgrounds, fonts, or jasp_zoom
#   - Always set clip = TRUE on curves, rules, ribbons, points, and text layers
#   - Always use vl_text() for text encodings (NEVER vl_t(), which is temporal)
#   - Secondary channels (x2 / y2) use vl_field() (never vl_q())
#   - Lazy data.frames preserved in spec$data$values for >3,000-row Arrow sidecars
#   - Grouped/multi-series plots emit legends.length >= 1 with consistent encodings

# ── Shared Node-Edge Graph Canvas (used by Weighted & Evidence Network Plots) ─

.net_pos_num <- function(x, default = 1, lo = 0.01) {
  v <- suppressWarnings(as.numeric(x %||% default)[1L])
  if (is.na(v) || !is.finite(v) || v < lo) default else v
}

.net_graph_scales <- function() {
  sc <- jaspGraphsNg::vl_scale(domain = c(-1.32, 1.32), nice = FALSE)
  list(x = sc, y = sc)
}

.net_edge_label_layer <- function(edge_df, text_col, scales, opts) {
  el_size <- round(max(7, min(16, 9 * as.numeric(opts$edge_label_size %||% 1))))
  jaspGraphsNg::vl_chart(edge_df) |>
    jaspGraphsNg::vl_mark_text(clip = TRUE, fontSize = el_size, baseline = "middle", align = "center", color = "#222222") |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_q("xm", title = NULL, axis = NULL, scale = scales$x),
      y    = jaspGraphsNg::vl_q("ym", title = NULL, axis = NULL, scale = scales$y),
      text = jaspGraphsNg::vl_text(text_col)
    )
}

.net_assemble_graph <- function(coords, display_labels, opts, show_legend,
                                node_groups = NULL, mgm_types = NULL,
                                edge_layers = list(), subtitle_parts = character(0)) {
  n_nodes <- nrow(coords)
  full_labels <- as.character(display_labels)
  abbr_labels <- .net_abbreviate(full_labels, opts$label_abbreviation, opts$label_abbreviation_length)
  in_legend <- identical(opts$variable_names_shown, "inLegend")

  node_df <- data.frame(
    x          = coords[, 1L],
    y          = coords[, 2L],
    node_label = if (in_legend) as.character(seq_len(n_nodes)) else abbr_labels,
    full_name  = full_labels,
    legend_key = paste0(seq_len(n_nodes), ": ", full_labels),
    stringsAsFactors = FALSE
  )

  has_groups <- !is.null(node_groups) && isTRUE(node_groups$has_groups)
  mgm_mode <- if (!is.null(mgm_types)) as.character(opts$mgm_variable_type_shown %||% "nodeShape") else "hide"
  use_mgm_color <- !is.null(mgm_types) && identical(mgm_mode, "nodeColor")
  use_mgm_shape <- !is.null(mgm_types) && identical(mgm_mode, "nodeShape")
  mgm_label_map <- c(g = "Continuous", c = "Categorical", p = "Count")

  use_fill_scale <- TRUE
  if (use_mgm_color) {
    node_df$node_group <- unname(mgm_label_map[mgm_types])
    grp_domain <- unique(node_df$node_group)
    grp_range  <- unname(c(Continuous = "#00A9E6", Categorical = "#FB8B00", Count = "#00BA63")[grp_domain])
    fill_title <- "Variable Type"
  } else if (has_groups) {
    node_df$node_group <- node_groups$group_per_node
    grp_domain <- node_groups$group_levels
    grp_range  <- node_groups$group_colors
    fill_title <- "Group"
  } else if (in_legend) {
    node_df$node_group <- node_df$legend_key
    grp_domain <- node_df$legend_key
    grp_range  <- rep("#F5F7FA", n_nodes)
    fill_title <- "Variables"
  } else {
    use_fill_scale <- FALSE
  }
  if (use_mgm_shape) node_df$var_type <- unname(mgm_label_map[mgm_types])

  scales <- .net_graph_scales()
  node_size_mult  <- .net_pos_num(opts$node_size,  default = 1, lo = 0.01)
  label_size_mult <- .net_pos_num(opts$label_size, default = 1, lo = 0.01)

  node_area <- round(max(260, min(2800, 900 * (node_size_mult^1.4) / max(1, sqrt(n_nodes / 5)))))
  base_font <- if (isTRUE(opts$label_scale)) {
    round(max(8, min(16, 11 * label_size_mult * sqrt(node_area / 900))))
  } else {
    round(max(8, min(18, 11 * label_size_mult)))
  }

  node_enc <- list(
    x       = jaspGraphsNg::vl_q("x", title = NULL, axis = NULL, scale = scales$x),
    y       = jaspGraphsNg::vl_q("y", title = NULL, axis = NULL, scale = scales$y),
    tooltip = list(jaspGraphsNg::vl_tooltip("full_name:N", title = "Variable"))
  )
  if (use_fill_scale) {
    node_enc$fill <- jaspGraphsNg::vl_n(
      "node_group",
      title  = fill_title,
      scale  = jaspGraphsNg::vl_scale(domain = grp_domain, range = grp_range),
      legend = if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = fill_title) else NULL
    )
    node_enc$tooltip[[length(node_enc$tooltip) + 1L]] <- jaspGraphsNg::vl_tooltip("node_group:N", title = fill_title)
  }
  if (use_mgm_shape) {
    shp_dom <- unique(node_df$var_type)
    shp_map <- c(Continuous = "circle", Categorical = "square", Count = "triangle-up")
    node_enc$shape <- jaspGraphsNg::vl_n(
      "var_type",
      title  = "Variable Type",
      scale  = jaspGraphsNg::vl_scale(domain = shp_dom, range = unname(shp_map[shp_dom])),
      legend = if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = "Variable Type") else NULL
    )
    node_enc$tooltip[[length(node_enc$tooltip) + 1L]] <- jaspGraphsNg::vl_tooltip("var_type:N", title = "Type")
  }

  node_mark_args <- list(filled = TRUE, size = node_area, stroke = "#2B2B2B", strokeWidth = 1.4,
                         opacity = 1, fillOpacity = 1, strokeOpacity = 1, clip = TRUE)
  if (!use_fill_scale) node_mark_args$fill <- "#F5F7FA"

  node_layer <- do.call(jaspGraphsNg::vl_mark_point, c(list(jaspGraphsNg::vl_chart(node_df)), node_mark_args))
  node_layer <- do.call(jaspGraphsNg::vl_encode, c(list(node_layer), node_enc))

  label_layer <- jaspGraphsNg::vl_chart(node_df) |>
    jaspGraphsNg::vl_mark_text(clip = TRUE, baseline = "middle", align = "center",
                               fontSize = base_font, fontWeight = "bold", color = "#111111") |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_q("x", title = NULL, axis = NULL, scale = scales$x),
      y    = jaspGraphsNg::vl_q("y", title = NULL, axis = NULL, scale = scales$y),
      text = jaspGraphsNg::vl_text("node_label")
    )

  layers <- c(edge_layers, list(node_layer, label_layer))
  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_properties(
      width  = 380L,
      height = 380L,
      title  = if (length(subtitle_parts) > 0L) list(text = "", subtitle = paste(subtitle_parts, collapse = " — ")) else NULL
    )
}

# ── 1. Weighted Network Graph (Classical & Bayesian) ──────────────────────────

.plot_network_graph <- function(w_mat, layout, display_labels, opts,
                                show_legend = TRUE, node_groups = NULL,
                                mgm_types = NULL, bayesian_bf = NULL,
                                method = c("frequentist", "Bayesian"),
                                title_subtitle = NULL) {
  method <- match.arg(method)
  w <- as.matrix(w_mat)
  n_nodes <- nrow(w)
  diag(w) <- 0
  w[!is.finite(w)] <- 0

  if (identical(method, "frequentist")) {
    if (!isTRUE(opts$weighted_network)) w <- sign(w)
    if (!isTRUE(opts$signed_network))   w <- abs(w)
  } else if (!is.null(bayesian_bf) && !is.null(opts$network_plot_inclusion_criteria)) {
    bf_m <- as.matrix(bayesian_bf)
    w[is.na(bf_m) | bf_m < as.numeric(opts$network_plot_inclusion_criteria)] <- 0
  }

  min_e <- as.numeric(opts$min_edge_strength %||% 0)
  max_e <- as.numeric(opts$max_edge_strength %||% 0)
  cut_v <- as.numeric(opts$cut %||% 0)
  if (min_e <= 0 || all(abs(w) <= min_e)) min_e <- 0
  if (max_e <= 0 || (min_e > 0 && max_e <= min_e)) max_e <- max(abs(w), na.rm = TRUE)
  if (!is.finite(max_e) || max_e <= 0) max_e <- 1.0

  coords <- .net_rescale_layout(layout)
  full_labels <- as.character(display_labels)
  edge_pos <- as.numeric(opts$edge_label_position %||% 0.5)
  if (!is.finite(edge_pos) || edge_pos < 0 || edge_pos > 1) edge_pos <- 0.5

  idx <- .net_upper_tri_index(n_nodes)
  vals <- if (nrow(idx) > 0L) w[idx] else numeric(0)
  avals <- abs(vals)
  keep <- avals > 0 & avals >= min_e

  edge_layers <- list()
  if (any(keep)) {
    ii <- idx[keep, 1L]; jj <- idx[keep, 2L]
    v_k <- vals[keep]; av_k <- avals[keep]
    sc_str <- pmin(1.0, av_k / max_e)
    alpha_v <- if (cut_v > 0) ifelse(av_k < cut_v, 0.22 + 0.38 * (av_k / cut_v), 0.30 + 0.70 * sc_str) else 0.30 + 0.70 * sc_str
    edge_df <- data.frame(
      from_label = full_labels[ii],
      to_label   = full_labels[jj],
      x1         = coords[ii, 1L],
      y1         = coords[ii, 2L],
      x2         = coords[jj, 1L],
      y2         = coords[jj, 2L],
      xm         = (1 - edge_pos) * coords[ii, 1L] + edge_pos * coords[jj, 1L],
      ym         = (1 - edge_pos) * coords[ii, 2L] + edge_pos * coords[jj, 2L],
      weight     = v_k,
      rel_width  = pmax(0.08, sc_str),
      alpha      = pmin(1.0, pmax(0.18, alpha_v)),
      sign       = ifelse(v_k >= 0, "Positive", "Negative"),
      edge_label = sprintf("%.2f", v_k),
      stringsAsFactors = FALSE
    )

    scales <- .net_graph_scales()
    edge_pal <- .net_edge_palette_colors(opts$edge_palette)
    edge_size_mult <- .net_pos_num(opts$edge_size, default = 1, lo = 0.01)
    has_neg <- any(edge_df$sign == "Negative")
    sign_dom <- if (has_neg) c("Positive", "Negative") else "Positive"
    sign_rng <- if (has_neg) c(edge_pal$pos, edge_pal$neg) else edge_pal$pos

    edge_layers[[1L]] <- jaspGraphsNg::vl_chart(edge_df) |>
      jaspGraphsNg::vl_mark_rule(clip = TRUE, strokeCap = "round") |>
      jaspGraphsNg::vl_encode(
        x           = jaspGraphsNg::vl_q("x1", title = NULL, axis = NULL, scale = scales$x),
        y           = jaspGraphsNg::vl_q("y1", title = NULL, axis = NULL, scale = scales$y),
        x2          = jaspGraphsNg::vl_field("x2"),
        y2          = jaspGraphsNg::vl_field("y2"),
        stroke      = jaspGraphsNg::vl_n(
          "sign", title = "Edge",
          scale  = jaspGraphsNg::vl_scale(domain = sign_dom, range = sign_rng),
          legend = if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = "Edge") else NULL
        ),
        strokeWidth = jaspGraphsNg::vl_q(
          "rel_width",
          scale  = jaspGraphsNg::vl_scale(domain = c(0, 1), range = c(0.8 * edge_size_mult, 5.2 * edge_size_mult)),
          legend = NULL
        ),
        opacity     = jaspGraphsNg::vl_q(
          "alpha",
          scale  = jaspGraphsNg::vl_scale(domain = c(0, 1), range = c(0.18, 1.0)),
          legend = NULL
        ),
        tooltip     = list(
          jaspGraphsNg::vl_tooltip("from_label:N", title = "From"),
          jaspGraphsNg::vl_tooltip("to_label:N",   title = "To"),
          jaspGraphsNg::vl_tooltip("weight:Q",     title = "Weight", format = ".3f"),
          jaspGraphsNg::vl_tooltip("sign:N",       title = "Sign")
        )
      )
    if (isTRUE(opts$edge_labels)) {
      edge_layers[[2L]] <- .net_edge_label_layer(edge_df, "edge_label", scales, opts)
    }
  }

  subtitle_parts <- c(
    if (!is.null(title_subtitle) && nzchar(title_subtitle)) title_subtitle,
    if (isTRUE(opts$details)) sprintf("Min: %.3g | Max: %.3g | Cut: %.3g", min_e, max_e, cut_v)
  )
  .net_assemble_graph(coords, display_labels, opts, show_legend,
                      node_groups = node_groups, mgm_types = mgm_types,
                      edge_layers = edge_layers, subtitle_parts = subtitle_parts)
}

# ── 2. Bayesian Edge Evidence Network Plot ────────────────────────────────────

.plot_evidence_network <- function(bf_mat, layout, display_labels, opts,
                                   show_legend = TRUE, node_groups = NULL) {
  bf <- as.matrix(bf_mat)
  n_nodes <- nrow(bf)
  coords <- .net_rescale_layout(layout)
  full_labels <- as.character(display_labels)
  thresh <- as.numeric(opts$edge_inclusion_criteria %||% 10)
  if (!is.finite(thresh) || thresh < 1) thresh <- 10
  edge_pos <- as.numeric(opts$edge_label_position %||% 0.5)
  if (!is.finite(edge_pos) || edge_pos < 0 || edge_pos > 1) edge_pos <- 0.5

  idx <- .net_upper_tri_index(n_nodes)
  bvals <- if (nrow(idx) > 0L) bf[idx] else numeric(0)
  cats <- ifelse(
    !is.na(bvals) & bvals >= thresh, "Evidence for inclusion",
    ifelse(!is.na(bvals) & bvals <= 1 / thresh, "Evidence for exclusion", "Absence of evidence")
  )
  keep <- (cats == "Evidence for inclusion" & isTRUE(opts$edge_inclusion)) |
    (cats == "Evidence for exclusion" & isTRUE(opts$edge_exclusion)) |
    (cats == "Absence of evidence" & isTRUE(opts$edge_absence))

  edge_layers <- list()
  if (any(keep)) {
    ii <- idx[keep, 1L]; jj <- idx[keep, 2L]
    bk <- bvals[keep]
    edge_df <- data.frame(
      from_label = full_labels[ii],
      to_label   = full_labels[jj],
      x1         = coords[ii, 1L],
      y1         = coords[ii, 2L],
      x2         = coords[jj, 1L],
      y2         = coords[jj, 2L],
      xm         = (1 - edge_pos) * coords[ii, 1L] + edge_pos * coords[jj, 1L],
      ym         = (1 - edge_pos) * coords[ii, 2L] + edge_pos * coords[jj, 2L],
      bf_label   = ifelse(is.na(bk), "NA", ifelse(is.infinite(bk), "Inf", sprintf("%.2f", bk))),
      category   = cats[keep],
      stringsAsFactors = FALSE
    )

    scales <- .net_graph_scales()
    edge_size_mult <- .net_pos_num(opts$edge_size, default = 1, lo = 0.2)
    ev_dom <- c("Evidence for inclusion", "Evidence for exclusion", "Absence of evidence")
    ev_rng <- c("#36648B", "#EEB004", "#BFBFBF")

    edge_layers[[1L]] <- jaspGraphsNg::vl_chart(edge_df) |>
      jaspGraphsNg::vl_mark_rule(clip = TRUE, strokeWidth = 2.4 * edge_size_mult, strokeCap = "round") |>
      jaspGraphsNg::vl_encode(
        x      = jaspGraphsNg::vl_q("x1", title = NULL, axis = NULL, scale = scales$x),
        y      = jaspGraphsNg::vl_q("y1", title = NULL, axis = NULL, scale = scales$y),
        x2     = jaspGraphsNg::vl_field("x2"),
        y2     = jaspGraphsNg::vl_field("y2"),
        stroke = jaspGraphsNg::vl_n(
          "category", title = "Evidence",
          scale  = jaspGraphsNg::vl_scale(domain = ev_dom, range = ev_rng),
          legend = if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = "Evidence") else NULL
        ),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("from_label:N", title = "From"),
          jaspGraphsNg::vl_tooltip("to_label:N",   title = "To"),
          jaspGraphsNg::vl_tooltip("bf_label:N",   title = jaspBayesNg::jb_bf_header("BF10")),
          jaspGraphsNg::vl_tooltip("category:N",   title = "Category")
        )
      )
    if (isTRUE(opts$edge_labels)) {
      edge_layers[[2L]] <- .net_edge_label_layer(edge_df, "bf_label", scales, opts)
    }
  }

  .net_assemble_graph(coords, display_labels, opts, show_legend,
                      node_groups = node_groups, edge_layers = edge_layers)
}

# ── 3. Multi-panel Centrality / Clustering Plot ───────────────────────────────

.plot_centrality_or_clustering <- function(long_df, measures, opts, group_title = NULL, has_ci = FALSE) {
  df <- long_df
  df$node <- .net_abbreviate(as.character(df$node), opts$label_abbreviation, opts$label_abbreviation_length)

  # Natural variable ordering matching Classic centrality plots
  node_order <- unique(.net_natural_sort(as.character(df$node)))
  if (identical(opts$variable_names_shown, "inLegend")) {
    df$node <- as.character(match(df$node, node_order))
    node_order <- as.character(seq_along(node_order))
  }
  df$node_idx <- match(df$node, node_order)

  is_grouped <- "group" %in% names(df) && length(unique(stats::na.omit(df$group))) > 1L
  show_leg <- is_grouped && !identical(opts$legend, "hide")
  grp_title <- if (!is.null(group_title) && nzchar(group_title)) group_title else "Network"

  col_enc <- if (is_grouped) {
    grp_levels <- unique(as.character(df$group))
    jaspGraphsNg::vl_n(
      "group", title = grp_title,
      scale  = jaspGraphsNg::jg_discrete_color_scale(grp_levels, "colorblind"),
      legend = if (show_leg) jaspGraphsNg::vl_legend(title = grp_title) else NULL
    )
  } else {
    NULL
  }

  panel_w <- max(130L, min(220L, as.integer(round(560 / max(1L, length(measures))))))
  panel_h <- max(220L, min(520L, as.integer(30L * length(node_order) + 60L)))

  panels <- lapply(seq_along(measures), function(mi) {
    m <- measures[mi]
    sub <- df[df$measure == m, , drop = FALSE]
    sub <- sub[order(sub$node_idx), , drop = FALSE]
    y_axis <- if (mi == 1L) jaspGraphsNg::vl_axis(title = NULL) else jaspGraphsNg::vl_axis(title = NULL, labels = FALSE, ticks = FALSE)
    y_enc <- jaspGraphsNg::vl_n("node", title = NULL, sort = node_order, axis = y_axis)

    sub_layers <- list()
    use_ci <- isTRUE(has_ci) && all(c("lower", "upper") %in% names(sub))
    if (use_ci) {
      eb_enc <- c(list(x = jaspGraphsNg::vl_q("lower", title = NULL), x2 = jaspGraphsNg::vl_field("upper"), y = y_enc),
                  if (is_grouped) list(color = col_enc))
      sub_layers[[length(sub_layers) + 1L]] <- do.call(
        jaspGraphsNg::vl_encode,
        c(list(jaspGraphsNg::vl_chart() |> jaspGraphsNg::vl_mark_rule(clip = TRUE, strokeWidth = 1.6, opacity = 0.75)), eb_enc)
      )
    }

    line_enc <- c(list(x = jaspGraphsNg::vl_q("value", title = NULL), y = y_enc, order = jaspGraphsNg::vl_q("node_idx")),
                  if (is_grouped) list(color = col_enc))
    sub_layers[[length(sub_layers) + 1L]] <- do.call(
      jaspGraphsNg::vl_encode,
      c(list(jaspGraphsNg::vl_chart() |> jaspGraphsNg::vl_mark_line(clip = TRUE, strokeWidth = 1.6)), line_enc)
    )

    pt_tt <- c(
      list(jaspGraphsNg::vl_tooltip("node:N", title = "Variable"), jaspGraphsNg::vl_tooltip("value:Q", title = m, format = ".3f")),
      if (use_ci) list(jaspGraphsNg::vl_tooltip("lower:Q", title = "95% HDI Lower", format = ".3f"),
                       jaspGraphsNg::vl_tooltip("upper:Q", title = "95% HDI Upper", format = ".3f")),
      if (is_grouped) list(jaspGraphsNg::vl_tooltip("group:N", title = grp_title))
    )
    pt_enc <- c(list(x = jaspGraphsNg::vl_q("value", title = NULL), y = y_enc, tooltip = pt_tt),
                if (is_grouped) list(color = col_enc))
    sub_layers[[length(sub_layers) + 1L]] <- do.call(
      jaspGraphsNg::vl_encode,
      c(list(jaspGraphsNg::vl_chart() |> jaspGraphsNg::vl_mark_point(filled = TRUE, size = 55, clip = TRUE)), pt_enc)
    )

    do.call(jaspGraphsNg::vl_layer, c(sub_layers, list(data = sub))) |>
      jaspGraphsNg::vl_properties(width = panel_w, height = panel_h, title = m)
  })

  if (length(panels) == 1L) return(panels[[1L]])
  spec <- do.call(jaspGraphsNg::vl_hconcat, panels)
  if (is_grouped) {
    spec <- spec |> jaspGraphsNg::vl_resolve_scale(color = "shared") |> jaspGraphsNg::vl_resolve_legend(color = "shared")
  }
  spec
}

# ── 4. Bootstrap Edge Accuracy CI Plot (nonparametric/parametric/jackknife) ───

.plot_bootstrap_edge_accuracy <- function(sum_df) {
  df <- sum_df[order(sum_df$sample, decreasing = TRUE), , drop = FALSE]
  edge_order <- df$edge_label
  df$edge_idx <- seq_len(nrow(df))

  mk <- function(val, lbl) {
    data.frame(edge_label = df$edge_label, edge_idx = df$edge_idx, value = val, series = lbl,
               ci_lower = df$ci_lower, ci_upper = df$ci_upper, stringsAsFactors = FALSE)
  }
  series_df <- rbind(mk(df$sample, "Sample"), mk(df$boot_mean, "Bootstrap mean"))
  col_enc <- jaspGraphsNg::vl_n(
    "series", title = "Estimate",
    scale  = jaspGraphsNg::vl_scale(domain = c("Sample", "Bootstrap mean"), range = c("#B2182B", "#222222")),
    legend = jaspGraphsNg::vl_legend(title = "Estimate")
  )
  x_axis <- jaspGraphsNg::vl_axis(tickCount = 5L)
  y_enc <- jaspGraphsNg::vl_n("edge_label", title = NULL, sort = edge_order)

  ci_layer <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_rule(clip = TRUE, strokeWidth = 2.6, opacity = 0.45, color = "#7F7F7F") |>
    jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("ci_lower", title = "Edge weight", axis = x_axis), x2 = jaspGraphsNg::vl_field("ci_upper"), y = y_enc)

  line_layer <- jaspGraphsNg::vl_chart(series_df) |>
    jaspGraphsNg::vl_mark_line(clip = TRUE, strokeWidth = 1.5) |>
    jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("value", title = "Edge weight", axis = x_axis), y = y_enc,
                            order = jaspGraphsNg::vl_q("edge_idx"), color = col_enc)

  pt_layer <- jaspGraphsNg::vl_chart(series_df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 45, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("value", title = "Edge weight", axis = x_axis), y = y_enc, color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("edge_label:N", title = "Edge"),
        jaspGraphsNg::vl_tooltip("series:N",     title = "Series"),
        jaspGraphsNg::vl_tooltip("value:Q",      title = "Weight", format = ".3f"),
        jaspGraphsNg::vl_tooltip("ci_lower:Q",   title = "95% CI Lower", format = ".3f"),
        jaspGraphsNg::vl_tooltip("ci_upper:Q",   title = "95% CI Upper", format = ".3f")
      )
    )

  h <- max(260L, min(680L, as.integer(22L * nrow(df) + 70L)))
  jaspGraphsNg::vl_layer(ci_layer, line_layer, pt_layer) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 460L, height = h)
}

# ── 5. Bootstrap Stability Plot via jaspGraphsNg::jg_curve_with_bands() ───────

.plot_bootstrap_stability <- function(stab_df, x_title = "Sampled cases (%)", subtitle_text = NULL) {
  df <- stab_df[order(stab_df$statistic, -stab_df$pct), , drop = FALSE]
  y_min <- min(c(0, df$ci_lower, df$mean_cor), na.rm = TRUE)
  y_dom <- c(max(-1.0, floor(y_min * 10) / 10), 1.0)

  spec <- jaspGraphsNg::jg_curve_with_bands(
    df          = df,
    x           = "pct",
    y           = "mean_cor",
    group       = "statistic",
    ci_lower    = "ci_lower",
    ci_upper    = "ci_upper",
    points_df   = df,
    x_label     = x_title,
    y_label     = "Average correlation with original sample",
    group_label = "Measure",
    group_order = unique(as.character(df$statistic)),
    x_scale     = jaspGraphsNg::vl_scale(reverse = TRUE),
    y_scale     = jaspGraphsNg::vl_scale(domain = y_dom),
    width       = 480L,
    height      = 320L,
    show_legend = TRUE
  )
  if (!is.null(subtitle_text) && nzchar(subtitle_text)) {
    spec <- spec |> jaspGraphsNg::vl_properties(title = list(text = "", subtitle = subtitle_text))
  }
  spec
}

# ── 6. Bootstrap Difference Test Heatmap (3-category discrete matrix) ─────────

.plot_bootstrap_difference <- function(diff_panels) {
  fill_enc <- jaspGraphsNg::vl_n(
    "status", title = "Difference Test",
    scale  = jaspGraphsNg::vl_scale(
      domain = c("Significant (p < .05)", "Not significant", "Sample value"),
      range  = c("#222222", "#D9D9D9", "#FFFFFF")
    ),
    legend = jaspGraphsNg::vl_legend(title = "Difference Test")
  )

  panel_specs <- lapply(names(diff_panels), function(m_title) {
    df <- diff_panels[[m_title]]
    ord <- unique(as.character(df$id1))
    sz <- max(160L, min(260L, as.integer(34L * length(ord) + 40L)))

    rect_layer <- jaspGraphsNg::vl_chart() |>
      jaspGraphsNg::vl_mark_rect(clip = TRUE, stroke = "#FFFFFF", strokeWidth = 1) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_n("id1", title = NULL, sort = ord),
        y = jaspGraphsNg::vl_n("id2", title = NULL, sort = rev(ord)),
        fill = fill_enc,
        tooltip = list(
          jaspGraphsNg::vl_tooltip("id1:N", title = "Node 1"),
          jaspGraphsNg::vl_tooltip("id2:N", title = "Node 2"),
          jaspGraphsNg::vl_tooltip("status:N", title = "Result"),
          jaspGraphsNg::vl_tooltip("detail:N", title = "Info")
        )
      )

    diag_df <- df[nzchar(df$diag_label), , drop = FALSE]
    layers <- if (nrow(diag_df) > 0L) {
      # Explicit static light-filled diagonal rect layer signals Dark-mode compiler
      # (`layerHasLightFilledNodeShapes`) to preserve crisp #111111 dark text on #FFFFFF tiles.
      diag_rect_layer <- jaspGraphsNg::vl_chart(diag_df) |>
        jaspGraphsNg::vl_mark_rect(clip = TRUE, fill = "#FFFFFF", stroke = "#FFFFFF", strokeWidth = 1) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_n("id1", title = NULL, sort = ord),
          y = jaspGraphsNg::vl_n("id2", title = NULL, sort = rev(ord)),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("id1:N", title = "Node 1"),
            jaspGraphsNg::vl_tooltip("id2:N", title = "Node 2"),
            jaspGraphsNg::vl_tooltip("status:N", title = "Result"),
            jaspGraphsNg::vl_tooltip("detail:N", title = "Info")
          )
        )
      txt_layer <- jaspGraphsNg::vl_chart(diag_df) |>
        jaspGraphsNg::vl_mark_text(clip = TRUE, fontSize = 10, color = "#111111", baseline = "middle", align = "center") |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_n("id1", title = NULL, sort = ord),
          y = jaspGraphsNg::vl_n("id2", title = NULL, sort = rev(ord)),
          text = jaspGraphsNg::vl_text("diag_label")
        )
      list(rect_layer, diag_rect_layer, txt_layer)
    } else {
      list(rect_layer)
    }
    do.call(jaspGraphsNg::vl_layer, c(layers, list(data = df))) |>
      jaspGraphsNg::vl_properties(width = sz, height = sz, title = m_title)
  })

  if (length(panel_specs) == 1L) return(panel_specs[[1L]])
  do.call(jaspGraphsNg::vl_hconcat, panel_specs) |>
    jaspGraphsNg::vl_resolve_scale(fill = "shared") |>
    jaspGraphsNg::vl_resolve_legend(fill = "shared")
}

# ── 7. Bayesian Parameter HDI Plot via jaspGraphsNg::jg_forest_plot() ─────────

.plot_parameter_hdi <- function(post_df, coverage = 0.95) {
  df <- post_df[order(post_df$mean, decreasing = TRUE), , drop = FALSE]
  jaspGraphsNg::jg_forest_plot(
    labels          = as.character(df$edge),
    estimates       = df$mean,
    ci_lower        = df$lower,
    ci_upper        = df$upper,
    zero_line       = TRUE,
    reference_value = 0.0,
    value_label     = "Partial Association",
    label_title     = "Relation",
    interval_label  = sprintf("%d%% HDI", round(coverage * 100)),
    width           = 460L,
    height          = max(260L, min(680L, as.integer(26L * nrow(df) + 70L)))
  )
}

# ── 8 & 9. Bayesian Posterior Structure & Complexity Probability Plots ────────

.plot_posterior_prob_dots <- function(x_vals, probs, x_title, y_title, x_int = FALSE) {
  df <- data.frame(x = x_vals, probability = probs, stringsAsFactors = FALSE)
  x_enc <- if (isTRUE(x_int)) {
    jaspGraphsNg::vl_q("x", title = x_title, axis = jaspGraphsNg::vl_axis(tickMinStep = 1))
  } else {
    jaspGraphsNg::vl_q("x", title = x_title)
  }
  y_max <- if (length(probs) > 0L) max(1e-6, max(probs, na.rm = TRUE) * 1.08) else 1.0
  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 58, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = x_enc,
      y       = jaspGraphsNg::vl_q("probability", title = y_title, scale = jaspGraphsNg::vl_scale(domain = c(0, y_max))),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x:Q",           title = x_title, format = "d"),
        jaspGraphsNg::vl_tooltip("probability:Q", title = "Posterior Probability", format = ".4f")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 440L, height = 300L)
}

.plot_posterior_structure <- function(graph_weights) {
  w <- as.numeric(graph_weights)
  w <- w[is.finite(w) & w >= 0]
  total <- sum(w)
  probs <- if (total > 0) sort(w / total, decreasing = TRUE) else numeric(0)
  .plot_posterior_prob_dots(seq_along(probs), probs, "Structure Index", "Posterior Structure Probability")
}

.plot_posterior_complexity <- function(sample_graphs, graph_weights) {
  complexities <- vapply(as.character(sample_graphs), function(s) {
    sum(strsplit(s, "", fixed = TRUE)[[1L]] == "1")
  }, integer(1L))
  agg <- stats::aggregate(as.numeric(graph_weights), by = list(complexity = complexities), FUN = sum)
  agg <- agg[order(agg$complexity), , drop = FALSE]
  total <- sum(agg$x)
  probs <- if (total > 0) agg$x / total else rep(0, nrow(agg))
  .plot_posterior_prob_dots(as.integer(agg$complexity), probs, "Number of edges", "Posterior Probability", x_int = TRUE)
}

# ── 10. Bayesian SBM Co-clustering Heatmap via jaspGraphsNg::jg_heatmap() ─────

.plot_coclustering_heatmap <- function(coclust_mat, display_labels) {
  labs <- as.character(display_labels)
  sz <- max(240L, min(460L, as.integer(45L * length(labs) + 60L)))
  jaspGraphsNg::jg_heatmap(
    row_labels   = labs,
    col_labels   = labs,
    values       = as.matrix(coclust_mat),
    value_label  = "Probability",
    annotate     = FALSE,
    value_format = ".3f",
    color_scheme = "blues",
    domain       = c(0.0, 1.0),
    domain_mid   = NULL,
    width        = sz,
    height       = sz
  )
}

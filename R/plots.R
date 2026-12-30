# Theme-free Vega-Lite v6 plot builders for jaspNetworkNg via jaspGraphsNg.
# Rules enforced on every chart:
#   - Never hardcode backgrounds, fonts, or jasp_zoom
#   - Always set clip = TRUE on curves, rules, ribbons, points, and text layers
#   - Always use vl_text() for text encodings (NEVER vl_t(), which is temporal)
#   - Secondary channels (x2 / y2) use vl_field() (never vl_q())
#   - Lazy data.frames preserved in spec$data$values for >3,000-row Arrow sidecars
#   - Grouped/multi-series plots emit legends.length >= 1 with consistent encodings

# ── 1. Weighted Network Graph (Classical & Bayesian) ──────────────────────────

.plot_network_graph <- function(w_mat,
                                layout,
                                display_labels,
                                opts,
                                show_legend       = TRUE,
                                node_groups       = NULL,
                                mgm_types         = NULL,
                                custom_edge_color = NULL,
                                bayesian_bf       = NULL,
                                method            = c("frequentist", "Bayesian"),
                                title_subtitle    = NULL) {
  method <- match.arg(method)
  w <- as.matrix(w_mat)
  n_nodes <- nrow(w)
  diag(w) <- 0
  w[!is.finite(w)] <- 0

  # Apply frequentist weighting/sign flags or Bayesian inclusion BF mask
  if (identical(method, "frequentist")) {
    if (!isTRUE(opts$weighted_network)) {
      w <- sign(w)
    }
    if (!isTRUE(opts$signed_network)) {
      w <- abs(w)
    }
  } else if (!is.null(bayesian_bf) && !is.null(opts$network_plot_inclusion_criteria)) {
    bf_m <- as.matrix(bayesian_bf)
    bf_thresh <- as.numeric(opts$network_plot_inclusion_criteria)
    w[is.na(bf_m) | bf_m < bf_thresh] <- 0
  }

  min_e <- as.numeric(opts$min_edge_strength %||% 0)
  max_e <- as.numeric(opts$max_edge_strength %||% 0)
  cut_v <- as.numeric(opts$cut %||% 0)
  if (min_e <= 0 || all(abs(w) <= min_e)) min_e <- 0
  if (max_e <= 0 || (min_e > 0 && max_e <= min_e)) max_e <- max(abs(w), na.rm = TRUE)
  if (!is.finite(max_e) || max_e <= 0) max_e <- 1.0

  coords <- .net_rescale_layout(layout)
  full_labels <- as.character(display_labels)
  abbr_labels <- .net_abbreviate(full_labels, opts$label_abbreviation, opts$label_abbreviation_length)

  in_legend <- identical(opts$variable_names_shown, "inLegend")
  node_text <- if (in_legend) as.character(seq_len(n_nodes)) else abbr_labels

  # Build edges data.frame from upper triangle
  edge_pal <- .net_edge_palette_colors(opts$edge_palette)
  edge_rows <- list()
  k <- 0L
  for (i in seq_len(max(0L, n_nodes - 1L))) {
    for (j in seq.int(i + 1L, n_nodes)) {
      val <- w[i, j]
      aval <- abs(val)
      if (aval <= 0 || aval < min_e) next
      k <- k + 1L
      scaled_strength <- min(1.0, aval / max_e)
      alpha_val <- if (cut_v > 0 && aval < cut_v) {
        0.22 + 0.38 * (aval / cut_v)
      } else {
        0.30 + 0.70 * scaled_strength
      }
      sign_lbl <- if (val >= 0) "Positive" else "Negative"
      edge_pos <- as.numeric(opts$edge_label_position %||% 0.5)
      if (!is.finite(edge_pos) || edge_pos < 0 || edge_pos > 1) edge_pos <- 0.5

      edge_rows[[k]] <- list(
        from_label = full_labels[i],
        to_label   = full_labels[j],
        x1         = coords[i, 1L],
        y1         = coords[i, 2L],
        x2         = coords[j, 1L],
        y2         = coords[j, 2L],
        xm         = (1 - edge_pos) * coords[i, 1L] + edge_pos * coords[j, 1L],
        ym         = (1 - edge_pos) * coords[i, 2L] + edge_pos * coords[j, 2L],
        weight     = val,
        abs_weight = aval,
        rel_width  = max(0.08, scaled_strength),
        alpha      = min(1.0, max(0.18, alpha_val)),
        sign       = sign_lbl,
        edge_label = sprintf("%.2f", val)
      )
    }
  }

  edge_df <- if (k > 0L) {
    do.call(rbind, lapply(edge_rows, as.data.frame, stringsAsFactors = FALSE))
  } else {
    data.frame(
      from_label = character(0), to_label = character(0),
      x1 = numeric(0), y1 = numeric(0), x2 = numeric(0), y2 = numeric(0),
      xm = numeric(0), ym = numeric(0),
      weight = numeric(0), abs_weight = numeric(0), rel_width = numeric(0),
      alpha = numeric(0), sign = character(0), edge_label = character(0),
      stringsAsFactors = FALSE
    )
  }

  # Node metadata (color groups / MGM variable types)
  node_df <- data.frame(
    node_idx   = seq_len(n_nodes),
    x          = coords[, 1L],
    y          = coords[, 2L],
    node_label = node_text,
    full_name  = full_labels,
    legend_key = paste0(seq_len(n_nodes), ": ", full_labels),
    stringsAsFactors = FALSE
  )

  has_groups <- !is.null(node_groups) && isTRUE(node_groups$has_groups)
  mgm_mode <- if (!is.null(mgm_types)) as.character(opts$mgm_variable_type_shown %||% "nodeShape") else "hide"
  use_mgm_color <- !is.null(mgm_types) && identical(mgm_mode, "nodeColor")
  use_mgm_shape <- !is.null(mgm_types) && identical(mgm_mode, "nodeShape")

  mgm_label_map <- c(g = "Continuous", c = "Categorical", p = "Count")
  if (use_mgm_color) {
    node_df$node_group <- unname(mgm_label_map[mgm_types])
    grp_domain <- unique(node_df$node_group)
    mgm_col_map <- c(Continuous = "#00A9E6", Categorical = "#FB8B00", Count = "#00BA63")
    grp_range <- unname(mgm_col_map[grp_domain])
    fill_title <- "Variable Type"
    use_fill_scale <- TRUE
  } else if (has_groups) {
    node_df$node_group <- node_groups$group_per_node
    grp_domain <- node_groups$group_levels
    grp_range  <- node_groups$group_colors
    fill_title <- "Group"
    use_fill_scale <- TRUE
  } else if (in_legend) {
    node_df$node_group <- node_df$legend_key
    grp_domain <- node_df$legend_key
    grp_range  <- rep("#F5F7FA", n_nodes)
    fill_title <- "Variables"
    use_fill_scale <- TRUE
  } else {
    use_fill_scale <- FALSE
  }

  if (use_mgm_shape) {
    node_df$var_type <- unname(mgm_label_map[mgm_types])
  }

  x_scale <- jaspGraphsNg::vl_scale(domain = c(-1.32, 1.32), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = c(-1.32, 1.32), nice = FALSE)

  edge_size_mult <- suppressWarnings(as.numeric(opts$edge_size %||% 1))
  if (is.na(edge_size_mult) || edge_size_mult <= 0) edge_size_mult <- 1
  node_size_mult <- suppressWarnings(as.numeric(opts$node_size %||% 1))
  if (is.na(node_size_mult) || node_size_mult <= 0) node_size_mult <- 1
  label_size_mult <- suppressWarnings(as.numeric(opts$label_size %||% 1))
  if (is.na(label_size_mult) || label_size_mult <= 0) label_size_mult <- 1

  node_area <- round(max(260, min(2800, 900 * (node_size_mult^1.4) / max(1, sqrt(n_nodes / 5)))))
  base_font <- if (isTRUE(opts$label_scale)) {
    round(max(8, min(16, 11 * label_size_mult * sqrt(node_area / 900))))
  } else {
    round(max(8, min(18, 11 * label_size_mult)))
  }

  layers <- list()

  # Edge segments layer (only when edges exist)
  if (nrow(edge_df) > 0L) {
    has_neg <- any(edge_df$sign == "Negative")
    sign_domain <- if (has_neg) c("Positive", "Negative") else c("Positive")
    sign_range  <- if (has_neg) c(edge_pal$pos, edge_pal$neg) else c(edge_pal$pos)
    edge_leg <- if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = "Edge") else NULL

    edge_layer <- jaspGraphsNg::vl_chart(edge_df) |>
      jaspGraphsNg::vl_mark_rule(clip = TRUE, strokeCap = "round") |>
      jaspGraphsNg::vl_encode(
        x           = jaspGraphsNg::vl_q("x1", title = NULL, axis = NULL, scale = x_scale),
        y           = jaspGraphsNg::vl_q("y1", title = NULL, axis = NULL, scale = y_scale),
        x2          = jaspGraphsNg::vl_field("x2"),
        y2          = jaspGraphsNg::vl_field("y2"),
        stroke      = jaspGraphsNg::vl_n(
          "sign",
          title  = "Edge",
          scale  = jaspGraphsNg::vl_scale(domain = sign_domain, range = sign_range),
          legend = edge_leg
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
    layers[[length(layers) + 1L]] <- edge_layer

    # Optional edge weight labels
    if (isTRUE(opts$edge_labels)) {
      el_size <- round(max(7, min(16, 9 * as.numeric(opts$edge_label_size %||% 1))))
      el_layer <- jaspGraphsNg::vl_chart(edge_df) |>
        jaspGraphsNg::vl_mark_text(clip = TRUE, fontSize = el_size, baseline = "middle", align = "center", color = "#222222") |>
        jaspGraphsNg::vl_encode(
          x    = jaspGraphsNg::vl_q("xm", title = NULL, axis = NULL, scale = x_scale),
          y    = jaspGraphsNg::vl_q("ym", title = NULL, axis = NULL, scale = y_scale),
          text = jaspGraphsNg::vl_text("edge_label")
        )
      layers[[length(layers) + 1L]] <- el_layer
    }
  }

  # Nodes layer
  node_enc <- list(
    x       = jaspGraphsNg::vl_q("x", title = NULL, axis = NULL, scale = x_scale),
    y       = jaspGraphsNg::vl_q("y", title = NULL, axis = NULL, scale = y_scale),
    tooltip = list(
      jaspGraphsNg::vl_tooltip("full_name:N", title = "Variable")
    )
  )
  if (use_fill_scale) {
    fill_leg <- if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = fill_title) else NULL
    node_enc$fill <- jaspGraphsNg::vl_n(
      "node_group",
      title  = fill_title,
      scale  = jaspGraphsNg::vl_scale(domain = grp_domain, range = grp_range),
      legend = fill_leg
    )
    node_enc$tooltip[[length(node_enc$tooltip) + 1L]] <- jaspGraphsNg::vl_tooltip("node_group:N", title = fill_title)
  }
  if (use_mgm_shape) {
    shp_dom <- unique(node_df$var_type)
    shp_map <- c(Continuous = "circle", Categorical = "square", Count = "triangle-up")
    shp_leg <- if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = "Variable Type") else NULL
    node_enc$shape <- jaspGraphsNg::vl_n(
      "var_type",
      title  = "Variable Type",
      scale  = jaspGraphsNg::vl_scale(domain = shp_dom, range = unname(shp_map[shp_dom])),
      legend = shp_leg
    )
    node_enc$tooltip[[length(node_enc$tooltip) + 1L]] <- jaspGraphsNg::vl_tooltip("var_type:N", title = "Type")
  }

  node_mark_args <- list(
    filled      = TRUE,
    size        = node_area,
    stroke      = "#2B2B2B",
    strokeWidth = 1.4,
    clip        = TRUE
  )
  if (!use_fill_scale) {
    node_mark_args$fill <- "#F5F7FA"
  }

  node_layer <- jaspGraphsNg::vl_chart(node_df)
  node_layer <- do.call(jaspGraphsNg::vl_mark_point, c(list(node_layer), node_mark_args))
  node_layer <- do.call(jaspGraphsNg::vl_encode, c(list(node_layer), node_enc))
  layers[[length(layers) + 1L]] <- node_layer

  # Node labels layer (vl_text, NEVER vl_t)
  label_layer <- jaspGraphsNg::vl_chart(node_df) |>
    jaspGraphsNg::vl_mark_text(
      clip       = TRUE,
      baseline   = "middle",
      align      = "center",
      fontSize   = base_font,
      fontWeight = "bold",
      color      = "#111111"
    ) |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_q("x", title = NULL, axis = NULL, scale = x_scale),
      y    = jaspGraphsNg::vl_q("y", title = NULL, axis = NULL, scale = y_scale),
      text = jaspGraphsNg::vl_text("node_label")
    )
  layers[[length(layers) + 1L]] <- label_layer

  subtitle_parts <- character(0)
  if (!is.null(title_subtitle) && nzchar(title_subtitle)) {
    subtitle_parts <- c(subtitle_parts, title_subtitle)
  }
  if (isTRUE(opts$details)) {
    subtitle_parts <- c(subtitle_parts, sprintf(
      "Min: %.3g | Max: %.3g | Cut: %.3g",
      min_e, max_e, cut_v
    ))
  }

  base_size <- 380L
  spec <- do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_properties(
      width  = base_size,
      height = base_size,
      title  = if (length(subtitle_parts) > 0L) list(text = "", subtitle = paste(subtitle_parts, collapse = " — ")) else NULL
    )
  spec
}

# ── 2. Bayesian Edge Evidence Network Plot ────────────────────────────────────

.plot_evidence_network <- function(bf_mat,
                                   layout,
                                   display_labels,
                                   opts,
                                   show_legend = TRUE,
                                   node_groups = NULL) {
  bf <- as.matrix(bf_mat)
  n_nodes <- nrow(bf)
  coords <- .net_rescale_layout(layout)
  full_labels <- as.character(display_labels)
  abbr_labels <- .net_abbreviate(full_labels, opts$label_abbreviation, opts$label_abbreviation_length)
  in_legend <- identical(opts$variable_names_shown, "inLegend")
  node_text <- if (in_legend) as.character(seq_len(n_nodes)) else abbr_labels

  thresh <- as.numeric(opts$edge_inclusion_criteria %||% 10)
  if (!is.finite(thresh) || thresh < 1) thresh <- 10

  edge_rows <- list()
  k <- 0L
  for (i in seq_len(max(0L, n_nodes - 1L))) {
    for (j in seq.int(i + 1L, n_nodes)) {
      bval <- bf[i, j]
      cat_lbl <- if (!is.na(bval) && bval >= thresh) {
        "Evidence for inclusion"
      } else if (!is.na(bval) && bval <= 1 / thresh) {
        "Evidence for exclusion"
      } else {
        "Absence of evidence"
      }
      include_it <- (cat_lbl == "Evidence for inclusion" && isTRUE(opts$edge_inclusion)) ||
        (cat_lbl == "Evidence for exclusion" && isTRUE(opts$edge_exclusion)) ||
        (cat_lbl == "Absence of evidence" && isTRUE(opts$edge_absence))
      if (!include_it) next

      k <- k + 1L
      edge_pos <- as.numeric(opts$edge_label_position %||% 0.5)
      if (!is.finite(edge_pos) || edge_pos < 0 || edge_pos > 1) edge_pos <- 0.5
      edge_rows[[k]] <- list(
        from_label = full_labels[i],
        to_label   = full_labels[j],
        x1         = coords[i, 1L],
        y1         = coords[i, 2L],
        x2         = coords[j, 1L],
        y2         = coords[j, 2L],
        xm         = (1 - edge_pos) * coords[i, 1L] + edge_pos * coords[j, 1L],
        ym         = (1 - edge_pos) * coords[i, 2L] + edge_pos * coords[j, 2L],
        bf10       = if (is.finite(bval)) bval else NA_real_,
        bf_label   = if (is.na(bval)) "NA" else if (is.infinite(bval)) "Inf" else sprintf("%.2f", bval),
        category   = cat_lbl
      )
    }
  }

  edge_df <- if (k > 0L) {
    do.call(rbind, lapply(edge_rows, as.data.frame, stringsAsFactors = FALSE))
  } else {
    data.frame(
      from_label = character(0), to_label = character(0),
      x1 = numeric(0), y1 = numeric(0), x2 = numeric(0), y2 = numeric(0),
      xm = numeric(0), ym = numeric(0),
      bf10 = numeric(0), bf_label = character(0), category = character(0),
      stringsAsFactors = FALSE
    )
  }

  node_df <- data.frame(
    x          = coords[, 1L],
    y          = coords[, 2L],
    node_label = node_text,
    full_name  = full_labels,
    legend_key = paste0(seq_len(n_nodes), ": ", full_labels),
    stringsAsFactors = FALSE
  )

  has_groups <- !is.null(node_groups) && isTRUE(node_groups$has_groups)
  if (has_groups) {
    node_df$node_group <- node_groups$group_per_node
    grp_domain <- node_groups$group_levels
    grp_range  <- node_groups$group_colors
    fill_title <- "Group"
    use_fill_scale <- TRUE
  } else if (in_legend) {
    node_df$node_group <- node_df$legend_key
    grp_domain <- node_df$legend_key
    grp_range  <- rep("#F5F7FA", n_nodes)
    fill_title <- "Variables"
    use_fill_scale <- TRUE
  } else {
    use_fill_scale <- FALSE
  }

  x_scale <- jaspGraphsNg::vl_scale(domain = c(-1.32, 1.32), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = c(-1.32, 1.32), nice = FALSE)
  edge_size_mult <- max(0.2, as.numeric(opts$edge_size %||% 1))
  node_size_mult <- max(0.2, as.numeric(opts$node_size %||% 1))
  label_size_mult <- max(0.2, as.numeric(opts$label_size %||% 1))
  node_area <- round(max(260, min(2800, 900 * (node_size_mult^1.4) / max(1, sqrt(n_nodes / 5)))))
  base_font <- if (isTRUE(opts$label_scale)) {
    round(max(8, min(16, 11 * label_size_mult * sqrt(node_area / 900))))
  } else {
    round(max(8, min(18, 11 * label_size_mult)))
  }

  ev_domain <- c("Evidence for inclusion", "Evidence for exclusion", "Absence of evidence")
  ev_range  <- c("#36648B", "#EEB004", "#BFBFBF")

  layers <- list()
  if (nrow(edge_df) > 0L) {
    ev_leg <- if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = "Evidence") else NULL
    edge_layer <- jaspGraphsNg::vl_chart(edge_df) |>
      jaspGraphsNg::vl_mark_rule(clip = TRUE, strokeWidth = 2.4 * edge_size_mult, strokeCap = "round") |>
      jaspGraphsNg::vl_encode(
        x      = jaspGraphsNg::vl_q("x1", title = NULL, axis = NULL, scale = x_scale),
        y      = jaspGraphsNg::vl_q("y1", title = NULL, axis = NULL, scale = y_scale),
        x2     = jaspGraphsNg::vl_field("x2"),
        y2     = jaspGraphsNg::vl_field("y2"),
        stroke = jaspGraphsNg::vl_n(
          "category",
          title  = "Evidence",
          scale  = jaspGraphsNg::vl_scale(domain = ev_domain, range = ev_range),
          legend = ev_leg
        ),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("from_label:N", title = "From"),
          jaspGraphsNg::vl_tooltip("to_label:N",   title = "To"),
          jaspGraphsNg::vl_tooltip("bf_label:N",   title = "BF10"),
          jaspGraphsNg::vl_tooltip("category:N",   title = "Category")
        )
      )
    layers[[length(layers) + 1L]] <- edge_layer

    if (isTRUE(opts$edge_labels)) {
      el_size <- round(max(7, min(16, 9 * as.numeric(opts$edge_label_size %||% 1))))
      el_layer <- jaspGraphsNg::vl_chart(edge_df) |>
        jaspGraphsNg::vl_mark_text(clip = TRUE, fontSize = el_size, baseline = "middle", align = "center", color = "#222222") |>
        jaspGraphsNg::vl_encode(
          x    = jaspGraphsNg::vl_q("xm", title = NULL, axis = NULL, scale = x_scale),
          y    = jaspGraphsNg::vl_q("ym", title = NULL, axis = NULL, scale = y_scale),
          text = jaspGraphsNg::vl_text("bf_label")
        )
      layers[[length(layers) + 1L]] <- el_layer
    }
  }

  node_enc <- list(
    x       = jaspGraphsNg::vl_q("x", title = NULL, axis = NULL, scale = x_scale),
    y       = jaspGraphsNg::vl_q("y", title = NULL, axis = NULL, scale = y_scale),
    tooltip = list(jaspGraphsNg::vl_tooltip("full_name:N", title = "Variable"))
  )
  if (use_fill_scale) {
    fill_leg <- if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = fill_title) else NULL
    node_enc$fill <- jaspGraphsNg::vl_n(
      "node_group",
      title  = fill_title,
      scale  = jaspGraphsNg::vl_scale(domain = grp_domain, range = grp_range),
      legend = fill_leg
    )
  }
  node_mark_args <- list(filled = TRUE, size = node_area, stroke = "#2B2B2B", strokeWidth = 1.4, clip = TRUE)
  if (!use_fill_scale) node_mark_args$fill <- "#F5F7FA"

  node_layer <- jaspGraphsNg::vl_chart(node_df)
  node_layer <- do.call(jaspGraphsNg::vl_mark_point, c(list(node_layer), node_mark_args))
  node_layer <- do.call(jaspGraphsNg::vl_encode, c(list(node_layer), node_enc))
  layers[[length(layers) + 1L]] <- node_layer

  label_layer <- jaspGraphsNg::vl_chart(node_df) |>
    jaspGraphsNg::vl_mark_text(clip = TRUE, baseline = "middle", align = "center", fontSize = base_font, fontWeight = "bold", color = "#111111") |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_q("x", title = NULL, axis = NULL, scale = x_scale),
      y    = jaspGraphsNg::vl_q("y", title = NULL, axis = NULL, scale = y_scale),
      text = jaspGraphsNg::vl_text("node_label")
    )
  layers[[length(layers) + 1L]] <- label_layer

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_properties(width = 380L, height = 380L)
}

# ── 3. Multi-panel Centrality / Clustering Plot ───────────────────────────────

.plot_centrality_or_clustering <- function(long_df,
                                           measures,
                                           opts,
                                           group_title = NULL,
                                           has_ci      = FALSE) {
  df <- long_df
  df$node <- .net_abbreviate(as.character(df$node), opts$label_abbreviation, opts$label_abbreviation_length)

  # Preserve mixed-sort variable order matching Classic qgraph::centralityPlot
  node_order <- unique(gtools::mixedsort(as.character(df$node)))
  in_legend <- identical(opts$variable_names_shown, "inLegend")
  if (in_legend) {
    idx_map <- match(df$node, node_order)
    df$node <- as.character(idx_map)
    node_order <- as.character(seq_along(node_order))
  }
  df$node_idx <- match(df$node, node_order)

  is_grouped <- "group" %in% names(df) && length(unique(stats::na.omit(df$group))) > 1L
  show_leg <- is_grouped && !identical(opts$legend, "hide")
  grp_title <- if (!is.null(group_title) && nzchar(group_title)) group_title else "Network"

  if (is_grouped) {
    grp_levels <- unique(as.character(df$group))
    grp_pal <- jaspGraphsNg::jg_resolve_discrete_palette("colorblind", length(grp_levels))
    col_enc <- jaspGraphsNg::vl_n(
      "group",
      title  = grp_title,
      scale  = jaspGraphsNg::vl_scale(domain = grp_levels, range = grp_pal),
      legend = if (show_leg) jaspGraphsNg::vl_legend(title = grp_title) else NULL
    )
  }

  panel_w <- max(130L, min(220L, as.integer(round(560 / max(1L, length(measures))))))
  panel_h <- max(220L, min(520L, as.integer(30L * length(node_order) + 60L)))

  panels <- lapply(seq_along(measures), function(mi) {
    m <- measures[mi]
    sub <- df[df$measure == m, , drop = FALSE]
    sub <- sub[order(sub$node_idx), , drop = FALSE]
    y_axis <- if (mi == 1L) jaspGraphsNg::vl_axis(title = NULL) else jaspGraphsNg::vl_axis(title = NULL, labels = FALSE, ticks = FALSE)

    sub_layers <- list()

    # Optional 95% HDI errorbar layer (Bayesian centrality with credibilityInterval)
    if (isTRUE(has_ci) && all(c("lower", "upper") %in% names(sub))) {
      eb_enc <- list(
        x  = jaspGraphsNg::vl_q("lower", title = NULL),
        x2 = jaspGraphsNg::vl_field("upper"),
        y  = jaspGraphsNg::vl_n("node", title = NULL, sort = node_order, axis = y_axis)
      )
      if (is_grouped) eb_enc$color <- col_enc
      eb_layer <- jaspGraphsNg::vl_chart() |>
        jaspGraphsNg::vl_mark_rule(clip = TRUE, strokeWidth = 1.6, opacity = 0.75)
      eb_layer <- do.call(jaspGraphsNg::vl_encode, c(list(eb_layer), eb_enc))
      sub_layers[[length(sub_layers) + 1L]] <- eb_layer
    }

    line_enc <- list(
      x     = jaspGraphsNg::vl_q("value", title = NULL),
      y     = jaspGraphsNg::vl_n("node", title = NULL, sort = node_order, axis = y_axis),
      order = jaspGraphsNg::vl_q("node_idx")
    )
    if (is_grouped) line_enc$color <- col_enc

    line_layer <- jaspGraphsNg::vl_chart() |>
      jaspGraphsNg::vl_mark_line(clip = TRUE, strokeWidth = 1.6)
    line_layer <- do.call(jaspGraphsNg::vl_encode, c(list(line_layer), line_enc))
    sub_layers[[length(sub_layers) + 1L]] <- line_layer

    pt_tooltips <- list(
      jaspGraphsNg::vl_tooltip("node:N",  title = "Variable"),
      jaspGraphsNg::vl_tooltip("value:Q", title = m, format = ".3f")
    )
    if (isTRUE(has_ci) && all(c("lower", "upper") %in% names(sub))) {
      pt_tooltips[[length(pt_tooltips) + 1L]] <- jaspGraphsNg::vl_tooltip("lower:Q", title = "95% HDI Lower", format = ".3f")
      pt_tooltips[[length(pt_tooltips) + 1L]] <- jaspGraphsNg::vl_tooltip("upper:Q", title = "95% HDI Upper", format = ".3f")
    }
    if (is_grouped) {
      pt_tooltips[[length(pt_tooltips) + 1L]] <- jaspGraphsNg::vl_tooltip("group:N", title = grp_title)
    }

    pt_enc <- list(
      x       = jaspGraphsNg::vl_q("value", title = NULL),
      y       = jaspGraphsNg::vl_n("node", title = NULL, sort = node_order, axis = y_axis),
      tooltip = pt_tooltips
    )
    if (is_grouped) pt_enc$color <- col_enc

    pt_layer <- jaspGraphsNg::vl_chart() |>
      jaspGraphsNg::vl_mark_point(filled = TRUE, size = 55, clip = TRUE)
    pt_layer <- do.call(jaspGraphsNg::vl_encode, c(list(pt_layer), pt_enc))
    sub_layers[[length(sub_layers) + 1L]] <- pt_layer

    do.call(jaspGraphsNg::vl_layer, c(sub_layers, list(data = sub))) |>
      jaspGraphsNg::vl_properties(width = panel_w, height = panel_h, title = m)
  })

  if (length(panels) == 1L) {
    return(panels[[1L]])
  }

  spec <- do.call(jaspGraphsNg::vl_hconcat, panels)
  if (is_grouped) {
    spec <- spec |>
      jaspGraphsNg::vl_resolve_scale(color = "shared") |>
      jaspGraphsNg::vl_resolve_legend(color = "shared")
  }
  spec
}

# ── 4. Bootstrap Edge Accuracy CI Plot (nonparametric/parametric/jackknife) ───

.plot_bootstrap_edge_accuracy <- function(sum_df) {
  df <- sum_df
  df <- df[order(df$sample, decreasing = TRUE), , drop = FALSE]
  edge_order <- df$edge_label
  df$edge_idx <- seq_len(nrow(df))

  # Long frame for Sample vs Bootstrap mean series (so a clear legend is emitted)
  series_df <- rbind(
    data.frame(
      edge_label = df$edge_label,
      edge_idx   = df$edge_idx,
      value      = df$sample,
      series     = "Sample",
      ci_lower   = df$ci_lower,
      ci_upper   = df$ci_upper,
      stringsAsFactors = FALSE
    ),
    data.frame(
      edge_label = df$edge_label,
      edge_idx   = df$edge_idx,
      value      = df$boot_mean,
      series     = "Bootstrap mean",
      ci_lower   = df$ci_lower,
      ci_upper   = df$ci_upper,
      stringsAsFactors = FALSE
    )
  )

  col_enc <- jaspGraphsNg::vl_n(
    "series",
    title  = "Estimate",
    scale  = jaspGraphsNg::vl_scale(
      domain = c("Sample", "Bootstrap mean"),
      range  = c("#B2182B", "#222222")
    ),
    legend = jaspGraphsNg::vl_legend(title = "Estimate")
  )

  ci_layer <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_rule(clip = TRUE, strokeWidth = 2.6, opacity = 0.45, color = "#7F7F7F") |>
    jaspGraphsNg::vl_encode(
      x  = jaspGraphsNg::vl_q("ci_lower", title = "Edge weight"),
      x2 = jaspGraphsNg::vl_field("ci_upper"),
      y  = jaspGraphsNg::vl_n("edge_label", title = NULL, sort = edge_order)
    )

  line_layer <- jaspGraphsNg::vl_chart(series_df) |>
    jaspGraphsNg::vl_mark_line(clip = TRUE, strokeWidth = 1.5) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("value", title = "Edge weight"),
      y     = jaspGraphsNg::vl_n("edge_label", title = NULL, sort = edge_order),
      order = jaspGraphsNg::vl_q("edge_idx"),
      color = col_enc
    )

  pt_layer <- jaspGraphsNg::vl_chart(series_df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 45, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("value", title = "Edge weight"),
      y       = jaspGraphsNg::vl_n("edge_label", title = NULL, sort = edge_order),
      color   = col_enc,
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

# ── 5. Bootstrap Stability Plot (case / person / node dropping, CS-coeff) ─────

.plot_bootstrap_stability <- function(stab_df, x_title = "Sampled cases (%)", subtitle_text = NULL) {
  df <- stab_df[order(stab_df$statistic, -stab_df$pct), , drop = FALSE]
  stats_dom <- unique(as.character(df$statistic))
  pal <- jaspGraphsNg::jg_resolve_discrete_palette("colorblind", length(stats_dom))

  col_enc <- jaspGraphsNg::vl_n(
    "statistic",
    title  = "Measure",
    scale  = jaspGraphsNg::vl_scale(domain = stats_dom, range = pal),
    legend = jaspGraphsNg::vl_legend(title = "Measure")
  )

  x_enc <- jaspGraphsNg::vl_q("pct", title = x_title, scale = jaspGraphsNg::vl_scale(reverse = TRUE))
  y_min <- min(c(0, df$ci_lower, df$mean_cor), na.rm = TRUE)
  y_dom <- c(max(-1.0, floor(y_min * 10) / 10), 1.0)
  y_scale <- jaspGraphsNg::vl_scale(domain = y_dom)

  ribbon_layer <- jaspGraphsNg::vl_chart() |>
    jaspGraphsNg::vl_mark_area(opacity = 0.2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = x_enc,
      y     = jaspGraphsNg::vl_q("ci_lower", title = "Average correlation with original sample", scale = y_scale),
      y2    = jaspGraphsNg::vl_field("ci_upper"),
      color = col_enc
    )

  line_layer <- jaspGraphsNg::vl_chart() |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = x_enc,
      y     = jaspGraphsNg::vl_q("mean_cor", title = "Average correlation with original sample", scale = y_scale),
      color = col_enc
    )

  pt_layer <- jaspGraphsNg::vl_chart() |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 48, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = x_enc,
      y       = jaspGraphsNg::vl_q("mean_cor", title = "Average correlation with original sample", scale = y_scale),
      color   = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("statistic:N", title = "Measure"),
        jaspGraphsNg::vl_tooltip("pct:Q",       title = "Sampled %", format = ".1f"),
        jaspGraphsNg::vl_tooltip("mean_cor:Q",  title = "Mean r", format = ".3f"),
        jaspGraphsNg::vl_tooltip("ci_lower:Q",  title = "2.5% Quantile", format = ".3f"),
        jaspGraphsNg::vl_tooltip("ci_upper:Q",  title = "97.5% Quantile", format = ".3f")
      )
    )

  jaspGraphsNg::vl_layer(ribbon_layer, line_layer, pt_layer, data = df) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(
      width  = 480L,
      height = 320L,
      title  = if (!is.null(subtitle_text) && nzchar(subtitle_text)) list(text = "", subtitle = subtitle_text) else NULL
    )
}

# ── 6. Bootstrap Difference Test Heatmap (nonparametric/parametric/jackknife) ─

.plot_bootstrap_difference <- function(diff_panels) {
  status_dom <- c("Significant (p < .05)", "Not significant", "Sample value")
  status_rng <- c("#222222", "#D9D9D9", "#FFFFFF")

  fill_enc <- jaspGraphsNg::vl_n(
    "status",
    title  = "Difference Test",
    scale  = jaspGraphsNg::vl_scale(domain = status_dom, range = status_rng),
    legend = jaspGraphsNg::vl_legend(title = "Difference Test")
  )

  panel_specs <- lapply(names(diff_panels), function(m_title) {
    df <- diff_panels[[m_title]]
    ord <- unique(as.character(df$id1))
    sz <- max(160L, min(260L, as.integer(34L * length(ord) + 40L)))

    rect_layer <- jaspGraphsNg::vl_chart() |>
      jaspGraphsNg::vl_mark_rect(clip = TRUE, stroke = "#FFFFFF", strokeWidth = 1) |>
      jaspGraphsNg::vl_encode(
        x       = jaspGraphsNg::vl_n("id1", title = NULL, sort = ord),
        y       = jaspGraphsNg::vl_n("id2", title = NULL, sort = rev(ord)),
        fill    = fill_enc,
        tooltip = list(
          jaspGraphsNg::vl_tooltip("id1:N",    title = "Node 1"),
          jaspGraphsNg::vl_tooltip("id2:N",    title = "Node 2"),
          jaspGraphsNg::vl_tooltip("status:N", title = "Result"),
          jaspGraphsNg::vl_tooltip("detail:N", title = "Info")
        )
      )

    diag_df <- df[nzchar(df$diag_label), , drop = FALSE]
    if (nrow(diag_df) > 0L) {
      txt_layer <- jaspGraphsNg::vl_chart(diag_df) |>
        jaspGraphsNg::vl_mark_text(clip = TRUE, fontSize = 10, color = "#111111", baseline = "middle", align = "center") |>
        jaspGraphsNg::vl_encode(
          x    = jaspGraphsNg::vl_n("id1", title = NULL, sort = ord),
          y    = jaspGraphsNg::vl_n("id2", title = NULL, sort = rev(ord)),
          text = jaspGraphsNg::vl_text("diag_label")
        )
      jaspGraphsNg::vl_layer(rect_layer, txt_layer, data = df) |>
        jaspGraphsNg::vl_properties(width = sz, height = sz, title = m_title)
    } else {
      jaspGraphsNg::vl_layer(rect_layer, data = df) |>
        jaspGraphsNg::vl_properties(width = sz, height = sz, title = m_title)
    }
  })

  if (length(panel_specs) == 1L) return(panel_specs[[1L]])
  do.call(jaspGraphsNg::vl_hconcat, panel_specs) |>
    jaspGraphsNg::vl_resolve_scale(fill = "shared") |>
    jaspGraphsNg::vl_resolve_legend(fill = "shared")
}

# ── 7. Bayesian Parameter HDI Plot ────────────────────────────────────────────

.plot_parameter_hdi <- function(post_df, coverage = 0.95) {
  df <- post_df[order(post_df$mean, decreasing = TRUE), , drop = FALSE]
  edge_order <- as.character(df$edge)
  cov_pct <- round(coverage * 100)
  x_title <- sprintf("%d%% HDI of Partial Association", cov_pct)

  zero_layer <- jaspGraphsNg::vl_chart(data.frame(z = 0)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#888888", clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("z", title = x_title))

  ci_layer <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_rule(clip = TRUE, strokeWidth = 2.0, color = "#2C3E50") |>
    jaspGraphsNg::vl_encode(
      x  = jaspGraphsNg::vl_q("lower", title = x_title),
      x2 = jaspGraphsNg::vl_field("upper"),
      y  = jaspGraphsNg::vl_n("edge", title = NULL, sort = edge_order)
    )

  pt_layer <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 55, color = "#1F77B4", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("mean", title = x_title),
      y       = jaspGraphsNg::vl_n("edge", title = NULL, sort = edge_order),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("edge:N",  title = "Relation"),
        jaspGraphsNg::vl_tooltip("mean:Q",  title = "Posterior Mean", format = ".3f"),
        jaspGraphsNg::vl_tooltip("lower:Q", title = "HDI Lower", format = ".3f"),
        jaspGraphsNg::vl_tooltip("upper:Q", title = "HDI Upper", format = ".3f"),
        jaspGraphsNg::vl_tooltip("medianProbabilityEstimate:Q", title = "MPM Estimate", format = ".3f")
      )
    )

  h <- max(260L, min(680L, as.integer(26L * nrow(df) + 70L)))
  jaspGraphsNg::vl_layer(zero_layer, ci_layer, pt_layer) |>
    jaspGraphsNg::vl_properties(width = 460L, height = h)
}

# ── 8. Bayesian Posterior Structure Probability Plot ──────────────────────────

.plot_posterior_structure <- function(graph_weights) {
  w <- as.numeric(graph_weights)
  w <- w[is.finite(w) & w >= 0]
  total <- sum(w)
  probs <- if (total > 0) sort(w / total, decreasing = TRUE) else numeric(0)
  df <- data.frame(
    structure_index = seq_along(probs),
    probability     = probs,
    stringsAsFactors = FALSE
  )

  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 55, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("structure_index", title = "Structure Index"),
      y       = jaspGraphsNg::vl_q("probability", title = "Posterior Structure Probability", scale = jaspGraphsNg::vl_scale(domain = c(0, max(1e-6, max(probs) * 1.08)))),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("structure_index:Q", title = "Structure Index", format = "d"),
        jaspGraphsNg::vl_tooltip("probability:Q",     title = "Posterior Probability", format = ".4f")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 440L, height = 300L)
}

# ── 9. Bayesian Posterior Complexity Probability Plot ─────────────────────────

.plot_posterior_complexity <- function(sample_graphs, graph_weights) {
  sg <- as.character(sample_graphs)
  gw <- as.numeric(graph_weights)
  complexities <- vapply(sg, function(s) {
    sum(strsplit(s, "", fixed = TRUE)[[1L]] == "1")
  }, integer(1L))
  agg <- stats::aggregate(gw, by = list(complexity = complexities), FUN = sum)
  total <- sum(agg$x)
  df <- data.frame(
    complexity  = as.integer(agg$complexity),
    probability = if (total > 0) agg$x / total else rep(0, nrow(agg)),
    stringsAsFactors = FALSE
  )
  df <- df[order(df$complexity), , drop = FALSE]

  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 60, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("complexity", title = "Number of edges", axis = jaspGraphsNg::vl_axis(tickMinStep = 1)),
      y       = jaspGraphsNg::vl_q("probability", title = "Posterior Probability", scale = jaspGraphsNg::vl_scale(domain = c(0, max(1e-6, max(df$probability) * 1.08)))),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("complexity:Q",  title = "Number of edges", format = "d"),
        jaspGraphsNg::vl_tooltip("probability:Q", title = "Posterior Probability", format = ".4f")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 440L, height = 300L)
}

# ── 10. Bayesian SBM Co-clustering Matrix Heatmap ─────────────────────────────

.plot_coclustering_heatmap <- function(coclust_mat, display_labels) {
  m <- as.matrix(coclust_mat)
  labs <- as.character(display_labels)
  n <- length(labs)
  grid <- expand.grid(row_i = seq_len(n), col_i = seq_len(n))
  df <- data.frame(
    var1  = labs[grid$row_i],
    var2  = labs[grid$col_i],
    value = as.numeric(m[cbind(grid$row_i, grid$col_i)]),
    label = sprintf("%.2f", as.numeric(m[cbind(grid$row_i, grid$col_i)])),
    stringsAsFactors = FALSE
  )

  rect_layer <- jaspGraphsNg::vl_chart() |>
    jaspGraphsNg::vl_mark_rect(clip = TRUE, stroke = "#FFFFFF", strokeWidth = 1) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_n("var1", title = NULL, sort = labs, axis = jaspGraphsNg::vl_axis(labelAngle = -45)),
      y       = jaspGraphsNg::vl_n("var2", title = NULL, sort = labs),
      fill    = jaspGraphsNg::vl_q(
        "value",
        title  = "Probability",
        scale  = jaspGraphsNg::vl_scale(domain = c(0, 1), range = c("#FFFFFF", "#36648B")),
        legend = jaspGraphsNg::vl_legend(title = "Probability")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("var1:N",  title = "Variable 1"),
        jaspGraphsNg::vl_tooltip("var2:N",  title = "Variable 2"),
        jaspGraphsNg::vl_tooltip("value:Q", title = "Co-clustering Probability", format = ".3f")
      )
    )

  sz <- max(240L, min(460L, as.integer(45L * n + 60L)))
  jaspGraphsNg::vl_layer(rect_layer, data = df) |>
    jaspGraphsNg::vl_properties(width = sz, height = sz)
}

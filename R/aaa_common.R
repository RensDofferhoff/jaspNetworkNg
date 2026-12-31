# Shared infrastructure helpers for jaspNetworkNg (Classical & Bayesian Network Analysis).
# Built on jaspNg, jaspStatsNg, jaspBayesNg, and jaspGraphsNg with sandbox-safe guards.

`%||%` <- function(a, b) if (!is.null(a)) a else b

# ── Shared QML row-component & graphical option schemas ───────────────────────

ManualColorGroupSchema <- jaspNg::jasp_options(
  name  = jaspNg::opt_string(default = ""),
  color = jaspNg::opt_enum(
    c("red", "blue", "yellow", "green", "purple", "orange"),
    default = "red"
  )
)

ColorGroupVarSchema <- jaspNg::jasp_options(
  variable = jaspNg::opt_string(default = ""),
  group    = jaspNg::opt_string(default = "")
)

.net_common_graphical_options <- function() {
  list(
    manual_color_groups         = jaspNg::opt_list(default = list(), item_schema = ManualColorGroupSchema),
    color_group_variables       = jaspNg::opt_list(default = list(), item_schema = ColorGroupVarSchema),
    manual_color                = jaspNg::opt_bool(default = FALSE),
    node_palette                = jaspNg::opt_enum(
      c("rainbow", "colorblind", "pastel", "gray", "R", "ggplot2"),
      default = "colorblind"
    ),
    node_size                   = jaspNg::opt_number(default = 1.0, min = 0.01, max = 10),
    edge_size                   = jaspNg::opt_number(default = 1.0, min = 0.01),
    cut                         = jaspNg::opt_number(default = 0.0, min = 0, max = 10),
    details                     = jaspNg::opt_bool(default = FALSE),
    edge_labels                 = jaspNg::opt_bool(default = FALSE),
    edge_label_size             = jaspNg::opt_number(default = 1.0, min = 0, max = 10),
    edge_label_position         = jaspNg::opt_number(default = 0.5, min = 0, max = 1),
    edge_palette                = jaspNg::opt_enum(
      c("classic", "colorblind", "gray", "hollywood", "borkulo", "teamFortress", "reddit", "fried",
        "Hollywood", "Borkulo", "TeamFortress", "Reddit", "Fried"),
      default = "colorblind"
    ),
    label_size                  = jaspNg::opt_number(default = 1.0, min = 0.01, max = 10),
    label_scale                 = jaspNg::opt_bool(default = TRUE),
    label_abbreviation          = jaspNg::opt_bool(default = FALSE),
    label_abbreviation_length   = jaspNg::opt_int(default = 4L, min = 1L),
    variable_names_shown        = jaspNg::opt_enum(c("inNodes", "inLegend"), default = "inNodes"),
    legend                      = jaspNg::opt_enum(c("hide", "allPlots", "specificPlot"), default = "allPlots"),
    legend_specific_plot_number = jaspNg::opt_int(default = 1L),
    legend_to_plot_ratio        = jaspNg::opt_number(default = 0.4, min = 0.001, max = 4),
    layout_spring_repulsion     = jaspNg::opt_number(default = 1.0, min = 0.01, max = 10),
    set_seed                    = jaspNg::opt_bool(default = FALSE),
    seed                        = jaspNg::opt_int(default = 1L)
  )
}

# ── Display-name decoding, sorting, IDs & abbreviation helpers ────────────────

.net_display_names <- function(cols, data = NULL) {
  if (is.null(cols) || length(cols) == 0L) return(character(0))
  has_dn <- !is.null(data) && is.function(data[["display_name"]])
  vapply(as.character(cols), function(col) {
    if (has_dn) {
      dn <- tryCatch(data$display_name(col), error = function(e) NULL)
      if (!is.null(dn) && length(dn) == 1L && !is.na(dn) && nzchar(dn)) return(as.character(dn))
    }
    jaspNg::jasp_decode(col)
  }, character(1L), USE.NAMES = FALSE)
}

.net_abbreviate <- function(labels, do_abbreviate = FALSE, min_length = 4L) {
  labels <- as.character(labels)
  if (!isTRUE(do_abbreviate) || length(labels) == 0L) return(labels)
  ml <- suppressWarnings(as.integer(min_length))
  if (is.na(ml) || ml < 1L) ml <- 4L
  unname(base::abbreviate(labels, minlength = ml))
}

.net_firstup <- function(x) {
  x <- as.character(x)
  ok <- !is.na(x) & nzchar(x)
  substr(x[ok], 1L, 1L) <- toupper(substr(x[ok], 1L, 1L))
  x
}

.net_natural_sort <- function(x) {
  x <- as.character(x)
  if (length(x) <= 1L) return(x)
  key <- x
  m <- gregexpr("[0-9]+", key, perl = TRUE)
  regmatches(key, m) <- lapply(regmatches(key, m), function(nums) {
    if (length(nums) == 0L) nums else paste0(strrep("0", pmax(0L, 20L - nchar(nums))), nums)
  })
  x[order(tolower(key), x)]
}

.net_node_id <- function(prefix, idx, label, n_total) {
  if (n_total <= 1L) prefix else jaspNg::jasp_safe_slug_id(prefix, label, idx)
}

# ── Scale-invariant z-scoring & upper-triangle helpers ────────────────────────

.net_zscore <- function(v, fill_nonfinite = NULL) {
  v <- as.numeric(v)
  valid <- is.finite(v)
  out <- if (is.null(fill_nonfinite)) v else rep(as.numeric(fill_nonfinite)[1L], length(v))
  if (any(valid)) {
    ms <- jaspStatsNg::js_safe_mean_and_std(v[valid])
    centered <- v[valid] - ms$mean
    out[valid] <- if (is.finite(ms$sd) && ms$sd > 0) centered / ms$sd else centered
  }
  out
}

.net_upper_tri_index <- function(p) {
  idx <- which(upper.tri(matrix(0L, p, p), diag = FALSE), arr.ind = TRUE)
  idx[order(idx[, 1L], idx[, 2L]), , drop = FALSE]
}

.net_vec_to_symmat <- function(vec, p, labels = NULL) {
  m <- matrix(0, nrow = p, ncol = p)
  m[.net_upper_tri_index(p)] <- as.numeric(vec)
  m <- m + t(m)
  if (!is.null(labels) && length(labels) == p) dimnames(m) <- list(labels, labels)
  m
}

# ── Palettes (qgraph edge themes + jaspGraphsNg discrete palettes) ────────────

.net_edge_palette_colors <- function(edge_palette) {
  key <- tolower(trimws(as.character(edge_palette %||% "colorblind")[1L]))
  switch(
    key,
    "classic"      = list(pos = "#009900", neg = "#BF0000"),
    "colorblind"   = list(pos = "#0000D5", neg = "#BF0000"),
    "gray"         = list(pos = "#1A1A1A", neg = "#8D8D8D"),
    "hollywood"    = list(pos = "#005AFF", neg = "#FF9900"),
    "borkulo"      = list(pos = "#00008B", neg = "#FF4D4D"),
    "teamfortress" = list(pos = "#5885A2", neg = "#B8383B"),
    "reddit"       = list(pos = "#6A5ACD", neg = "#FF5722"),
    "fried"        = list(pos = "#000000", neg = "#6E6E6E"),
    list(pos = "#0000D5", neg = "#BF0000")
  )
}

.net_node_palette_colors <- function(palette_name, n) {
  key <- tolower(trimws(as.character(palette_name %||% "colorblind")[1L]))
  switch(
    key,
    "pastel"  = jaspGraphsNg::jg_resolve_discrete_palette(NULL, n, custom_colors = c(
      "#FBB4AE", "#B3CDE3", "#CCEBC5", "#DECBE4", "#FED9A6", "#FFFFCC", "#E5D8BD", "#FDDAEC"
    )),
    "r"       = jaspGraphsNg::jg_resolve_discrete_palette(NULL, n, custom_colors = c(
      "#DF536B", "#61D04F", "#2297E6", "#28E2E5", "#CD0BBC", "#F5C710", "#9E9E9E", "#000000"
    )),
    "rainbow" = jaspGraphsNg::jg_resolve_discrete_palette("colors_discrete_rainbow", n),
    jaspGraphsNg::jg_resolve_discrete_palette(key, n)
  )
}

# ── Node color groups & legend placement ──────────────────────────────────────

.net_resolve_node_groups <- function(var_tokens, opts) {
  empty <- list(has_groups = FALSE, group_per_node = NULL, group_levels = NULL, group_colors = NULL)
  cg_vars <- opts$color_group_variables
  if (is.null(cg_vars) || length(cg_vars) <= 1L) return(empty)

  get_f <- function(rows, key) {
    vapply(rows, function(r) if (is.list(r) && !is.null(r[[key]])) as.character(r[[key]])[1L] else "", character(1L))
  }
  assigned_vars   <- get_f(cg_vars, "variable")
  assigned_groups <- get_f(cg_vars, "group")

  ord <- match(var_tokens, assigned_vars)
  if (all(is.na(ord))) {
    ord <- match(jaspNg::jasp_decode(var_tokens), jaspNg::jasp_decode(assigned_vars))
  }
  matched_groups <- ifelse(is.na(ord), "", assigned_groups[ord])
  uniq_groups <- unique(matched_groups[nzchar(matched_groups)])
  if (length(uniq_groups) <= 1L) return(empty)

  mg_rows <- opts$manual_color_groups
  group_names  <- if (!is.null(mg_rows) && length(mg_rows) > 0L) get_f(mg_rows, "name")  else character(0)
  group_colors <- if (!is.null(mg_rows) && length(mg_rows) > 0L) get_f(mg_rows, "color") else character(0)
  keep_idx <- which(group_names %in% uniq_groups)

  if (length(keep_idx) > 0L) {
    extra_levels <- setdiff(uniq_groups, group_names[keep_idx])
    ordered_levels <- c(group_names[keep_idx], extra_levels)
    cols <- if (isTRUE(opts$manual_color)) {
      raw_cols <- c(group_colors[keep_idx], rep("blue", length(extra_levels)))
      vapply(raw_cols, jaspGraphsNg::jg_sanitize_css_color, character(1L), fallback = "#4C78A8", USE.NAMES = FALSE)
    } else {
      .net_node_palette_colors(opts$node_palette, length(ordered_levels))
    }
  } else {
    ordered_levels <- uniq_groups
    cols <- .net_node_palette_colors(opts$node_palette, length(ordered_levels))
  }

  if (any(!nzchar(matched_groups))) {
    matched_groups[!nzchar(matched_groups)] <- "Unassigned"
    ordered_levels <- c(ordered_levels, "Unassigned")
    cols <- c(cols, "#CCCCCC")
  }

  list(has_groups = TRUE, group_per_node = matched_groups, group_levels = ordered_levels, group_colors = cols)
}

.net_legend_flags <- function(n_graphs, legend_mode, specific_num, has_legend_content = TRUE) {
  flags <- rep(FALSE, n_graphs)
  if (!isTRUE(has_legend_content) || n_graphs == 0L) return(flags)
  mode <- as.character(legend_mode %||% "allPlots")[1L]
  if (identical(mode, "allPlots")) return(rep(TRUE, n_graphs))
  if (identical(mode, "specificPlot")) {
    idx <- suppressWarnings(as.integer(specific_num %||% 1L))
    if (is.na(idx) || idx < 1L) idx <- 1L
    flags[min(idx, n_graphs)] <- TRUE
  }
  flags
}

# ── Layout computation (spring / circle / user-supplied data) ─────────────────

.net_find_layout_coords <- function(variables, variable_match, data = NULL) {
  raw_vec <- as.character(variable_match)
  raw_vec <- raw_vec[!is.na(raw_vec) & nzchar(trimws(raw_vec))]
  if (length(raw_vec) == 0L) return(list(fatal = TRUE))

  matches <- strsplit(raw_vec, "=\\s*(?=[^=]+$)", perl = TRUE)
  matches <- matches[lengths(matches) == 2L]
  if (length(matches) == 0L) return(list(fatal = TRUE))

  mat <- do.call(rbind, matches)
  lhs <- trimws(mat[, 1L])
  rhs <- trimws(mat[, 2L])
  disp_vars <- .net_display_names(variables, data = data)

  matched_var <- ifelse(
    lhs %in% variables, lhs,
    ifelse(lhs %in% disp_vars, variables[match(lhs, disp_vars)], NA_character_)
  )
  keep <- !is.na(matched_var)
  matched_var <- matched_var[keep]
  values <- suppressWarnings(as.numeric(gsub(",", ".", rhs[keep], fixed = TRUE)))

  list(
    fatal       = !any(!is.na(values)),
    matched_var = matched_var,
    values      = values,
    unmatched   = variables[!(variables %in% matched_var)]
  )
}

.net_sanitize_layout_data <- function(variables, layout_x_data, layout_y_data, name_x, name_y, data = NULL) {
  cx <- .net_find_layout_coords(variables, layout_x_data, data = data)
  cy <- .net_find_layout_coords(variables, layout_y_data, data = data)
  disp_nx <- .net_display_names(name_x, data = data)[1L]
  disp_ny <- .net_display_names(name_y, data = data)[1L]
  def_msg <- "Supplied data for layout was not understood and instead a circle layout was used."

  if (isTRUE(cx$fatal) || isTRUE(cy$fatal)) {
    which_txt <- if (isTRUE(cx$fatal) && isTRUE(cy$fatal)) {
      sprintf("%s AND %s", disp_nx, disp_ny)
    } else if (isTRUE(cx$fatal)) {
      disp_nx
    } else {
      disp_ny
    }
    msg <- paste(
      def_msg,
      sprintf("Data supplied in %s could not be used to determine node locations.", which_txt),
      "Data should only contain numeric coordinates formatted as 'variable = value'."
    )
    return(list(layout_data = NULL, message = msg, layout_invalid = TRUE))
  }

  if (length(cx$unmatched) > 0L || length(cy$unmatched) > 0L) {
    msg <- def_msg
    for (axis_pair in list(list("X", cx$unmatched), list("Y", cy$unmatched))) {
      unm <- axis_pair[[2L]]
      if (length(unm) > 0L) {
        lbls <- paste(.net_display_names(unm, data = data), collapse = ", ")
        fmt <- if (length(unm) == 1L) "%s %s-Coordinates for variable %s was not understood."
               else "%s %s-Coordinates for variables %s were not understood."
        msg <- sprintf(fmt, msg, axis_pair[[1L]], lbls)
      }
    }
    return(list(layout_data = NULL, message = msg, layout_invalid = TRUE))
  }

  coords <- cbind(
    x = cx$values[match(variables, cx$matched_var)],
    y = cy$values[match(variables, cy$matched_var)]
  )
  if (anyNA(coords) || any(!is.finite(coords))) {
    return(list(layout_data = NULL, message = def_msg, layout_invalid = TRUE))
  }
  rownames(coords) <- variables
  list(layout_data = coords, message = NULL, layout_invalid = FALSE)
}

.net_circle_coords <- function(n_nodes) {
  angles <- seq(0, 2 * pi, length.out = n_nodes + 1L)[seq_len(n_nodes)]
  cbind(x = sin(angles), y = cos(angles))
}

.net_compute_average_layout <- function(weight_matrices, layout_mode = "spring", repulsion = 1.0) {
  valid_mats <- Filter(function(m) is.matrix(m) && nrow(m) > 0L && !anyNA(m), weight_matrices)
  if (length(valid_mats) == 0L) return(matrix(0, nrow = 0L, ncol = 2L))
  n_nodes <- nrow(valid_mats[[1L]])
  lmode <- if (identical(layout_mode, "circle")) "circle" else "spring"
  rep_val <- suppressWarnings(as.numeric(repulsion)[1L])
  if (is.na(rep_val) || !is.finite(rep_val) || rep_val <= 0) rep_val <- 1.0

  coords <- jaspNg::jasp_with_sandbox_guards(
    tryCatch(
      qgraph::averageLayout(valid_mats, layout = lmode, repulsion = rep_val),
      error = function(e) .net_circle_coords(n_nodes)
    ),
    single_core = TRUE, null_device = TRUE, suppress_warnings = TRUE
  )
  coords <- as.matrix(coords)
  if (nrow(coords) != n_nodes || ncol(coords) != 2L || any(!is.finite(coords))) {
    coords <- .net_circle_coords(n_nodes)
  }
  dimnames(coords) <- list(colnames(valid_mats[[1L]]), c("x", "y"))
  coords
}

.net_rescale_layout <- function(coords) {
  coords <- as.matrix(coords)
  if (nrow(coords) == 0L) return(coords)
  rescale_one <- function(v) {
    rng <- range(v, na.rm = TRUE)
    span <- rng[2L] - rng[1L]
    if (!is.finite(span) || span <= 1e-12) rep(0, length(v)) else 2 * (v - rng[1L]) / span - 1
  }
  out <- cbind(x = rescale_one(coords[, 1L]), y = rescale_one(coords[, 2L]))
  rownames(out) <- rownames(coords)
  out
}

# ── Dataset grouping & shared square matrix table emitter ─────────────────────

.net_split_by_group <- function(df, vars, grp_var = NULL) {
  if (is.null(grp_var) || !nzchar(grp_var)) {
    return(list(groups = list(Network = df[, vars, drop = FALSE]), group_levels = "Network", is_grouped = FALSE))
  }
  g_fac <- jaspNg::jasp_to_factor(df[[grp_var]])
  lvls  <- jaspNg::jasp_factor_levels(g_fac)
  groups <- stats::setNames(
    lapply(lvls, function(lv) df[!is.na(g_fac) & as.character(g_fac) == lv, vars, drop = FALSE]),
    lvls
  )
  list(groups = groups, group_levels = lvls, is_grouped = TRUE)
}

.net_emit_matrix_table <- function(report, id, title, mat, display_vars, footnotes = NULL) {
  if (is.null(mat)) return(invisible(NULL))
  m <- as.matrix(mat)
  nc <- ncol(m)
  col_keys <- paste0("v_", seq_len(nc))
  cols <- c(
    list(jaspNg::jasp_col("variable", "Variable", "string")),
    lapply(seq_len(nc), function(j) jaspNg::jasp_col(col_keys[j], display_vars[j], "number"))
  )
  df <- data.frame(variable = display_vars[seq_len(nrow(m))], stringsAsFactors = FALSE)
  for (j in seq_len(nc)) df[[col_keys[j]]] <- as.numeric(m[, j])
  report$table(id = id, title = title, columns = cols, rows = jaspNg::jasp_df_to_rows(df), footnotes = footnotes)
}

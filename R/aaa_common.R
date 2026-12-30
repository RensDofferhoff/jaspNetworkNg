# Shared infrastructure helpers for jaspNetworkNg (Classical & Bayesian Network Analysis).
# Zero legacy/forbidden dependencies; strict graphics device suppression so Rplots.pdf
# is never created in read-only sandbox working directories.

`%||%` <- function(a, b) if (!is.null(a)) a else b

# ── Shared QML row-component option schemas ───────────────────────────────────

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

# ── Safe graphics device guard (never writes Rplots.pdf) ──────────────────────

.net_with_null_device <- function(expr) {
  grDevices::pdf(NULL)
  dev_id <- grDevices::dev.cur()
  on.exit({
    if (dev_id > 1L && dev_id %in% grDevices::dev.list()) {
      try(grDevices::dev.off(dev_id), silent = TRUE)
    }
  }, add = TRUE)
  force(expr)
}

# ── Display-name decoding & abbreviation helpers ──────────────────────────────

.net_display_names <- function(cols, data = NULL) {
  if (is.null(cols) || length(cols) == 0L) return(character(0))
  vapply(as.character(cols), function(col) {
    if (!is.null(data) && is.function(data[["display_name"]])) {
      dn <- tryCatch(data$display_name(col), error = function(e) NULL)
      if (!is.null(dn) && length(dn) == 1L && !is.na(dn) && nzchar(dn)) {
        return(as.character(dn))
      }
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

.net_camel_case <- function(x) {
  x <- as.character(x)
  ok <- !is.na(x) & nzchar(x)
  substr(x[ok], 1L, 1L) <- tolower(substr(x[ok], 1L, 1L))
  x
}

# ── Palettes (aligned with qgraph themes & JASP manual colors) ────────────────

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

.net_manual_color_hex <- function(color_names) {
  lut <- c(
    red    = "#D9534F",
    blue   = "#337AB7",
    yellow = "#F0C419",
    green  = "#5CB85C",
    purple = "#8E63B5",
    orange = "#F08030"
  )
  keys <- tolower(trimws(as.character(color_names)))
  res <- unname(lut[keys])
  res[is.na(res)] <- "#4C78A8"
  res
}

.net_node_palette_colors <- function(palette_name, n) {
  n <- max(1L, as.integer(n))
  key <- tolower(trimws(as.character(palette_name %||% "colorblind")[1L]))
  base_cols <- switch(
    key,
    "colorblind" = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#999999"),
    "pastel"     = c("#FBB4AE", "#B3CDE3", "#CCEBC5", "#DECBE4", "#FED9A6", "#FFFFCC", "#E5D8BD", "#FDDAEC"),
    "gray"       = grDevices::gray.colors(max(n, 2L), start = 0.25, end = 0.85),
    "r"          = c("#DF536B", "#61D04F", "#2297E6", "#28E2E5", "#CD0BBC", "#F5C710", "#9E9E9E", "#000000"),
    "ggplot2"    = grDevices::hcl(h = seq(15, 375, length.out = n + 1L)[seq_len(n)], l = 65, c = 100),
    "rainbow"    = grDevices::hcl(h = seq(0, 360, length.out = n + 1L)[seq_len(n)], l = 70, c = 80),
    c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#999999")
  )
  if (length(base_cols) < n) {
    base_cols <- rep(base_cols, length.out = n)
  }
  base_cols[seq_len(n)]
}

# ── Resolve node color groups from manualColorGroups + colorGroupVariables ────

.net_resolve_node_groups <- function(var_tokens, opts) {
  n_var <- length(var_tokens)
  cg_vars <- opts$color_group_variables
  mg_rows <- opts$manual_color_groups

  if (is.null(cg_vars) || length(cg_vars) <= 1L) {
    return(list(has_groups = FALSE, group_per_node = NULL, group_levels = NULL, group_colors = NULL))
  }

  get_field <- function(row, key) {
    if (is.list(row) && !is.null(row[[key]])) as.character(row[[key]])[1L] else ""
  }

  assigned_vars   <- vapply(cg_vars, get_field, character(1L), key = "variable")
  assigned_groups <- vapply(cg_vars, get_field, character(1L), key = "group")

  ord <- match(var_tokens, assigned_vars)
  if (all(is.na(ord))) {
    # Fallback: match by decoded display name if QML sent decoded variable names
    dec_tokens <- jaspNg::jasp_decode(var_tokens)
    dec_assign <- jaspNg::jasp_decode(assigned_vars)
    ord <- match(dec_tokens, dec_assign)
  }

  matched_groups <- ifelse(is.na(ord), "", assigned_groups[ord])
  non_empty_unique <- unique(matched_groups[nzchar(matched_groups)])

  if (length(non_empty_unique) <= 1L) {
    return(list(has_groups = FALSE, group_per_node = NULL, group_levels = NULL, group_colors = NULL))
  }

  group_names  <- character(0)
  group_colors <- character(0)
  if (!is.null(mg_rows) && length(mg_rows) > 0L) {
    group_names  <- vapply(mg_rows, get_field, character(1L), key = "name")
    group_colors <- vapply(mg_rows, get_field, character(1L), key = "color")
  }

  # Keep only groups that have at least one assigned variable, preserving declared order
  if (length(group_names) > 0L) {
    keep_idx <- which(group_names %in% non_empty_unique)
    if (length(keep_idx) > 0L) {
      ordered_levels <- group_names[keep_idx]
      extra_levels <- setdiff(non_empty_unique, ordered_levels)
      ordered_levels <- c(ordered_levels, extra_levels)
      if (isTRUE(opts$manual_color)) {
        raw_cols <- c(group_colors[keep_idx], rep("blue", length(extra_levels)))
        cols <- .net_manual_color_hex(raw_cols)
      } else {
        cols <- .net_node_palette_colors(opts$node_palette, length(ordered_levels))
      }
    } else {
      ordered_levels <- non_empty_unique
      cols <- .net_node_palette_colors(opts$node_palette, length(ordered_levels))
    }
  } else {
    ordered_levels <- non_empty_unique
    cols <- .net_node_palette_colors(opts$node_palette, length(ordered_levels))
  }

  # Fill any unassigned node with first group or "Unassigned"
  if (any(!nzchar(matched_groups))) {
    matched_groups[!nzchar(matched_groups)] <- "Unassigned"
    ordered_levels <- c(ordered_levels, "Unassigned")
    cols <- c(cols, "#CCCCCC")
  }

  list(
    has_groups     = TRUE,
    group_per_node = matched_groups,
    group_levels   = ordered_levels,
    group_colors   = cols
  )
}

# ── Legend placement resolver ─────────────────────────────────────────────────

.net_legend_flags <- function(n_graphs, legend_mode, specific_num, has_legend_content = TRUE) {
  flags <- rep(FALSE, n_graphs)
  if (!isTRUE(has_legend_content) || n_graphs == 0L) return(flags)
  mode <- as.character(legend_mode %||% "allPlots")[1L]
  if (identical(mode, "allPlots")) {
    flags <- rep(TRUE, n_graphs)
  } else if (identical(mode, "specificPlot")) {
    idx <- suppressWarnings(as.integer(specific_num %||% 1L))
    if (is.na(idx) || idx < 1L) idx <- 1L
    if (idx > n_graphs) idx <- n_graphs
    flags[idx] <- TRUE
  }
  flags
}

# ── Layout computation (spring / circle / user-supplied data) ─────────────────

.net_find_data_type <- function(variables, variable_match, data = NULL, as_numeric = TRUE, char = "=") {
  errors <- list(fatal = FALSE)
  raw_vec <- as.character(variable_match)
  raw_vec <- raw_vec[!is.na(raw_vec) & nzchar(trimws(raw_vec))]
  if (length(raw_vec) == 0L) {
    errors$fatal <- TRUE
    return(list(errors = errors))
  }

  pattern <- sprintf("%s\\s*(?=[^%s]+$)", char, char)
  matches <- stringr::str_split(raw_vec, pattern)
  lens <- lengths(matches)
  if (!all(lens == 2L)) {
    errors <- c(errors, list(list(
      type    = "missingChar",
      message = sprintf("Some variables did not contain char (%s)", char)
    )))
    matches <- matches[lens == 2L]
    if (length(matches) == 0L) {
      errors$fatal <- TRUE
      return(list(errors = errors))
    }
  }

  mat <- do.call(rbind, matches)
  lhs <- trimws(mat[, 1L])
  rhs <- trimws(mat[, 2L])

  # Match lhs against either raw column tokens OR decoded display names
  disp_vars <- .net_display_names(variables, data = data)
  matched_var <- rep(NA_character_, length(lhs))
  for (i in seq_along(lhs)) {
    if (lhs[i] %in% variables) {
      matched_var[i] <- lhs[i]
    } else if (lhs[i] %in% disp_vars) {
      matched_var[i] <- variables[match(lhs[i], disp_vars)]
    }
  }

  trouble <- is.na(matched_var)
  if (any(trouble)) {
    errors <- c(errors, list(list(
      type    = "missingMatch",
      message = "Some variables were not matched in the column names of the dataset."
    )))
    mat         <- mat[!trouble, , drop = FALSE]
    matched_var <- matched_var[!trouble]
    rhs         <- rhs[!trouble]
  }

  unmatched <- variables[!(variables %in% matched_var)]
  values <- rhs
  if (isTRUE(as_numeric)) {
    values <- suppressWarnings(as.numeric(gsub(",", ".", rhs, fixed = TRUE)))
    if (anyNA(values)) {
      errors <- c(errors, list(list(
        type    = "missingNumeric",
        message = "Some layout coordinates were not numeric."
      )))
    }
    valid_input <- !is.na(values)
    if (!any(valid_input)) errors$fatal <- TRUE
  } else {
    valid_input <- rep(TRUE, length(values))
  }

  list(
    matched_var = matched_var,
    values      = values,
    unmatched   = unmatched,
    valid_input = valid_input,
    errors      = errors
  )
}

.net_sanitize_layout_data <- function(variables, layout_x_data, layout_y_data, name_x, name_y, data = NULL) {
  checks_x <- .net_find_data_type(variables, layout_x_data, data = data, as_numeric = TRUE)
  checks_y <- .net_find_data_type(variables, layout_y_data, data = data, as_numeric = TRUE)

  disp_nx <- .net_display_names(name_x, data = data)[1L]
  disp_ny <- .net_display_names(name_y, data = data)[1L]
  def_msg <- "Supplied data for layout was not understood and instead a circle layout was used."
  msg <- NULL

  if (isTRUE(checks_x$errors$fatal) || isTRUE(checks_y$errors$fatal)) {
    first_line <- if (isTRUE(checks_x$errors$fatal) && isTRUE(checks_y$errors$fatal)) {
      sprintf("Data supplied in %s AND %s could not be used to determine node locations.", disp_nx, disp_ny)
    } else if (isTRUE(checks_x$errors$fatal)) {
      sprintf("Data supplied in %s could not be used to determine node locations.", disp_nx)
    } else {
      sprintf("Data supplied in %s could not be used to determine node locations.", disp_ny)
    }
    msg <- paste(
      def_msg, first_line,
      "Data should only contain numeric coordinates formatted as 'variable = value'."
    )
    return(list(layout_data = NULL, message = msg, layout_invalid = TRUE))
  }

  if (length(checks_x$unmatched) > 0L || length(checks_y$unmatched) > 0L) {
    msg <- def_msg
    if (length(checks_x$unmatched) > 0L) {
      ux <- paste(.net_display_names(checks_x$unmatched, data = data), collapse = ", ")
      msg <- sprintf(
        if (length(checks_x$unmatched) == 1L) "%s X-Coordinates for variable %s was not understood."
        else "%s X-Coordinates for variables %s were not understood.",
        msg, ux
      )
    }
    if (length(checks_y$unmatched) > 0L) {
      uy <- paste(.net_display_names(checks_y$unmatched, data = data), collapse = ", ")
      msg <- sprintf(
        if (length(checks_y$unmatched) == 1L) "%s Y-Coordinates for variable %s was not understood."
        else "%s Y-Coordinates for variables %s were not understood.",
        msg, uy
      )
    }
    return(list(layout_data = NULL, message = msg, layout_invalid = TRUE))
  }

  ord_x <- match(variables, checks_x$matched_var)
  ord_y <- match(variables, checks_y$matched_var)
  coords <- cbind(x = checks_x$values[ord_x], y = checks_y$values[ord_y])
  if (anyNA(coords) || any(!is.finite(coords))) {
    return(list(layout_data = NULL, message = def_msg, layout_invalid = TRUE))
  }
  rownames(coords) <- variables
  list(layout_data = coords, message = NULL, layout_invalid = FALSE)
}

.net_compute_average_layout <- function(weight_matrices, layout_mode = "spring", repulsion = 1.0) {
  valid_mats <- Filter(function(m) is.matrix(m) && nrow(m) > 0L && !anyNA(m), weight_matrices)
  if (length(valid_mats) == 0L) {
    return(matrix(0, nrow = 0L, ncol = 2L))
  }
  n_nodes <- nrow(valid_mats[[1L]])
  lmode <- if (identical(layout_mode, "circle")) "circle" else "spring"
  rep_val <- suppressWarnings(as.numeric(repulsion)[1L])
  if (is.na(rep_val) || !is.finite(rep_val) || rep_val <= 0) rep_val <- 1.0

  coords <- .net_with_null_device({
    tryCatch(
      suppressWarnings(qgraph::averageLayout(valid_mats, layout = lmode, repulsion = rep_val)),
      error = function(e) {
        # Fallback to deterministic circle layout if spring layout fails on degenerate graph
        angles <- seq(0, 2 * pi, length.out = n_nodes + 1L)[seq_len(n_nodes)]
        cbind(sin(angles), cos(angles))
      }
    )
  })
  coords <- as.matrix(coords)
  if (nrow(coords) != n_nodes || ncol(coords) != 2L || any(!is.finite(coords))) {
    angles <- seq(0, 2 * pi, length.out = n_nodes + 1L)[seq_len(n_nodes)]
    coords <- cbind(sin(angles), cos(angles))
  }
  rownames(coords) <- colnames(valid_mats[[1L]])
  colnames(coords) <- c("x", "y")
  coords
}

# Normalize coordinates into [-1, 1] x [-1, 1] so Vega-Lite framing is consistent
.net_rescale_layout <- function(coords) {
  coords <- as.matrix(coords)
  if (nrow(coords) == 0L) return(coords)
  rescale_one <- function(v) {
    rng <- range(v, na.rm = TRUE)
    span <- rng[2L] - rng[1L]
    if (!is.finite(span) || span <= 1e-12) return(rep(0, length(v)))
    2 * (v - rng[1L]) / span - 1
  }
  out <- cbind(x = rescale_one(coords[, 1L]), y = rescale_one(coords[, 2L]))
  rownames(out) <- rownames(coords)
  out
}

# ── Shared vector-to-symmetric-matrix helper (row-major upper triangle) ───────

.net_vec_to_symmat <- function(vec, p, labels = NULL) {
  m <- matrix(0, nrow = p, ncol = p)
  idx <- which(upper.tri(m, diag = FALSE), arr.ind = TRUE)
  idx <- idx[order(idx[, 1L], idx[, 2L]), , drop = FALSE]
  m[idx] <- as.numeric(vec)
  m <- m + t(m)
  if (!is.null(labels) && length(labels) == p) {
    dimnames(m) <- list(labels, labels)
  }
  m
}

# ── Safe numeric/factor coercion for network datasets ─────────────────────────

.net_split_by_group <- function(df, vars, grp_var = NULL) {
  if (is.null(grp_var) || !nzchar(grp_var)) {
    out <- list(Network = df[, vars, drop = FALSE])
    return(list(groups = out, group_levels = "Network", is_grouped = FALSE))
  }
  g_raw <- df[[grp_var]]
  g_fac <- jaspNg::jasp_to_factor(g_raw)
  lvls  <- jaspNg::jasp_factor_levels(g_fac)
  lvls  <- lvls[lvls %in% as.character(g_fac[!is.na(g_fac)])]
  groups <- vector("list", length(lvls))
  names(groups) <- lvls
  for (lv in lvls) {
    keep <- !is.na(g_fac) & as.character(g_fac) == lv
    groups[[lv]] <- df[keep, vars, drop = FALSE]
  }
  list(groups = groups, group_levels = lvls, is_grouped = TRUE)
}

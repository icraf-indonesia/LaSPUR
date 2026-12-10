
# Export bipartite diagram  -----------------------------------------------

.bipartite_defaults <- list(
  base_fill             = "#B0B0B0",
  r_hub_palette         = c("#FF8C00", "#8B008B", "#008B8B", "#B8860B",
                            "#A0522D", "#556B2F", "#4B0082", "#CD5C5C"),
  z_hub_palette         = c("#FF1493", "#00CED1", "#7CFC00", "#FFD700",
                            "#DA70D6", "#40E0D0", "#FF6347", "#9370DB"),
  pointsize             = 16,
  res                   = 120,
  node_spacing_px       = 34,
  min_plot_area_px      = 700,
  plot_area_width_px    = 950,
  max_height_px         = 16000,
  max_width_px          = 4000,
  top_margin_lines      = 7,    
  side_margin_pad_lines = 1.4,
  table_n_cols          = 5,
  table_header_lines    = 0.9,
  table_row_step        = 0.9,
  note_lines            = 1.5,  
  bottom_pad_lines      = 3.0,  
  title_cex             = 1.4,  
  subtitle_cex          = 0.85,
  max_groups            = 200,
  show_edge_id_pu       = TRUE,
  max_inline_id_pu_edges = 60L
)

# Internal helpers
.vis_natural_sort <- function(x) {
  x[order(suppressWarnings(as.integer(sub("^[A-Za-z]+", "", x))))]
}

.vis_label_text <- function(ids, deg) sprintf("%s (%d)", ids, deg)

.vis_label_cex_for <- function(n_nodes) {
  if (n_nodes > 40) 0.85 else if (n_nodes > 15) 1.0 else 1.15
}

.vis_open_png_device <- function(file, width, height, res, pointsize) {
  ok <- tryCatch({
    grDevices::png(file, width = width, height = height, res = res,
                   pointsize = pointsize, type = "cairo",
                   antialias = "subpixel")
    TRUE
  }, error = function(e) FALSE)
  if (!ok) {
    grDevices::png(file, width = width, height = height, res = res,
                   pointsize = pointsize)
  }
  invisible(TRUE)
}

.vis_measure_max_strwidth_in <- function(labels, cex, res, pointsize,
                                         font = 2) {
  if (length(labels) == 0) return(0)
  tmp <- tempfile(fileext = ".png")
  grDevices::png(tmp, width = 200, height = 200, res = res,
                 pointsize = pointsize, type = "cairo")
  on.exit({ grDevices::dev.off(); unlink(tmp) }, add = TRUE)
  par(family = "sans")
  max(strwidth(labels, units = "inches", cex = cex, font = font))
}

.vis_table_lines_needed <- function(n_items, n_cols, header_lines, row_step) {
  if (n_items == 0) return(0)
  header_lines + ceiling(n_items / n_cols) * row_step
}

.vis_group_layout <- function(sub, cfg) {
  r_nodes <- .vis_natural_sort(unique(sub$r))
  z_nodes <- .vis_natural_sort(unique(sub$z))
  n_r <- length(r_nodes); n_z <- length(z_nodes)
  n_nodes <- max(n_r, n_z)
  
  r_deg <- as.integer(table(factor(sub$r, levels = r_nodes)))
  z_deg <- as.integer(table(factor(sub$z, levels = z_nodes)))
  is_r_hub <- r_deg > 1
  is_z_hub <- z_deg > 1

  # Build node labels: non-hubs (deg == 1) include their unique [pu:<id_pu>]
  r_labels <- .vis_label_text(r_nodes, r_deg)
  z_labels <- .vis_label_text(z_nodes, z_deg)
  if ("id_pu" %in% names(sub)) {
    r_nonhub <- which(!is_r_hub)
    if (length(r_nonhub) > 0L) {
      r_pu <- sub$id_pu[match(r_nodes[r_nonhub], sub$r)]
      r_labels[r_nonhub] <- sprintf("%s [pu:%s]", r_labels[r_nonhub], r_pu)
    }
    z_nonhub <- which(!is_z_hub)
    if (length(z_nonhub) > 0L) {
      z_pu <- sub$id_pu[match(z_nodes[z_nonhub], sub$z)]
      z_labels[z_nonhub] <- sprintf("%s [pu:%s]", z_labels[z_nonhub], z_pu)
    }
  }

  # Hub-to-hub edges (both R and Z have degree > 1) shown in bottom reference section
  hub_pair_items <- character(0)
  if ("id_pu" %in% names(sub) && nrow(sub) > 0L) {
    ri_all <- match(sub$r, r_nodes)
    zi_all <- match(sub$z, z_nodes)
    h2h_idx <- which(is_r_hub[ri_all] & is_z_hub[zi_all])
    if (length(h2h_idx) > 0L) {
      hub_pair_items <- sprintf("pu:%s (%s-%s)", sub$id_pu[h2h_idx], sub$r[h2h_idx], sub$z[h2h_idx])
    }
  }
  
  r_lines <- .vis_table_lines_needed(sum(is_r_hub), cfg$table_n_cols,
                                     cfg$table_header_lines, cfg$table_row_step)
  z_lines <- .vis_table_lines_needed(sum(is_z_hub), cfg$table_n_cols,
                                     cfg$table_header_lines, cfg$table_row_step)
  h2h_cols  <- max(1L, min(cfg$table_n_cols, 4L))
  h2h_lines <- .vis_table_lines_needed(length(hub_pair_items), h2h_cols,
                                       cfg$table_header_lines, cfg$table_row_step)
  gap1 <- if (r_lines > 0 && z_lines > 0) 1 else 0
  gap2 <- if ((r_lines > 0 || z_lines > 0) && h2h_lines > 0) 1 else 0
  
  bottom_lines <- max(4, r_lines + gap1 + z_lines + gap2 + h2h_lines +
                        cfg$note_lines + cfg$bottom_pad_lines)
  
  label_cex <- .vis_label_cex_for(n_nodes)
  inches_per_line <- cfg$pointsize / 72 * 1.2
  px_per_line <- inches_per_line * cfg$res
  
  r_label_w_in <- .vis_measure_max_strwidth_in(
    r_labels, label_cex, cfg$res, cfg$pointsize)
  z_label_w_in <- .vis_measure_max_strwidth_in(
    z_labels, label_cex, cfg$res, cfg$pointsize)
  
  left_lines  <- max(3, r_label_w_in / inches_per_line + cfg$side_margin_pad_lines)
  right_lines <- max(3, z_label_w_in / inches_per_line + cfg$side_margin_pad_lines)
  
  list(r_nodes = r_nodes, z_nodes = z_nodes,
       n_r = n_r, n_z = n_z, n_nodes = n_nodes,
       r_deg = r_deg, z_deg = z_deg,
       is_r_hub = is_r_hub, is_z_hub = is_z_hub,
       r_labels = r_labels, z_labels = z_labels,
       hub_pair_items = hub_pair_items, h2h_cols = h2h_cols,
       bottom_lines = bottom_lines, label_cex = label_cex,
       left_lines = left_lines, right_lines = right_lines,
       px_per_line = px_per_line)
}

.vis_png_dimensions <- function(layout, cfg) {
  plot_h <- max(cfg$min_plot_area_px, cfg$node_spacing_px * layout$n_nodes)
  v_margins_px <- (cfg$top_margin_lines + layout$bottom_lines) * layout$px_per_line
  height <- min(round(plot_h + v_margins_px), cfg$max_height_px)
  
  h_margins_px <- (layout$left_lines + layout$right_lines) * layout$px_per_line
  width <- min(round(cfg$plot_area_width_px + h_margins_px), cfg$max_width_px)
  
  list(width = width, height = height)
}

.vis_draw_table_section <- function(items, header, start_line, n_cols,
                                    header_lines, row_step) {
  if (length(items) == 0) return(0)
  n_rows   <- ceiling(length(items) / n_cols)
  item_col <- ((seq_along(items) - 1) %% n_cols) + 1
  item_row <- ((seq_along(items) - 1) %/% n_cols) + 1
  x_left  <- -0.02
  x_right <-  1.02
  x_starts <- x_left + (0:(n_cols - 1)) * (x_right - x_left) / n_cols
  
  mtext(header, side = 1, line = start_line, at = x_left, adj = 0,
        cex = 0.85, col = "#1F2937", font = 2)
  sep <- paste(rep("\u2500", 60), collapse = "")
  mtext(sep, side = 1, line = start_line + 0.5, at = x_left, adj = 0,
        cex = 0.6, col = "#9CA3AF", font = 1)
  for (i in seq_along(items)) {
    x_pos  <- x_starts[item_col[i]]
    line_y <- start_line + header_lines + item_row[i] * row_step
    mtext(items[i], side = 1, line = line_y, at = x_pos, adj = 0,
          cex = 0.75, col = "#111827", font = 1)
  }
  header_lines + n_rows * row_step
}

.vis_draw_group <- function(sub, grp, layout, cfg) {
  r_nodes <- layout$r_nodes; z_nodes <- layout$z_nodes
  n_r <- layout$n_r; n_z <- layout$n_z; n_nodes <- layout$n_nodes
  is_r_hub <- layout$is_r_hub; is_z_hub <- layout$is_z_hub
  r_deg <- layout$r_deg; z_deg <- layout$z_deg
  
  make_y <- function(n) if (n == 1) 0.5 else seq(1, 0, length.out = n)
  r_y <- make_y(n_r); z_y <- make_y(n_z)
  r_x <- rep(0, n_r); z_x <- rep(1, n_z)
  
  r_hub_cols <- setNames(
    cfg$r_hub_palette[((seq_len(sum(is_r_hub)) - 1) %% length(cfg$r_hub_palette)) + 1],
    r_nodes[is_r_hub])
  z_hub_cols <- setNames(
    cfg$z_hub_palette[((seq_len(sum(is_z_hub)) - 1) %% length(cfg$z_hub_palette)) + 1],
    z_nodes[is_z_hub])
  
  r_fill <- ifelse(is_r_hub, r_hub_cols[r_nodes], cfg$base_fill)
  z_fill <- ifelse(is_z_hub, z_hub_cols[z_nodes], cfg$base_fill)
  
  r_items <- if (any(is_r_hub))
    .vis_label_text(r_nodes[is_r_hub], r_deg[is_r_hub]) else character(0)
  z_items <- if (any(is_z_hub))
    .vis_label_text(z_nodes[is_z_hub], z_deg[is_z_hub]) else character(0)

  par(mar = c(layout$bottom_lines, layout$left_lines,
              cfg$top_margin_lines, layout$right_lines),
      xaxs = "i", yaxs = "i", family = "sans")
  plot.new()
  plot.window(xlim = c(-0.02, 1.02), ylim = c(-0.03, 1.03))
  
  edge_alpha_hub    <- 0.75
  edge_alpha_nonhub <- 0.32
  for (k in seq_len(nrow(sub))) {
    ri <- match(sub$r[k], r_nodes)
    zi <- match(sub$z[k], z_nodes)
    if (is_z_hub[zi]) {
      col <- adjustcolor(z_hub_cols[[z_nodes[zi]]], alpha.f = edge_alpha_hub)
    } else if (is_r_hub[ri]) {
      col <- adjustcolor(r_hub_cols[[r_nodes[ri]]], alpha.f = edge_alpha_hub)
    } else {
      col <- adjustcolor("grey55", alpha.f = edge_alpha_nonhub)
    }
    segments(r_x[ri], r_y[ri], z_x[zi], z_y[zi], col = col, lwd = 2)
  }

  base_cex <- if (n_nodes > 40) 1.6 else if (n_nodes > 15) 1.9 else 2.2
  hub_cex  <- base_cex + 0.5
  r_cex <- ifelse(is_r_hub, hub_cex, base_cex)
  z_cex <- ifelse(is_z_hub, hub_cex, base_cex)
  points(r_x, r_y, pch = 21, bg = r_fill, col = "black", lwd = 2, cex = r_cex)
  points(z_x, z_y, pch = 21, bg = z_fill, col = "black", lwd = 2, cex = z_cex)

  label_cex <- layout$label_cex
  r_label_col <- ifelse(is_r_hub, "#0033CC", "#4B5563")
  z_label_col <- ifelse(is_z_hub, "#DC143C", "#4B5563")
  r_labels <- layout$r_labels
  z_labels <- layout$z_labels
  for (i in seq_len(n_r)) {
    mtext(r_labels[i], side = 2, at = r_y[i], line = 0.3, las = 1,
          font = 2, cex = label_cex, col = r_label_col[i])
  }
  for (i in seq_len(n_z)) {
    mtext(z_labels[i], side = 4, at = z_y[i], line = 0.3, las = 1,
          font = 2, cex = label_cex, col = z_label_col[i])
  }

  mtext(sprintf("Group %s  \u2014  %d R \u00d7 %d Z  (%d edges)",
                grp, n_r, n_z, nrow(sub)),
        side = 3, line = 5.0, at = 0.5, adj = 0.5,
        cex = cfg$title_cex, col = "#111827", font = 2)

  mtext("Colored nodes/edges = hubs; label shows degree",
        side = 3, line = 3.0, at = 0.5, adj = 0.5,
        cex = cfg$subtitle_cex, col = "#6B7280", font = 3)
  
  mtext("RTRW",   side = 3, at = 0,   line = 0.8,
        col = "#0033CC", font = 2, cex = 1.4)
  mtext("RZWP3K", side = 3, at = 1,   line = 0.8,
        col = "#DC143C", font = 2, cex = 1.4)

  cursor <- 1
  if (length(r_items) > 0) {
    used <- .vis_draw_table_section(
      items = r_items,
      header = sprintf("\u25CF RTRW-hubs (%d)", length(r_items)),
      start_line = cursor, n_cols = cfg$table_n_cols,
      header_lines = cfg$table_header_lines, row_step = cfg$table_row_step)
    cursor <- cursor + used + (if (length(z_items) > 0) 1 else 0)
  }
  if (length(z_items) > 0) {
    used <- .vis_draw_table_section(
      items = z_items,
      header = sprintf("\u25CF RZWP3K-hubs (%d)", length(z_items)),
      start_line = cursor, n_cols = cfg$table_n_cols,
      header_lines = cfg$table_header_lines, row_step = cfg$table_row_step)
    cursor <- cursor + used + (if (length(layout$hub_pair_items) > 0) 1 else 0)
  }
  if (length(layout$hub_pair_items) > 0) {
    used <- .vis_draw_table_section(
      items = layout$hub_pair_items,
      header = sprintf("\u25CF Hub-to-hub pairs (%d)", length(layout$hub_pair_items)),
      start_line = cursor, n_cols = layout$h2h_cols,
      header_lines = cfg$table_header_lines, row_step = cfg$table_row_step)
    cursor <- cursor + used
  }

  note_y <- cursor + 1.5
  mtext("Note: colored nodes are hubs (degree > 1). Edge color follows the hub; grey edges link two leaves. Labels show 'ID (member count)'.",
        side = 1, line = note_y, at = -0.02, adj = 0,
        cex = 0.72, col = "#6B7280", font = 3)
}

#' Write one bipartite diagnostic PNG per id_group
#'
#' @param map      An sf object or data.frame with columns id, id_pu,
#'                 id_group, RTRW, RZWP3K. Typically the adjacent_map
#'                 produced by process_adjacent().
#' @param out_dir  Directory where PNGs will be written. Created if
#'                 missing.
#' @param ...      Optional overrides for any of the plotting defaults
#'                 (see .bipartite_defaults at the top of this file).
#' @param verbose  Print one line per written file (default TRUE).
#'
#' @return A list: n_groups (total), n_written, n_failed, out_dir.
#' @export
write_id_group_bipartite_plots <- function(map, out_dir, ..., verbose = TRUE) {
  cfg <- utils::modifyList(.bipartite_defaults, list(...))
  
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }
  if (!dir.exists(out_dir)) {
    stop("Cannot create output directory: ", out_dir)
  }
  
  df <- if (is.list(map) && !inherits(map, "sf") && "pairs" %in% names(map)) {
    as.data.frame(map$pairs)
  } else if (inherits(map, "sf")) {
    as.data.frame(sf::st_drop_geometry(map))
  } else if (is.data.frame(map)) {
    as.data.frame(map)
  } else {
    stop("'map' must be an sf object, data frame, or multilayer list containing 'pairs'.")
  }

  is_multilayer_pairs <- all(c("id_pu", "id_group", "id_rtrw", "id_rzwp3k") %in% names(df)) &&
    !("id" %in% names(df))

  if (is_multilayer_pairs) {
    edges <- data.frame(
      id_pu    = as.character(df$id_pu),
      r        = as.character(df$id_rtrw),
      z        = as.character(df$id_rzwp3k),
      id_group = as.character(df$id_group),
      stringsAsFactors = FALSE
    )
  } else {
    required <- c("id", "id_pu", "id_group", "RTRW", "RZWP3K")
    missing <- setdiff(required, names(df))
    if (length(missing) > 0) {
      stop("Missing required columns: ", paste(missing, collapse = ", "))
    }

    df$RTRW[df$RTRW == ""]     <- NA
    df$RZWP3K[df$RZWP3K == ""] <- NA

    # Build one row per id_pu with the R-side and Z-side ids
    pu_list <- split(seq_len(nrow(df)), df$id_pu)
    edges <- data.frame(
      id_pu    = names(pu_list),
      r        = vapply(pu_list, function(idx) {
        x <- df[idx, , drop = FALSE]
        x$id[which(!is.na(x$RTRW))][1]
      }, character(1)),
      z        = vapply(pu_list, function(idx) {
        x <- df[idx, , drop = FALSE]
        x$id[which(!is.na(x$RZWP3K))][1]
      }, character(1)),
      id_group = vapply(pu_list, function(idx) {
        as.character(df$id_group[idx[1]])
      }, character(1)),
      stringsAsFactors = FALSE
    )
  }
  
  if (any(is.na(edges$r)) || any(is.na(edges$z))) {
    stop("Some id_pu groups lack an R-side or Z-side row.")
  }
  if (any(edges$r == edges$z)) {
    stop("Some pairs have r == z; the id column was not namespaced per layer.")
  }
  
  all_groups <- unique(edges$id_group)
  if (length(all_groups) == 0) {
    warning("No groups to plot.")
    return(list(n_groups = 0L, n_written = 0L, n_failed = 0L, out_dir = out_dir))
  }
  
  # Sort groups by node count (max of R-side and Z-side member count)
  sizes <- vapply(all_groups, function(g) {
    sub <- edges[edges$id_group == g, , drop = FALSE]
    max(length(unique(sub$r)), length(unique(sub$z)))
  }, integer(1))
  ord <- order(sizes, decreasing = TRUE)
  all_groups <- all_groups[ord]
  
  if (length(all_groups) > cfg$max_groups) {
    warning(sprintf(
      "Found %d groups; keeping only the %d largest by node count (max_groups).",
      length(all_groups), cfg$max_groups))
    all_groups <- all_groups[seq_len(cfg$max_groups)]
  }
  
  n_written <- 0L
  n_failed  <- 0L
  
  for (grp in all_groups) {
    sub <- edges[edges$id_group == grp, , drop = FALSE]
    device_open <- FALSE
    
    ok <- tryCatch({
      layout <- .vis_group_layout(sub, cfg)
      dims   <- .vis_png_dimensions(layout, cfg)
      fname  <- sprintf("bipartite_group_%s_%dR_%dZ.png",
                        grp, layout$n_r, layout$n_z)
      fpath  <- file.path(out_dir, fname)
      
      .vis_open_png_device(fpath, dims$width, dims$height,
                           cfg$res, cfg$pointsize)
      device_open <- TRUE
      
      .vis_draw_group(sub, grp, layout, cfg)
      grDevices::dev.off()
      device_open <- FALSE
      
      if (verbose) {
        cat(sprintf("Wrote %s (%dx%d, %d R, %d Z)\n",
                    fname, dims$width, dims$height,
                    layout$n_r, layout$n_z))
      }
      TRUE
    }, error = function(e) {
      if (device_open && grDevices::dev.cur() != 1) {
        try(grDevices::dev.off(), silent = TRUE)
      }
      warning(sprintf("Failed to render group %s: %s",
                      grp, conditionMessage(e)))
      FALSE
    })
    
    if (isTRUE(ok)) n_written <- n_written + 1L else n_failed <- n_failed + 1L
  }
  
  list(
    n_groups  = length(all_groups),
    n_written = n_written,
    n_failed  = n_failed,
    out_dir   = out_dir
  )
}

# Notebook Radial-Sunburst Widget -----------------------------------------

#' Interactive Planetary-Boundaries Radial & Sunburst Widget for PADU/PADAN
#'
#' Builds a self-contained offline HTML/SVG+JS widget (`htmltools` + `jsonlite`)
#' for inspecting individual Planning Units (`id_pu`) in static Quarto HTML
#' notebooks. Includes a searchable `id_pu` selector, Prev/Next navigation,
#' PADU vs PADAN view toggle, Yellow-to-Blue shared radial gradient bars,
#' foreground `0-1` concentric axis labels, radial spoke dividers, striped
#' `NA` sectors, and `Lindung`/`Budidaya` inner sunburst arcs with dual-band
#' overlap over `PADU-KB`.
#'
#' @param idx_map An `sf` or `data.frame` containing `id_col` and one or more
#'   `idx_padu_*` indicator columns (plus optional `RTRW`, `RZWP3K`, `fungsi`,
#'   `idx_serasi`, `idx_padu_all`, `idx_padu_lindung`, `idx_padu_budidaya`,
#'   `idx_padu_final`, `idx_padan`).
#' @param padu_idx_weight Optional weight table (`data.frame` with code in col 1
#'   and numeric weight in col 2) matching `calculate_padu_index()`.
#' @param alpha Numeric scalar in `[0, 1]` balancing `idx_serasi` and
#'   `idx_padu_final` in PADAN mode. Default is `0.5`.
#' @param id_col Character. Name of the Planning Unit identifier column. Default `"id_pu"`.
#' @param title Character. Widget heading shown above controls.
#' @param indicators Optional character vector of indicator codes (e.g.
#'   `c("ke", "hs", "kh", "kb", "rtm", "aks")`) to display and order explicitly.
#'
#' @return A `browsable` `htmltools::tagList` suitable for Quarto HTML rendering.
#' @export
plot_padu_radial_widget <- function(idx_map,
                                    padu_idx_weight = NULL,
                                    alpha = 0.5,
                                    id_col = "id_pu",
                                    title = "Visualisasi Radial–Sunburst Indeks PADU & PADAN",
                                    indicators = NULL) {
  if (is.null(idx_map) || (!inherits(idx_map, "sf") && !is.data.frame(idx_map))) {
    stop("idx_map must be an sf or data.frame object")
  }
  df <- if (inherits(idx_map, "sf")) sf::st_drop_geometry(idx_map) else as.data.frame(idx_map)
  if (nrow(df) == 0) {
    stop("idx_map must contain at least one row")
  }
  if (!is.character(id_col) || length(id_col) != 1 || !id_col %in% names(df)) {
    stop(sprintf("Column '%s' not found in idx_map", id_col))
  }
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || !is.finite(alpha) ||
      alpha < 0 || alpha > 1) {
    stop("alpha must be a finite numeric scalar between 0 and 1")
  }

  idx_cols <- names(df)[grepl("^idx_padu_", names(df))]
  idx_cols <- setdiff(
    idx_cols,
    c("idx_padu_ke_abs", "idx_padu_all", "idx_padu_lindung", "idx_padu_budidaya", "idx_padu_final")
  )
  if (length(idx_cols) == 0) {
    stop("No valid 'idx_padu_*' indicator columns found in idx_map")
  }

  present_codes <- tolower(sub("^idx_padu_", "", idx_cols))
  canonical_order <- c("ke", "hs", "kl", "kh", "kb", "rtm", "aks")
  if (!is.null(indicators)) {
    req_codes <- tolower(trimws(as.character(indicators)))
    active_codes <- intersect(req_codes, present_codes)
  } else {
    ordered_known <- intersect(canonical_order, present_codes)
    extra_codes <- setdiff(present_codes, canonical_order)
    active_codes <- c(ordered_known, extra_codes)
  }
  if (length(active_codes) == 0) {
    stop("No matching indicator columns found in idx_map")
  }

  meta_catalog <- list(
    ke  = list(label = "PADU-KE",  full = "Konektivitas Ekologi"),
    hs  = list(label = "PADU-HS",  full = "Hidrologi & Sedimentasi"),
    kl  = list(label = "PADU-KL",  full = "Kawasan Lindung"),
    kh  = list(label = "PADU-KH",  full = "Komposisi Habitat"),
    kb  = list(label = "PADU-KB",  full = "Ketahanan Bencana"),
    rtm = list(label = "PADU-RTm", full = "Risiko dan Tekanan Kegiatan"),
    aks = list(label = "PADU-AKS", full = "Aksesibilitas Sosial-Ekonomi")
  )
  ind_meta <- lapply(active_codes, function(code) {
    entry <- meta_catalog[[code]]
    if (is.null(entry)) {
      list(key = code, label = paste0("PADU-", toupper(code)), full = toupper(code))
    } else {
      list(key = code, label = entry$label, full = entry$full)
    }
  })

  # Parse weights aligned with calculate_padu_index() per-pillar matching
  weights_df <- if (exists(".parse_padu_weights_df", mode = "function")) {
    .parse_padu_weights_df(padu_idx_weight)
  } else NULL
  raw_weights <- stats::setNames(rep(NA_real_, length(active_codes)), active_codes)
  if (!is.null(weights_df)) {
    raw_weights <- stats::setNames(
      weights_df$value[match(active_codes, weights_df$code)],
      active_codes
    )
  }

  safe_num <- function(x) {
    v <- suppressWarnings(as.numeric(x))
    if (length(v) != 1 || !is.finite(v)) NA_real_ else v
  }
  safe_chr <- function(x, default = "-") {
    v <- as.character(x)
    if (length(v) != 1 || is.na(v) || !nzchar(trimws(v))) default else trimws(v)
  }

  has_serasi <- "idx_serasi" %in% names(df) && any(is.finite(suppressWarnings(as.numeric(df$idx_serasi))))
  has_padan  <- has_serasi && ("idx_padan" %in% names(df) || "idx_padu_final" %in% names(df))

  col_map <- stats::setNames(idx_cols[match(active_codes, present_codes)], active_codes)
  w_list <- as.list(raw_weights)

  records <- lapply(seq_len(nrow(df)), function(i) {
    sc_vals <- lapply(active_codes, function(code) safe_num(df[[col_map[[code]]]][i]))
    names(sc_vals) <- active_codes
    s_val <- if ("idx_serasi" %in% names(df)) safe_num(df$idx_serasi[i]) else NA_real_

    list(
      id_pu = safe_chr(df[[id_col]][i], as.character(i)),
      RTRW = if ("RTRW" %in% names(df)) safe_chr(df$RTRW[i]) else "-",
      RZWP3K = if ("RZWP3K" %in% names(df)) safe_chr(df$RZWP3K[i]) else "-",
      fungsi = if ("fungsi" %in% names(df)) tolower(safe_chr(df$fungsi[i], "campuran")) else "campuran",
      idx_serasi = s_val,
      scores = sc_vals,
      weights = w_list
    )
  })

  payload_json <- jsonlite::toJSON(
    list(
      has_padan = isTRUE(has_padan),
      alpha = as.numeric(alpha),
      indicators = ind_meta,
      records = records
    ),
    auto_unbox = TRUE,
    na = "null"
  )

  uid <- sprintf("%s_%06d", format(Sys.time(), "%H%M%S"), sample.int(999999L, 1L))
  root_id <- paste0("laspur-radial-", uid)

  css_text <- sprintf(
    "#%1$s{font-family:system-ui,-apple-system,'Segoe UI',Roboto,sans-serif;font-size:14px;color:#0f172a;background:#fff;border:1px solid #e2e8f0;border-radius:12px;padding:18px;box-shadow:0 1px 3px rgba(15,23,42,.06);margin:16px 0;}
#%1$s .lp-hdr{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:10px;padding-bottom:12px;border-bottom:1px solid #e2e8f0;margin-bottom:14px;}
#%1$s .lp-ttl{margin:0;font-size:1rem;font-weight:700;}
#%1$s .lp-ctrls{display:flex;flex-wrap:wrap;align-items:center;gap:8px;}
#%1$s .lp-btn{padding:4px 9px;border:1px solid #cbd5e1;background:#fff;border-radius:6px;cursor:pointer;font-weight:600;color:#0f172a;}
#%1$s .lp-btn:hover{border-color:#0f766e;}
#%1$s select,#%1$s input{padding:4px 8px;border:1px solid #cbd5e1;border-radius:6px;background:#fff;color:#0f172a;font-size:.86rem;}
#%1$s .lp-tabs{display:inline-flex;border:1px solid #e2e8f0;border-radius:8px;padding:3px;background:#f1f5f9;}
#%1$s .lp-tab{border:0;background:transparent;padding:4px 11px;border-radius:6px;cursor:pointer;font-weight:600;color:#64748b;font-size:.84rem;}
#%1$s .lp-tab.active{background:#0f766e;color:#fff;}
#%1$s .lp-grid{display:grid;grid-template-columns:1.2fr .9fr;gap:18px;align-items:center;}
@media(max-width:760px){#%1$s .lp-grid{grid-template-columns:1fr;}}
#%1$s .lp-svg-wrap{display:flex;justify-content:center;position:relative;}
#%1$s svg{width:100%%;max-width:430px;height:auto;user-select:none;}
#%1$s .wedge-path{transition:opacity .15s ease;cursor:pointer;}
#%1$s .wedge-path:hover{filter:brightness(1.06);}
#%1$s .lp-panel{border:1px solid #e2e8f0;border-radius:10px;padding:12px;background:#f8fafc;margin-bottom:10px;}
#%1$s .lp-ptitle{display:flex;justify-content:space-between;align-items:center;font-weight:700;margin-bottom:4px;}
#%1$s .lp-badge{padding:2px 8px;border-radius:999px;font-size:.72rem;font-weight:700;text-transform:uppercase;}
#%1$s .lp-b-lindung{background:#d1fae5;color:#065f46;}
#%1$s .lp-b-budidaya{background:#fef3c7;color:#92400e;}
#%1$s .lp-b-campuran{background:#e0f2fe;color:#075985;}
#%1$s .lp-sgrid{display:grid;grid-template-columns:1fr 1fr;gap:5px 10px;margin-top:8px;padding-top:8px;border-top:1px solid #e2e8f0;font-variant-numeric:tabular-nums;font-size:.83rem;}
#%1$s .lp-muted{color:#64748b;}
#%1$s .lp-ramp{height:10px;flex:1;border-radius:4px;background:linear-gradient(90deg,#facc15 0%%,#7dd3fc 50%%,#1d4ed8 100%%);}
#%1$s .lp-lrow{display:flex;align-items:center;gap:8px;margin:7px 0;}
#%1$s .lp-lgrid{display:grid;grid-template-columns:1fr 1fr;gap:5px;font-size:.78rem;color:#64748b;}
#%1$s .lp-sw{display:inline-block;width:12px;height:10px;border-radius:2px;vertical-align:middle;margin-right:4px;}
#%1$s-tip{position:fixed;pointer-events:none;display:none;z-index:9999;background:#0f172a;color:#f8fafc;padding:7px 10px;border-radius:6px;font-size:.79rem;line-height:1.4;max-width:250px;box-shadow:0 6px 18px rgba(15,23,42,.22);}",
    root_id
  )

  js_template <- "(function(){
  var root = document.getElementById('__ROOT_ID__');
  if (!root) return;
  var payload = JSON.parse(root.getAttribute('data-laspur-payload'));
  var uid = '__UID__';
  var DATA = payload.records || [];
  var INDICATORS = payload.indicators || [];
  var ALPHA = Number(payload.alpha);
  var HAS_PADAN = Boolean(payload.has_padan);
  var MFL_KEYS = ['ke','hs','kl','kh','kb'];
  var MFB_KEYS = ['kb','rtm','aks'];
  var state = { idx: 0, mode: 'padu' };

  var svg = root.querySelector('.lp-svg');
  var sel = root.querySelector('.lp-select');
  var searchEl = root.querySelector('.lp-search');
  var prevBtn = root.querySelector('.lp-prev');
  var nextBtn = root.querySelector('.lp-next');
  var btnPadu = root.querySelector('.lp-btn-padu');
  var btnPadan = root.querySelector('.lp-btn-padan');
  var metaTitle = root.querySelector('.lp-mtitle');
  var metaFungsi = root.querySelector('.lp-mfungsi');
  var metaZones = root.querySelector('.lp-mzones');
  var metaScores = root.querySelector('.lp-mscores');
  var tip = document.getElementById('__ROOT_ID__-tip');

  if (!HAS_PADAN && btnPadan) { btnPadan.style.display = 'none'; }

  function computeComposites(pu) {
    var calcPillar = function(keys) {
      var present = INDICATORS.map(function(d){ return d.key; }).filter(function(k){ return keys.indexOf(k) >= 0; });
      if (present.length === 0) return { score: null, effW: {} };
      var allWPresent = present.every(function(k){
        var wv = pu.weights[k];
        return wv !== null && wv !== undefined && !isNaN(wv);
      });
      var rawTotal = allWPresent ? present.reduce(function(a, k){ return a + Number(pu.weights[k]); }, 0) : 0;
      var baseW = {};
      present.forEach(function(k){
        baseW[k] = (allWPresent && rawTotal > 0) ? Number(pu.weights[k]) : (1 / present.length);
      });

      var valid = present.filter(function(k){ return pu.scores[k] !== null && pu.scores[k] !== undefined && !isNaN(pu.scores[k]); });
      if (valid.length === 0) return { score: null, effW: {} };
      var wSum = valid.reduce(function(a, k){ return a + baseW[k]; }, 0);
      var effW = {};
      if (wSum <= 0) valid.forEach(function(k){ effW[k] = 1 / valid.length; });
      else valid.forEach(function(k){ effW[k] = baseW[k] / wSum; });
      var score = valid.reduce(function(a, k){ return a + effW[k] * Number(pu.scores[k]); }, 0);
      return { score: score, effW: effW };
    };
    var allKeys = INDICATORS.map(function(d){ return d.key; });
    var all = calcPillar(allKeys);
    var mfl = calcPillar(MFL_KEYS);
    var mfb = calcPillar(MFB_KEYS);

    var activeRes = all, activeLabel = 'Campuran (All)', activeKeys = allKeys;
    if (pu.fungsi === 'lindung' && mfl.score !== null) {
      activeRes = mfl; activeLabel = 'Lindung'; activeKeys = allKeys.filter(function(k){ return MFL_KEYS.indexOf(k) >= 0; });
    } else if (pu.fungsi === 'budidaya' && mfb.score !== null) {
      activeRes = mfb; activeLabel = 'Budidaya'; activeKeys = allKeys.filter(function(k){ return MFB_KEYS.indexOf(k) >= 0; });
    } else if (pu.fungsi !== 'campuran' && all.score !== null) {
      activeLabel = 'Fallback (All)';
    }

    var fin = activeRes.score;
    var padanV = (fin !== null && pu.idx_serasi !== null && pu.idx_serasi !== undefined && !isNaN(pu.idx_serasi))
      ? (ALPHA * Number(pu.idx_serasi) + (1 - ALPHA) * fin) : null;

    return {
      all: all.score, lindung: mfl.score, budidaya: mfb.score, idx_padu_final: fin, idx_padan: padanV,
      effW: activeRes.effW, activeLabel: activeLabel, activeKeys: activeKeys
    };
  }

  function scoreColor(val) {
    if (val === null || val === undefined || isNaN(val)) return '#94a3b8';
    var t = Math.max(0, Math.min(1, Number(val)));
    var stops = [[250, 204, 21], [125, 211, 252], [29, 78, 216]];
    var c0 = t <= 0.5 ? stops[0] : stops[1];
    var c1 = t <= 0.5 ? stops[1] : stops[2];
    var u  = t <= 0.5 ? (t / 0.5) : ((t - 0.5) / 0.5);
    return 'rgb(' + Math.round(c0[0] + (c1[0] - c0[0]) * u) + ',' + Math.round(c0[1] + (c1[1] - c0[1]) * u) + ',' + Math.round(c0[2] + (c1[2] - c0[2]) * u) + ')';
  }

  function polarToCartesian(cx, cy, r, angleDeg) {
    var rad = (angleDeg - 90) * Math.PI / 180;
    return [cx + r * Math.cos(rad), cy + r * Math.sin(rad)];
  }

  function sectorPath(cx, cy, r0, r1, a0, a1) {
    if ((a1 - a0) >= 359.99) a1 = a0 + 359.99;
    var large = (a1 - a0) > 180 ? 1 : 0;
    var p0 = polarToCartesian(cx, cy, r1, a0), p1 = polarToCartesian(cx, cy, r1, a1);
    var p2 = polarToCartesian(cx, cy, r0, a1), p3 = polarToCartesian(cx, cy, r0, a0);
    return 'M ' + p0[0] + ' ' + p0[1] + ' A ' + r1 + ' ' + r1 + ' 0 ' + large + ' 1 ' + p1[0] + ' ' + p1[1] +
           ' L ' + p2[0] + ' ' + p2[1] + ' A ' + r0 + ' ' + r0 + ' 0 ' + large + ' 0 ' + p3[0] + ' ' + p3[1] + ' Z';
  }

  function el(tag, attrs, text) {
    var node = document.createElementNS('http://www.w3.org/2000/svg', tag);
    if (attrs) Object.keys(attrs).forEach(function(k){ node.setAttribute(k, attrs[k]); });
    if (text !== undefined && text !== null) node.textContent = text;
    return node;
  }

  function arcTextPath(cx, cy, r, a0, a1, reverse) {
    var large = Math.abs(a1 - a0) > 180 ? 1 : 0;
    var s = polarToCartesian(cx, cy, r, reverse ? a1 : a0);
    var e = polarToCartesian(cx, cy, r, reverse ? a0 : a1);
    return 'M ' + s[0] + ' ' + s[1] + ' A ' + r + ' ' + r + ' 0 ' + large + ' ' + (reverse ? 0 : 1) + ' ' + e[0] + ' ' + e[1];
  }

  function addCurvedLabel(defs, id, cx, cy, r, a0, a1, label) {
    var mid = (a0 + a1) / 2;
    var reverse = (mid > 90 && mid < 270);
    defs.appendChild(el('path', { id: id, d: arcTextPath(cx, cy, r, a0, a1, reverse) }));
    var txt = el('text', { 'font-size':'8.5','font-weight':'700',fill:'#ffffff','dominant-baseline':'central','letter-spacing':'0.4','pointer-events':'none' });
    txt.appendChild(el('textPath', { href:'#' + id, startOffset:'50%', 'text-anchor':'middle' }, label));
    svg.appendChild(txt);
  }

  function attachTip(node, html) {
    node.addEventListener('mouseenter', function(){ tip.innerHTML = html; tip.style.display = 'block'; });
    node.addEventListener('mousemove', function(e){
      tip.style.left = Math.min(window.innerWidth - 260, e.clientX + 12) + 'px';
      tip.style.top  = Math.min(window.innerHeight - 100, e.clientY + 12) + 'px';
    });
    node.addEventListener('mouseleave', function(){ tip.style.display = 'none'; });
  }

  function fmt(v) { return (v === null || v === undefined || isNaN(v)) ? 'NA' : Number(v).toFixed(2); }

  function buildDefs(cx, cy, rPad, rMax) {
    var defs = el('defs');
    var grad = el('radialGradient', { id: 'pbRadialGrad-' + uid, gradientUnits: 'userSpaceOnUse', cx: cx, cy: cy, r: rMax });
    var p0 = (rPad / rMax) * 100, span = 100 - p0;
    [[0.00,'#facc15'],[0.50,'#7dd3fc'],[1.00,'#1d4ed8']].forEach(function(st){
      grad.appendChild(el('stop', { offset: (p0 + st[0] * span).toFixed(2) + '%', 'stop-color': st[1] }));
    });
    defs.appendChild(grad);

    var pat = el('pattern', { id: 'naStripePattern-' + uid, width: '6', height: '6', patternTransform: 'rotate(45 0 0)', patternUnits: 'userSpaceOnUse' });
    pat.appendChild(el('rect', { width: '6', height: '6', fill: 'rgba(148,163,184,0.10)' }));
    pat.appendChild(el('line', { x1:'0',y1:'0',x2:'0',y2:'6',stroke:'#94a3b8','stroke-width':'2','stroke-opacity':'0.55' }));
    defs.appendChild(pat);
    svg.appendChild(defs);
    return defs;
  }

  function drawSpoke(cx, cy, r0, r1, angleDeg) {
    var p0 = polarToCartesian(cx, cy, r0, angleDeg), p1 = polarToCartesian(cx, cy, r1, angleDeg);
    svg.appendChild(el('line', { x1:p0[0],y1:p0[1],x2:p1[0],y2:p1[1],stroke:'#475569','stroke-opacity':'0.35','stroke-width':'1' }));
  }

  function drawOuterWedge(cx, cy, rPad, rMax, a0, a1, val, isActive, tipHtml) {
    var isNA = val === null || val === undefined || isNaN(val);
    var rOut = isNA ? rMax : (rPad + Math.max(0.06, Number(val)) * (rMax - rPad));
    var wAttrs = {
      d: sectorPath(cx, cy, rPad, rOut, a0, a1),
      fill: isNA ? ('url(#naStripePattern-' + uid + ')') : ('url(#pbRadialGrad-' + uid + ')'),
      class: 'wedge-path'
    };
    if (isNA) {
      wAttrs.stroke = '#64748b'; wAttrs['stroke-dasharray'] = '4 3'; wAttrs['stroke-width'] = '1.1';
      wAttrs.opacity = isActive ? '0.95' : '0.5';
    } else if (!isActive) {
      wAttrs.opacity = '0.30'; wAttrs.stroke = '#64748b'; wAttrs['stroke-dasharray'] = '2 2';
    } else {
      wAttrs.opacity = '0.95'; wAttrs.stroke = '#ffffff'; wAttrs['stroke-width'] = '0.9';
    }
    var path = el('path', wAttrs);
    attachTip(path, tipHtml);
    svg.appendChild(path);
    return isNA;
  }

  function render() {
    if (DATA.length === 0) return;
    var pu = DATA[state.idx];
    var comp = computeComposites(pu);
    svg.innerHTML = '';

    var cx = 180, cy = 170, rCenter = 41, rSun0 = 45, rSun1 = 69, rPad = 74, rMax = 142;
    var defs = buildDefs(cx, cy, rPad, rMax);

    if (state.mode === 'padu') {
      var n = INDICATORS.length, step = 360 / n, gap = 2.6;
      var mflIdx = [], mfbIdx = [], bothIdx = [];
      INDICATORS.forEach(function(d, idx){
        var inMfl = MFL_KEYS.indexOf(d.key) >= 0;
        var inMfb = MFB_KEYS.indexOf(d.key) >= 0;
        if (inMfl && !inMfb) mflIdx.push(idx);
        else if (!inMfl && inMfb) mfbIdx.push(idx);
        else if (inMfl && inMfb) bothIdx.push(idx);
      });

      var mflOp = (pu.fungsi === 'budidaya' && comp.budidaya !== null) ? '0.38' : '0.92';
      var mfbOp = (pu.fungsi === 'lindung'  && comp.lindung  !== null) ? '0.38' : '0.92';

      if (mflIdx.length > 0) {
        var a0L = mflIdx[0] * step + gap / 2, a1L = (mflIdx[mflIdx.length - 1] + 1) * step - gap / 2;
        var nL = el('path', { d: sectorPath(cx, cy, rSun0, rSun1, a0L, a1L), fill: '#2e7d6b', opacity: mflOp, class: 'wedge-path' });
        attachTip(nL, '<b>Lindung</b><br/>Skor: ' + fmt(comp.lindung));
        svg.appendChild(nL);
        addCurvedLabel(defs, 'lbl-lin-' + uid, cx, cy, (rSun0 + rSun1) / 2, a0L, a1L, 'Lindung');
      }
      if (mfbIdx.length > 0) {
        var a0B = mfbIdx[0] * step + gap / 2, a1B = (mfbIdx[mfbIdx.length - 1] + 1) * step - gap / 2;
        var nB = el('path', { d: sectorPath(cx, cy, rSun0, rSun1, a0B, a1B), fill: '#d97706', opacity: mfbOp, class: 'wedge-path' });
        attachTip(nB, '<b>Budidaya</b><br/>Skor: ' + fmt(comp.budidaya));
        svg.appendChild(nB);
        addCurvedLabel(defs, 'lbl-bud-' + uid, cx, cy, (rSun0 + rSun1) / 2, a0B, a1B, 'Budidaya');
      }
      bothIdx.forEach(function(bi){
        var a0K = bi * step + gap / 2, a1K = (bi + 1) * step - gap / 2;
        var nK1 = el('path', { d: sectorPath(cx, cy, (rSun0 + rSun1) / 2 + 0.5, rSun1, a0K, a1K), fill: '#2e7d6b', opacity: mflOp, class: 'wedge-path' });
        var nK2 = el('path', { d: sectorPath(cx, cy, rSun0, (rSun0 + rSun1) / 2 - 0.5, a0K, a1K), fill: '#d97706', opacity: mfbOp, class: 'wedge-path' });
        var kTip = '<b>Irisan Lindung &amp; Budidaya (' + INDICATORS[bi].label + ')</b><br/>Lindung: ' + fmt(comp.lindung) + ' | Budidaya: ' + fmt(comp.budidaya);
        attachTip(nK1, kTip); attachTip(nK2, kTip);
        svg.appendChild(nK1); svg.appendChild(nK2);
      });

      INDICATORS.forEach(function(ind, i){
        drawSpoke(cx, cy, rSun0, rMax + 4, i * step);
        var a0 = i * step + gap / 2, a1 = (i + 1) * step - gap / 2;
        var val = pu.scores[ind.key];
        var isActive = comp.activeKeys.indexOf(ind.key) >= 0;
        var wPct = comp.effW[ind.key] ? ((comp.effW[ind.key] * 100).toFixed(1) + '%') : '0% (non-aktif/NA)';
        var isNA = val === null || val === undefined || isNaN(val);
        var stStr = isNA ? 'NA (dikecualikan)' : (isActive ? 'Aktif dalam bobot' : 'Tidak masuk bobot aktif');
        drawOuterWedge(cx, cy, rPad, rMax, a0, a1, val, isActive,
          '<b>' + ind.label + '</b> — ' + ind.full + '<br/>Nilai: <b>' + fmt(val) + '</b><br/>Bobot efektif: ' + wPct + '<br/>Status: ' + stStr);

        var tPos = polarToCartesian(cx, cy, rMax + 15, (a0 + a1) / 2);
        svg.appendChild(el('text', {
          x: tPos[0], y: tPos[1] + 3, 'font-size':'9.5', 'font-weight': isActive ? '700' : '500',
          fill:'#0f172a', opacity: isActive ? '0.95' : '0.5', 'text-anchor':'middle'
        }, ind.label.replace('PADU-', '') + (isNA ? ' (NA)' : '')));
      });
    } else {
      var serasiDeg = ALPHA * 360, paduDeg = 360 - serasiDeg, gapP = (ALPHA > 0 && ALPHA < 1) ? 3 : 0.4;
      if (ALPHA > 0 && ALPHA < 1) {
        drawSpoke(cx, cy, rSun0, rMax + 4, 0);
        drawSpoke(cx, cy, rSun0, rMax + 4, serasiDeg);
      }

      if (serasiDeg > 1) {
        var a0S = gapP / 2, a1S = serasiDeg - gapP / 2;
        var sArc = el('path', { d: sectorPath(cx, cy, rSun0, rSun1, a0S, a1S), fill: '#0f766e', opacity: '0.92', class: 'wedge-path' });
        attachTip(sArc, '<b>SERASI (&alpha; = ' + (ALPHA * 100).toFixed(0) + '%)</b><br/>idx_serasi: <b>' + fmt(pu.idx_serasi) + '</b>');
        svg.appendChild(sArc);
        if (serasiDeg >= 25) addCurvedLabel(defs, 'lbl-ser-' + uid, cx, cy, (rSun0 + rSun1) / 2, a0S, a1S, 'SERASI');

        var serVal = pu.idx_serasi;
        drawOuterWedge(cx, cy, rPad, rMax, a0S, a1S, serVal, true,
          '<b>Indeks SERASI</b><br/>' + pu.RTRW + ' &times; ' + pu.RZWP3K + '<br/>Nilai: <b>' + fmt(serVal) + '</b> (&alpha; = ' + (ALPHA * 100).toFixed(0) + '%)');
        var stPos = polarToCartesian(cx, cy, rMax + 15, serasiDeg / 2);
        svg.appendChild(el('text', { x: stPos[0], y: stPos[1] + 3, 'font-size':'9.5', 'font-weight':'700', fill:'#0f172a', 'text-anchor':'middle' }, 'SERASI (' + fmt(serVal) + ')'));
      }

      if (paduDeg > 1) {
        var a0P = serasiDeg + gapP / 2, a1P = 360 - gapP / 2;
        var pArc = el('path', { d: sectorPath(cx, cy, rSun0, rSun1, a0P, a1P), fill: '#1d4ed8', opacity: '0.92', class: 'wedge-path' });
        attachTip(pArc, '<b>PADU (1&minus;&alpha; = ' + ((1 - ALPHA) * 100).toFixed(0) + '%)</b><br/>idx_padu_final: <b>' + fmt(comp.idx_padu_final) + '</b><br/>Pilar: ' + comp.activeLabel);
        svg.appendChild(pArc);
        if (paduDeg >= 25) addCurvedLabel(defs, 'lbl-pad-' + uid, cx, cy, (rSun0 + rSun1) / 2, a0P, a1P, 'PADU');

        var contribInds = INDICATORS.filter(function(d){
          return comp.activeKeys.indexOf(d.key) >= 0 && (comp.effW[d.key] || 0) > 0;
        });
        var availDeg = paduDeg - gapP;
        if (contribInds.length === 0) {
          drawOuterWedge(cx, cy, rPad, rMax, a0P, a1P, null, true, '<b>PADU</b><br/>Seluruh indikator aktif bernilai NA');
          var naPos = polarToCartesian(cx, cy, rMax + 15, serasiDeg + paduDeg / 2);
          svg.appendChild(el('text', { x: naPos[0], y: naPos[1] + 3, 'font-size':'9.5', 'font-weight':'700', fill:'#0f172a', 'text-anchor':'middle' }, 'PADU (NA)'));
        } else {
          var cursor = a0P;
          var totalShare = contribInds.reduce(function(acc, d){ return acc + comp.effW[d.key]; }, 0);
          contribInds.forEach(function(ind, idx){
            if (idx > 0) drawSpoke(cx, cy, rPad, rMax + 4, cursor);
            var span = availDeg * (comp.effW[ind.key] / totalShare);
            var pad = Math.min(0.9, span * 0.15);
            var a0 = cursor + pad, a1 = cursor + span - pad;
            cursor += span;

            var val = pu.scores[ind.key];
            var pShare = ((1 - ALPHA) * comp.effW[ind.key] * 100).toFixed(1) + '%';
            drawOuterWedge(cx, cy, rPad, rMax, a0, a1, val, true,
              '<b>' + ind.label + '</b> — ' + ind.full + '<br/>Nilai: <b>' + fmt(val) + '</b><br/>Kontribusi ke PADAN: ' + pShare);
            var tPos = polarToCartesian(cx, cy, rMax + 15, (a0 + a1) / 2);
            svg.appendChild(el('text', { x: tPos[0], y: tPos[1] + 3, 'font-size':'9', 'font-weight':'700', fill:'#0f172a', 'text-anchor':'middle' }, ind.label.replace('PADU-', '')));
          });
        }
      }
    }

    // Foreground 0-1 concentric rings and axis labels
    [0, 0.25, 0.5, 0.75, 1.0].forEach(function(lvl){
      var rr = rPad + lvl * (rMax - rPad);
      if (lvl > 0) {
        svg.appendChild(el('circle', {
          cx: cx, cy: cy, r: rr, fill: 'none', 'pointer-events': 'none', stroke: '#475569',
          'stroke-opacity': lvl === 1.0 ? '0.4' : '0.25',
          'stroke-dasharray': lvl === 1.0 ? 'none' : '3 3', 'stroke-width': '1'
        }));
      }
      var lPos = polarToCartesian(cx, cy, rr, 12);
      svg.appendChild(el('text', {
        x: lPos[0], y: lPos[1] + 3, 'font-size':'8.5', 'font-weight':'700',
        fill:'#0f172a', stroke:'#ffffff', 'stroke-width':'2.4', 'paint-order':'stroke',
        'stroke-opacity':'0.9', 'text-anchor':'middle', 'pointer-events':'none'
      }, lvl === 0 ? '0' : (lvl === 1 ? '1' : lvl.toFixed(2))));
    });

    var mainScore = state.mode === 'padu' ? comp.idx_padu_final : comp.idx_padan;
    svg.appendChild(el('circle', { cx: cx, cy: cy, r: rCenter, fill: '#ffffff', stroke: scoreColor(mainScore), 'stroke-width': '3.5' }));
    svg.appendChild(el('text', { x: cx, y: cy - 13, 'font-size':'8.5', fill:'#64748b', 'text-anchor':'middle', 'font-weight':'700' }, state.mode === 'padu' ? 'PADU' : 'PADAN'));
    svg.appendChild(el('text', { x: cx, y: cy + 4,  'font-size':'16.5', fill:'#0f172a', 'text-anchor':'middle', 'font-weight':'800' }, fmt(mainScore)));
    svg.appendChild(el('text', { x: cx, y: cy + 16, 'font-size':'7.5', fill:'#475569', 'text-anchor':'middle', 'font-weight':'700' }, 'id_pu ' + pu.id_pu));
    svg.appendChild(el('text', { x: cx, y: cy + 26, 'font-size':'7.5', fill:'#64748b', 'text-anchor':'middle' }, String(pu.fungsi || '').toUpperCase()));

    metaTitle.textContent = 'Planning Unit #' + pu.id_pu;
    metaFungsi.textContent = pu.fungsi;
    var fCls = (pu.fungsi === 'lindung' || pu.fungsi === 'budidaya' || pu.fungsi === 'campuran') ? pu.fungsi : 'campuran';
    metaFungsi.className = 'lp-badge lp-b-' + fCls;
    metaZones.textContent = pu.RTRW + ' ' + String.fromCharCode(215) + ' ' + pu.RZWP3K;
    metaScores.innerHTML =
      '<div><span class=\"lp-muted\">PADU Lindung:</span> <b>' + fmt(comp.lindung) + '</b></div>' +
      '<div><span class=\"lp-muted\">PADU Budidaya:</span> <b>' + fmt(comp.budidaya) + '</b></div>' +
      '<div><span class=\"lp-muted\">PADU All:</span> <b>' + fmt(comp.all) + '</b></div>' +
      '<div><span class=\"lp-muted\">PADU Final:</span> <b>' + fmt(comp.idx_padu_final) + '</b></div>' +
      '<div><span class=\"lp-muted\">SERASI:</span> <b>' + fmt(pu.idx_serasi) + '</b></div>' +
      '<div><span class=\"lp-muted\">PADAN:</span> <b>' + fmt(comp.idx_padan) + '</b></div>';

    btnPadu.classList.toggle('active', state.mode === 'padu');
    if (btnPadan) btnPadan.classList.toggle('active', state.mode === 'padan');
  }

  function populateSelect(filterText) {
    var q = String(filterText || '').trim().toLowerCase();
    sel.innerHTML = '';
    DATA.forEach(function(d, i){
      if (q && String(d.id_pu).toLowerCase().indexOf(q) < 0 && String(d.fungsi).toLowerCase().indexOf(q) < 0) return;
      var opt = document.createElement('option');
      opt.value = i; opt.textContent = 'id_pu ' + d.id_pu + ' (' + d.fungsi + ')';
      sel.appendChild(opt);
    });
    if (sel.options.length > 0) {
      var found = false;
      for (var k = 0; k < sel.options.length; k++) {
        if (Number(sel.options[k].value) === state.idx) { found = true; break; }
      }
      if (!found) state.idx = Number(sel.options[0].value);
      sel.value = state.idx;
    }
    render();
  }

  if (searchEl) searchEl.addEventListener('input', function(e){ populateSelect(e.target.value); });
  sel.addEventListener('change', function(e){ state.idx = Number(e.target.value); render(); });
  prevBtn.addEventListener('click', function(){
    if (DATA.length === 0) return;
    state.idx = (state.idx - 1 + DATA.length) % DATA.length; sel.value = state.idx; render();
  });
  nextBtn.addEventListener('click', function(){
    if (DATA.length === 0) return;
    state.idx = (state.idx + 1) % DATA.length; sel.value = state.idx; render();
  });
  btnPadu.addEventListener('click', function(){ state.mode = 'padu'; render(); });
  if (btnPadan) btnPadan.addEventListener('click', function(){ if (HAS_PADAN) { state.mode = 'padan'; render(); } });

  populateSelect('');
})();"
  js_text <- gsub("__ROOT_ID__", root_id, js_template, fixed = TRUE)
  js_text <- gsub("__UID__", uid, js_text, fixed = TRUE)

  widget <- htmltools::tagList(
    htmltools::tags$style(htmltools::HTML(css_text)),
    htmltools::tags$div(
      id = root_id,
      `data-laspur-payload` = payload_json,
      htmltools::tags$div(
        class = "lp-hdr",
        htmltools::tags$div(
          htmltools::tags$h4(class = "lp-ttl", title),
          htmltools::tags$div(
            class = "lp-muted", style = "font-size:.82rem;",
            htmltools::HTML("Planetary Boundaries (Kuning 0 &rarr; Biru 1, garis arsir = NA)")
          )
        ),
        htmltools::tags$div(
          class = "lp-ctrls",
          htmltools::tags$input(type = "text", class = "lp-search", placeholder = "Cari id_pu...", style = "width:105px;"),
          htmltools::tags$button(type = "button", class = "lp-btn lp-prev", title = "id_pu sebelumnya", htmltools::HTML("&#9664;")),
          htmltools::tags$select(class = "lp-select"),
          htmltools::tags$button(type = "button", class = "lp-btn lp-next", title = "id_pu berikutnya", htmltools::HTML("&#9654;")),
          htmltools::tags$div(
            class = "lp-tabs",
            htmltools::tags$button(type = "button", class = "lp-tab lp-btn-padu active", "PADU"),
            htmltools::tags$button(
              type = "button",
              class = "lp-tab lp-btn-padan",
              paste0("PADAN (", intToUtf8(0x03b1), "=", format(alpha, trim = TRUE), ")")
            )
          )
        )
      ),
      htmltools::tags$div(
        class = "lp-grid",
        htmltools::tags$div(
          class = "lp-svg-wrap",
          htmltools::tags$svg(class = "lp-svg", viewBox = "0 0 360 340")
        ),
        htmltools::tags$div(
          htmltools::tags$div(
            class = "lp-panel",
            htmltools::tags$div(
              class = "lp-ptitle",
              htmltools::tags$span(class = "lp-mtitle", "Planning Unit"),
              htmltools::tags$span(class = "lp-badge lp-mfungsi", "-")
            ),
            htmltools::tags$div(class = "lp-muted lp-mzones", style = "font-size:.83rem;"),
            htmltools::tags$div(class = "lp-sgrid lp-mscores")
          ),
          htmltools::tags$div(
            class = "lp-panel",
            htmltools::tags$div(style = "font-weight:700;margin-bottom:4px;", "Gradien Radial & Simbol"),
            htmltools::tags$div(
              class = "lp-lrow",
              htmltools::tags$span(class = "lp-muted", "0.0"),
              htmltools::tags$div(class = "lp-ramp"),
              htmltools::tags$span(class = "lp-muted", "1.0")
            ),
            htmltools::tags$div(
              class = "lp-lgrid",
              htmltools::tags$div(htmltools::tags$span(class = "lp-sw", style = "background:#2e7d6b;"), "Lindung"),
              htmltools::tags$div(htmltools::tags$span(class = "lp-sw", style = "background:#d97706;"), "Budidaya"),
              htmltools::tags$div(
                htmltools::tags$span(
                  class = "lp-sw",
                  style = "border:1px dashed #64748b;background:repeating-linear-gradient(45deg,rgba(148,163,184,0.45) 0 2px,transparent 2px 4px);"
                ),
                "NA (Dikecualikan)"
              ),
              htmltools::tags$div(
                htmltools::tags$span(
                  class = "lp-sw",
                  style = "background:linear-gradient(90deg,#facc15,#1d4ed8);opacity:0.4;border:1px dashed #64748b;"
                ),
                "Non-aktif (fungsi)"
              )
            )
          )
        )
      )
    ),
    htmltools::tags$div(id = paste0(root_id, "-tip")),
    htmltools::tags$script(htmltools::HTML(js_text))
  )

  htmltools::browsable(widget)
}

#' Export Per-Group Spatial Diagnostic Maps with Inset, North Arrow, and Grey Basemap
#'
#' @description
#' Exports one PNG map per `id_group` from a multilayer SERASI object (`adj_full`)
#' into `out_dir`. Each map includes a clean grey basemap (Esri.WorldGrayCanvas
#' when available, with light-grey canvas fallback), a top-right inset locator
#' against the full RTRW + RZWP3K extent, a top-left north arrow, and a compact
#' multi-column `id_pu` legend on the right.
#'
#' @param adj_full Multilayer list (`features`, `pairs`, optional `shared_lines`).
#' @param eval_units_sf Optional `sf` of `eval_units` (when available for filtered groups).
#' @param out_dir Output directory path for PNG files.
#' @param use_basemap Logical; if `TRUE`, attempts `.get_esri_gray_basemap()`.
#' @param verbose Logical; print progress messages.
#'
#' @return Invisibly returns a character vector of written PNG file paths.
#' @export
write_id_group_maps <- function(adj_full,
                                eval_units_sf = NULL,
                                out_dir,
                                rtrw_full = NULL,
                                rzwp3k_full = NULL,
                                use_basemap = TRUE,
                                verbose = TRUE) {
  stopifnot(is.list(adj_full), all(c("features", "pairs") %in% names(adj_full)))
  out_dir <- gsub("([^:])/+", "\\1/", sub("[/\\\\]+$", "", out_dir))
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(out_dir)) stop("Cannot create output directory: ", out_dir)

  pairs_df <- adj_full$pairs
  feats_sf <- adj_full$features
  lines_sf <- adj_full$shared_lines

  if (nrow(pairs_df) == 0L || nrow(feats_sf) == 0L) {
    if (isTRUE(verbose)) message("[write_id_group_maps] Tidak ada data untuk diplot.")
    return(invisible(character(0)))
  }

  # Transform to Web Mercator (3857) if basemap requested, else keep metric CRS
  use_bm <- isTRUE(use_basemap) && exists(".get_esri_gray_basemap", mode = "function") &&
    requireNamespace("maptiles", quietly = TRUE) && requireNamespace("tidyterra", quietly = TRUE)
  target_crs <- if (use_bm) sf::st_crs(3857) else sf::st_crs(feats_sf)

  if (sf::st_crs(feats_sf) != target_crs) feats_sf <- sf::st_transform(feats_sf, target_crs)
  if (!is.null(lines_sf) && nrow(lines_sf) > 0L && sf::st_crs(lines_sf) != target_crs) {
    lines_sf <- sf::st_transform(lines_sf, target_crs)
  }
  if (!is.null(eval_units_sf) && nrow(eval_units_sf) > 0L && sf::st_crs(eval_units_sf) != target_crs) {
    eval_units_sf <- sf::st_transform(eval_units_sf, target_crs)
  }

  # Pre-dissolve & simplify full extent once per source (RTRW / RZWP3K) for clean, fast inset rendering
  dissolve_source <- function(sf_obj, src_name) {
    g <- sf::st_geometry(sf::st_zm(sf_obj, drop = TRUE, what = "ZM"))
    if (sf::st_crs(g) != target_crs) g <- sf::st_transform(g, target_crs)
    g <- suppressWarnings(sf::st_simplify(g, dTolerance = 500, preserveTopology = TRUE))
    g <- suppressWarnings(sf::st_make_valid(g))
    u <- suppressWarnings(sf::st_union(g))
    sf::st_sf(source = src_name, geometry = sf::st_sfc(u, crs = target_crs))
  }

  inset_parts <- list()
  if (!is.null(rtrw_full) && inherits(rtrw_full, "sf") && nrow(rtrw_full) > 0L) {
    inset_parts <- c(inset_parts, list(dissolve_source(rtrw_full, "RTRW")))
  }
  if (!is.null(rzwp3k_full) && inherits(rzwp3k_full, "sf") && nrow(rzwp3k_full) > 0L) {
    inset_parts <- c(inset_parts, list(dissolve_source(rzwp3k_full, "RZWP3K")))
  }
  if (length(inset_parts) == 0L) {
    for (src_nm in unique(feats_sf$source)) {
      inset_parts <- c(inset_parts, list(dissolve_source(feats_sf[feats_sf$source == src_nm, , drop = FALSE], src_nm)))
    }
  }
  feats_inset <- dplyr::bind_rows(inset_parts)
  full_bb <- sf::st_bbox(feats_inset)
  pad_full_x <- max(1, (full_bb[["xmax"]] - full_bb[["xmin"]]) * 0.04)
  pad_full_y <- max(1, (full_bb[["ymax"]] - full_bb[["ymin"]]) * 0.04)

  # Pure-grid north arrow grob (zero external package dependency)
  north_arrow_grob <- grid::grobTree(
    grid::polygonGrob(
      x = grid::unit(c(0.5, 0.25, 0.5), "npc"),
      y = grid::unit(c(0.85, 0.20, 0.35), "npc"),
      gp = grid::gpar(fill = "#1E293B", col = "#1E293B", lwd = 0.8)
    ),
    grid::polygonGrob(
      x = grid::unit(c(0.5, 0.75, 0.5), "npc"),
      y = grid::unit(c(0.85, 0.20, 0.35), "npc"),
      gp = grid::gpar(fill = "#FFFFFF", col = "#1E293B", lwd = 0.8)
    ),
    grid::textGrob(
      label = "N",
      x = grid::unit(0.5, "npc"),
      y = grid::unit(0.93, "npc"),
      gp = grid::gpar(fontsize = 9, fontface = "bold", col = "#1E293B")
    )
  )

  groups <- sort(unique(pairs_df$id_group))
  out_paths <- character(0)

  for (idx in seq_along(groups)) {
    g <- groups[idx]
    grp_pairs <- pairs_df[pairs_df$id_group == g, , drop = FALSE]
    feat_ids  <- unique(c(grp_pairs$id_rtrw, grp_pairs$id_rzwp3k))
    grp_feats <- feats_sf[feats_sf$id %in% feat_ids, , drop = FALSE]
    if (nrow(grp_feats) == 0L) next

    grp_eval <- if (!is.null(eval_units_sf) && nrow(eval_units_sf) > 0L) {
      eval_units_sf[eval_units_sf$id_group == g, , drop = FALSE]
    } else NULL

    grp_lines <- if (!is.null(lines_sf) && nrow(lines_sf) > 0L) {
      lines_sf[lines_sf$id_pu %in% grp_pairs$id_pu, , drop = FALSE]
    } else NULL

    bb <- sf::st_bbox(grp_feats)
    dx <- max(100, bb[["xmax"]] - bb[["xmin"]])
    dy <- max(100, bb[["ymax"]] - bb[["ymin"]])
    xr <- c(bb[["xmin"]] - 0.12 * dx, bb[["xmax"]] + 0.12 * dx)
    yr <- c(bb[["ymin"]] - 0.12 * dy, bb[["ymax"]] + 0.12 * dy)

    bm_layer <- if (use_bm) {
      bbox_sfc <- sf::st_as_sfc(sf::st_bbox(c(xmin = xr[1], ymin = yr[1], xmax = xr[2], ymax = yr[2]), crs = target_crs))
      is_placeholder_tile <- function(r) {
        vals <- terra::spatSample(r, size = min(2000L, terra::ncell(r)), method = "regular", na.rm = TRUE)
        if (nrow(vals) == 0L || ncol(vals) < 3L) return(TRUE)
        mean(vals[[1]] == 204 & vals[[2]] == 204 & vals[[3]] == 204, na.rm = TRUE) > 0.70
      }
      tryCatch({
        z_est <- max(8L, min(15L, as.integer(round(log2(40075016 / max(dx, dy))))))
        tiles <- maptiles::get_tiles(x = bbox_sfc, provider = "Esri.WorldGrayCanvas", zoom = z_est, crop = TRUE, project = TRUE)
        if (is_placeholder_tile(tiles) && z_est > 13L) {
          tiles <- maptiles::get_tiles(x = bbox_sfc, provider = "Esri.WorldGrayCanvas", zoom = 13L, crop = TRUE, project = TRUE)
        }
        if (is_placeholder_tile(tiles)) NULL else tidyterra::geom_spatraster_rgb(data = tiles)
      }, error = function(e) NULL)
    } else NULL

    p <- ggplot2::ggplot()
    if (!is.null(bm_layer)) p <- p + bm_layer

    p <- p +
      ggplot2::geom_sf(
        data = grp_feats,
        ggplot2::aes(fill = source),
        alpha = 0.25, color = "#475569", linewidth = 0.35
      ) +
      ggplot2::scale_fill_manual(
        name = "Keterangan",
        values = c(RTRW = "#F59E0B", RZWP3K = "#0EA5E9")
      )

    if (!is.null(grp_eval) && nrow(grp_eval) > 0L) {
      p <- p + ggplot2::geom_sf(
        data = grp_eval,
        ggplot2::aes(color = factor(id_pu)),
        fill = NA, linewidth = 0.9
      )
    }

    eval_ids     <- if (!is.null(grp_eval) && nrow(grp_eval) > 0L) unique(grp_eval$id_pu) else character(0)
    non_eval_ids <- setdiff(as.character(grp_pairs$id_pu), as.character(eval_ids))

    format_id_ranges <- function(ids_chr) {
      if (length(ids_chr) == 0L) return("")
      nums <- suppressWarnings(as.integer(ids_chr))
      if (anyNA(nums)) return(paste(sort(unique(ids_chr)), collapse = ", "))
      nums <- sort(unique(nums))
      splits <- cumsum(c(1L, diff(nums) != 1L))
      runs <- split(nums, splits)
      vapply(runs, function(r) {
        if (length(r) >= 2L) sprintf("%d-%d", r[1], r[length(r)]) else as.character(r[1])
      }, character(1)) |> paste(collapse = ", ")
    }

    n_eval <- length(eval_ids)
    rows_per_col <- max(22L, min(60L, as.integer(ceiling(max(1L, n_eval) / 8L))))
    ncol_leg <- max(1L, min(10L, as.integer(ceiling(max(1L, n_eval) / rows_per_col))))
    actual_rows <- as.integer(ceiling(max(1L, n_eval) / ncol_leg))
    leg_text_sz <- if (n_eval > 150L) 6.5 else 8
    leg_key_cm  <- if (n_eval > 150L) 0.25 else 0.35

    # Inset locator map (full RTRW + RZWP3K extent + red highlight box)
    hl_box <- data.frame(
      xmin = bb[["xmin"]] - max(dx * 0.05, pad_full_x * 0.4),
      xmax = bb[["xmax"]] + max(dx * 0.05, pad_full_x * 0.4),
      ymin = bb[["ymin"]] - max(dy * 0.05, pad_full_y * 0.4),
      ymax = bb[["ymax"]] + max(dy * 0.05, pad_full_y * 0.4)
    )
    p_inset <- ggplot2::ggplot() +
      ggplot2::geom_sf(
        data = feats_inset,
        ggplot2::aes(fill = source),
        alpha = 0.45, color = NA,
        show.legend = FALSE
      ) +
      ggplot2::scale_fill_manual(values = c(RTRW = "#F59E0B", RZWP3K = "#0EA5E9")) +
      ggplot2::geom_rect(
        data = hl_box,
        ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
        fill = "#DC2626", alpha = 0.25, color = "#DC2626", linewidth = 0.7
      ) +
      ggplot2::coord_sf(
        xlim = c(full_bb[["xmin"]] - pad_full_x, full_bb[["xmax"]] + pad_full_x),
        ylim = c(full_bb[["ymin"]] - pad_full_y, full_bb[["ymax"]] + pad_full_y),
        expand = FALSE
      ) +
      ggplot2::theme_void() +
      ggplot2::theme(
        panel.background = ggplot2::element_rect(fill = "#FFFFFF", color = "#475569", linewidth = 0.6),
        plot.margin = ggplot2::margin(1, 1, 1, 1)
      )

    n_total <- nrow(grp_pairs)
    n_non_eval <- length(unique(non_eval_ids))
    w_in <- min(20, max(10, 8.2 + ncol_leg * 0.95))
    panel_w_in <- max(6, w_in - 1.5 - ncol_leg * 0.95)
    cap_wrap_w <- max(85L, as.integer(round(panel_w_in * 19)))
    cap_txt <- if (n_non_eval > 0L) {
      paste(strwrap(sprintf("Daftar pasangan (ID PU) yang tidak dilibatkan dalam analisis (%d): %s",
                            n_non_eval, format_id_ranges(non_eval_ids)),
                    width = cap_wrap_w), collapse = "\n")
    } else NULL
    n_cap_lines <- if (is.null(cap_txt)) 0L else length(strsplit(cap_txt, "\n", fixed = TRUE)[[1]])

    inset_grob <- grid::grobTree(
      grid::grobTree(
        ggplot2::ggplotGrob(p_inset),
        vp = grid::viewport(x = 0.985, y = 0.985, width = 0.25, height = 0.25, just = c("right", "top"))
      )
    )
    na_grob <- grid::grobTree(
      grid::grobTree(
        north_arrow_grob,
        vp = grid::viewport(x = 0.02, y = 0.98, width = 0.055, height = 0.10, just = c("left", "top"))
      )
    )

    p <- p +
      ggplot2::annotation_custom(grob = inset_grob, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
      ggplot2::annotation_custom(grob = na_grob,    xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
      ggplot2::coord_sf(xlim = xr, ylim = yr, expand = FALSE) +
      ggplot2::guides(
        fill  = ggplot2::guide_legend(order = 1, ncol = 1),
        color = ggplot2::guide_legend(order = 2, ncol = ncol_leg, override.aes = list(fill = NA))
      ) +
      ggplot2::labs(
        title    = sprintf("Peta Sebaran Lokasi Pasangan Bertetangga Grup %s", g),
        subtitle = sprintf("Total pasangan: %d | Total pasangan yang dilibatkan dalam analisis: %d", n_total, n_eval),
        caption  = cap_txt,
        color    = sprintf("Area analisis per ID PU (%d)", n_eval)
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        panel.background      = ggplot2::element_rect(fill = "#F1F5F9", color = NA),
        legend.position       = "right",
        legend.key.size       = grid::unit(leg_key_cm, "cm"),
        legend.text           = ggplot2::element_text(size = leg_text_sz),
        legend.title          = ggplot2::element_text(size = 9, face = "bold"),
        plot.caption.position = "panel",
        plot.caption          = ggplot2::element_text(hjust = 0, size = 7.5, color = "#475569")
      )

    fname <- file.path(out_dir, sprintf("group_map_%s.png", g))
    if (file.exists(fname)) try(unlink(fname), silent = TRUE)
    h_in <- min(28, max(7, 2.5 + actual_rows * 0.19) + n_cap_lines * 0.16)
    ggplot2::ggsave(fname, plot = p, width = w_in, height = h_in, dpi = 150, bg = "white", limitsize = FALSE)
    if (isTRUE(verbose)) {
      message(sprintf("[%d/%d] Wrote %s (%.0fx%.0f, %d pairs)",
                      idx, length(groups), basename(fname), w_in * 150, h_in * 150, nrow(grp_pairs)))
    }
    out_paths <- c(out_paths, fname)
  }

  if (isTRUE(verbose)) message(sprintf("[write_id_group_maps] %d peta grup tersimpan di: %s", length(out_paths), out_dir))
  invisible(out_paths)
}

#' Fetch an Esri.WorldGrayCanvas basemap layer for a bounding box in EPSG:3857
#' @keywords internal
.fetch_basemap_layer <- function(xr, yr, crs, max_zoom = 15L) {
  if (!requireNamespace("maptiles", quietly = TRUE) || !requireNamespace("tidyterra", quietly = TRUE)) {
    return(NULL)
  }
  dx <- max(100, diff(xr))
  dy <- max(100, diff(yr))
  bbox_sfc <- sf::st_as_sfc(sf::st_bbox(c(xmin = xr[1], ymin = yr[1], xmax = xr[2], ymax = yr[2]), crs = crs))
  if (sf::st_crs(bbox_sfc) != sf::st_crs(3857)) {
    bbox_sfc <- sf::st_transform(bbox_sfc, 3857)
  }
  bb_3857 <- sf::st_bbox(bbox_sfc)
  span_m <- max(bb_3857[["xmax"]] - bb_3857[["xmin"]], bb_3857[["ymax"]] - bb_3857[["ymin"]])

  is_placeholder_tile <- function(r) {
    vals <- terra::spatSample(r, size = min(2000L, terra::ncell(r)), method = "regular", na.rm = TRUE)
    if (nrow(vals) == 0L || ncol(vals) < 3L) return(TRUE)
    mean(vals[[1]] == 204 & vals[[2]] == 204 & vals[[3]] == 204, na.rm = TRUE) > 0.70
  }

  tryCatch({
    z_est <- max(6L, min(as.integer(max_zoom), as.integer(round(log2(40075016 / max(200, span_m))))))
    tiles <- maptiles::get_tiles(x = bbox_sfc, provider = "Esri.WorldGrayCanvas", zoom = z_est, crop = TRUE, project = TRUE)
    if (is_placeholder_tile(tiles) && z_est > 13L) {
      tiles <- maptiles::get_tiles(x = bbox_sfc, provider = "Esri.WorldGrayCanvas", zoom = 13L, crop = TRUE, project = TRUE)
    }
    if (is_placeholder_tile(tiles)) {
      tiles <- maptiles::get_tiles(x = bbox_sfc, provider = "OpenStreetMap", zoom = min(16L, z_est), crop = TRUE, project = TRUE)
    }
    if (is_placeholder_tile(tiles)) NULL else tidyterra::geom_spatraster_rgb(data = tiles)
  }, error = function(e) NULL)
}

#' Render a zoomed map thumbnail showing only the target id_pu feature with basemap
#' @keywords internal
.render_pu_only_map <- function(focus_sf,
                                fill_color,
                                xr,
                                yr,
                                hl_box,
                                out_png,
                                bm_layer = NULL,
                                dpi = 150) {
  if (is.null(focus_sf) || nrow(focus_sf) == 0L) {
    p <- ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0.5, y = 0.5, label = "Data tidak tersedia", size = 3.5, color = "#64748B") +
      ggplot2::theme_void() +
      ggplot2::theme(panel.background = ggplot2::element_rect(fill = "#F8FAFC", color = "#CBD5E1"))
    ggplot2::ggsave(out_png, plot = p, width = 2.8, height = 2.5, dpi = dpi, bg = "white")
    return(out_png)
  }

  if (!is.null(bm_layer)) {
    focus_plot <- sf::st_transform(focus_sf, 3857)
    hl_sfc     <- sf::st_transform(
      sf::st_as_sfc(sf::st_bbox(c(xmin = hl_box$xmin, ymin = hl_box$ymin, xmax = hl_box$xmax, ymax = hl_box$ymax), crs = sf::st_crs(focus_sf))),
      3857
    )
    vp_bb <- sf::st_bbox(sf::st_transform(
      sf::st_as_sfc(sf::st_bbox(c(xmin = xr[1], ymin = yr[1], xmax = xr[2], ymax = yr[2]), crs = sf::st_crs(focus_sf))),
      3857
    ))
    hl_bb <- sf::st_bbox(hl_sfc)
    hl_df <- data.frame(xmin = hl_bb[["xmin"]], xmax = hl_bb[["xmax"]], ymin = hl_bb[["ymin"]], ymax = hl_bb[["ymax"]])
    xr_p <- c(vp_bb[["xmin"]], vp_bb[["xmax"]])
    yr_p <- c(vp_bb[["ymin"]], vp_bb[["ymax"]])
  } else {
    focus_plot <- focus_sf
    hl_df <- hl_box
    xr_p <- xr
    yr_p <- yr
  }

  p <- ggplot2::ggplot()
  if (!is.null(bm_layer)) p <- p + bm_layer
  p <- p +
    ggplot2::geom_sf(
      data = focus_plot,
      fill = fill_color, color = "#1E293B", linewidth = 0.7, alpha = 0.70
    ) +
    ggplot2::geom_rect(
      data = hl_df,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      fill = NA, color = "#DC2626", linewidth = 0.9
    ) +
    ggplot2::coord_sf(xlim = xr_p, ylim = yr_p, expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = "#F1F5F9", color = "#CBD5E1", linewidth = 0.5),
      plot.margin = ggplot2::margin(2, 2, 2, 2)
    )

  ggplot2::ggsave(out_png, plot = p, width = 2.8, height = 2.5, dpi = dpi, bg = "white")
  out_png
}

#' Render an inset locator map using the exact write_id_group_maps() style
#' @keywords internal
.render_id_pu_inset_map <- function(feats_inset,
                                    full_bb,
                                    hl_box,
                                    out_png,
                                    dpi = 150) {
  pad_x <- max(1, (full_bb[["xmax"]] - full_bb[["xmin"]]) * 0.04)
  pad_y <- max(1, (full_bb[["ymax"]] - full_bb[["ymin"]]) * 0.04)

  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = feats_inset, fill = "#CBD5E1", color = "#94A3B8", linewidth = 0.15) +
    ggplot2::geom_rect(
      data = hl_box,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      fill = "#DC2626", alpha = 0.25, color = "#DC2626", linewidth = 0.8
    ) +
    ggplot2::coord_sf(
      xlim = c(full_bb[["xmin"]] - pad_x, full_bb[["xmax"]] + pad_x),
      ylim = c(full_bb[["ymin"]] - pad_y, full_bb[["ymax"]] + pad_y),
      expand = FALSE
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = "#FFFFFF", color = "#475569", linewidth = 0.6),
      plot.margin = ggplot2::margin(2, 2, 2, 2)
    )

  ggplot2::ggsave(out_png, plot = p, width = 3.2, height = 2.8, dpi = dpi, bg = "white")
  out_png
}

#' Render a 6-row master collage of all 14 PADU input layers zoomed to id_pu
#' @keywords internal
.render_padu_collage <- function(padu_layers,
                                 zoom_ref,
                                 xr,
                                 yr,
                                 scores,
                                 pu_id,
                                 out_png,
                                 dpi = 150) {
  target_crs <- sf::st_crs(zoom_ref)
  bbox_sfc <- sf::st_as_sfc(sf::st_bbox(c(xmin = xr[1], ymin = yr[1], xmax = xr[2], ymax = yr[2]), crs = target_crs))

  empty_panel <- function(title_txt, msg = "Layer tidak tersedia") {
    ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0.5, y = 0.5, label = msg, size = 2.8, color = "#64748B") +
      ggplot2::labs(title = title_txt) +
      ggplot2::theme_void() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 8.5, face = "bold", hjust = 0.5, margin = ggplot2::margin(b = 3)),
        panel.background = ggplot2::element_rect(fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.4),
        plot.margin = ggplot2::margin(2, 2, 2, 2)
      )
  }

  make_raster_panel <- function(rast_obj, title_txt, legend_lbl) {
    if (is.null(rast_obj)) return(empty_panel(title_txt))
    r_crop <- tryCatch({
      bb_r <- if (!terra::same.crs(rast_obj, target_crs$wkt)) {
        terra::ext(sf::st_bbox(sf::st_transform(bbox_sfc, terra::crs(rast_obj))))
      } else {
        terra::ext(xr[1], xr[2], yr[1], yr[2])
      }
      rc <- terra::crop(rast_obj, bb_r)
      if (!terra::same.crs(rc, target_crs$wkt)) terra::project(rc, target_crs$wkt) else rc
    }, error = function(e) NULL)

    if (is.null(r_crop) || terra::ncell(r_crop) == 0L) return(empty_panel(title_txt))
    df_r <- terra::as.data.frame(r_crop, xy = TRUE, na.rm = TRUE)
    if (nrow(df_r) == 0L || ncol(df_r) < 3L) return(empty_panel(title_txt))
    names(df_r)[3] <- "val"

    ggplot2::ggplot() +
      ggplot2::geom_raster(data = df_r, ggplot2::aes(x = x, y = y, fill = val)) +
      ggplot2::scale_fill_viridis_c(name = legend_lbl, option = "D", na.value = "transparent") +
      ggplot2::geom_sf(data = zoom_ref, fill = NA, color = "#DC2626", linewidth = 0.7) +
      ggplot2::coord_sf(xlim = xr, ylim = yr, expand = FALSE) +
      ggplot2::labs(title = title_txt) +
      ggplot2::theme_void() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 8.5, face = "bold", hjust = 0.5, margin = ggplot2::margin(b = 2)),
        legend.position = "bottom",
        legend.key.width = grid::unit(0.50, "cm"),
        legend.key.height = grid::unit(0.20, "cm"),
        legend.title = ggplot2::element_text(size = 6.5),
        legend.text = ggplot2::element_text(size = 6),
        legend.margin = ggplot2::margin(t = 1, b = 0),
        panel.background = ggplot2::element_rect(fill = "#FFFFFF", color = "#CBD5E1", linewidth = 0.4),
        plot.margin = ggplot2::margin(2, 2, 2, 2)
      )
  }

  make_vector_panel <- function(vect_obj, col_nm, title_txt, legend_lbl, fixed_fill = NULL, legend_pos = "bottom") {
    if (is.null(vect_obj) || nrow(vect_obj) == 0L) return(empty_panel(title_txt))
    bb_use <- if (sf::st_crs(vect_obj) != target_crs) sf::st_transform(bbox_sfc, sf::st_crs(vect_obj)) else bbox_sfc
    hit <- suppressWarnings(lengths(sf::st_intersects(vect_obj, bb_use)) > 0L)
    sub_v <- if (any(hit)) vect_obj[hit, , drop = FALSE] else NULL
    if (is.null(sub_v) || nrow(sub_v) == 0L) {
      return(
        ggplot2::ggplot() +
          ggplot2::geom_sf(data = zoom_ref, fill = NA, color = "#DC2626", linewidth = 0.7) +
          ggplot2::coord_sf(xlim = xr, ylim = yr, expand = FALSE) +
          ggplot2::labs(title = title_txt, subtitle = "Tidak ada fitur di area") +
          ggplot2::theme_void() +
          ggplot2::theme(
            plot.title = ggplot2::element_text(size = 8.5, face = "bold", hjust = 0.5),
            plot.subtitle = ggplot2::element_text(size = 6.5, color = "#64748B", hjust = 0.5),
            panel.background = ggplot2::element_rect(fill = "#FFFFFF", color = "#CBD5E1", linewidth = 0.4),
            plot.margin = ggplot2::margin(2, 2, 2, 2)
          )
      )
    }
    if (sf::st_crs(sub_v) != target_crs) sub_v <- sf::st_transform(sub_v, target_crs)

    geom_types <- unique(as.character(sf::st_geometry_type(sub_v)))
    is_line <- all(grepl("LINE", geom_types, fixed = TRUE))

    if (is_line) {
      sub_v$.cat <- legend_lbl
      p <- ggplot2::ggplot() +
        ggplot2::geom_sf(data = sub_v, ggplot2::aes(color = .cat), linewidth = 0.7) +
        ggplot2::scale_color_manual(name = NULL, values = stats::setNames(fixed_fill %||_val% "#0284C7", legend_lbl))
    } else if (!is.null(fixed_fill)) {
      sub_v$.cat <- legend_lbl
      p <- ggplot2::ggplot() +
        ggplot2::geom_sf(data = sub_v, ggplot2::aes(fill = .cat), color = "#334155", linewidth = 0.2, alpha = 0.85) +
        ggplot2::scale_fill_manual(name = NULL, values = stats::setNames(fixed_fill, legend_lbl))
    } else {
      sub_v$.cat <- if (!is.null(col_nm) && col_nm %in% names(sub_v)) as.character(sub_v[[col_nm]]) else legend_lbl
      cats <- sort(unique(sub_v$.cat))
      if (length(cats) > 6L) {
        top_c <- names(sort(table(sub_v$.cat), decreasing = TRUE))[1:5]
        sub_v$.cat <- ifelse(sub_v$.cat %in% top_c, sub_v$.cat, "Lainnya")
      }
      p <- ggplot2::ggplot() +
        ggplot2::geom_sf(data = sub_v, ggplot2::aes(fill = .cat), color = "#475569", linewidth = 0.2, alpha = 0.85) +
        ggplot2::scale_fill_brewer(name = NULL, palette = "Set2")
    }

    p +
      ggplot2::geom_sf(data = zoom_ref, fill = NA, color = "#DC2626", linewidth = 0.7) +
      ggplot2::coord_sf(xlim = xr, ylim = yr, expand = FALSE) +
      ggplot2::labs(title = title_txt) +
      ggplot2::theme_void() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 8.5, face = "bold", hjust = 0.5, margin = ggplot2::margin(b = 2)),
        legend.position = legend_pos,
        legend.key.size = grid::unit(0.26, "cm"),
        legend.text = ggplot2::element_text(size = 6.0),
        legend.margin = ggplot2::margin(t = 1, b = 0),
        panel.background = ggplot2::element_rect(fill = "#FFFFFF", color = "#CBD5E1", linewidth = 0.4),
        plot.margin = ggplot2::margin(2, 2, 2, 2)
      )
  }

  `%||_val%` <- function(a, b) if (!is.null(a)) a else b
  ke_col <- if (!is.null(padu_layers$lulc_col)) padu_layers$lulc_col else intersect(c("LC", "PL2024", "REMARK", "KELAS", "NAMOBJ"), names(padu_layers$lulc))[1]
  ki_col <- if (!is.null(padu_layers$krb_col))  padu_layers$krb_col  else intersect(c("KELAS", "KRB", "REMARK", "NAMOBJ"), names(padu_layers$krb))[1]

  rows_spec <- list(
    list(
      label = sprintf("PADU-KE\nSkor: %s", scores$ke),
      plots = list(
        make_vector_panel(padu_layers$lulc, ke_col, "Tutupan Lahan (LULC)", "LULC", legend_pos = "right")
      ),
      slot_w = 0.42
    ),
    list(
      label = sprintf("PADU-HS\nSkor: %s", scores$hs),
      plots = list(
        make_vector_panel(padu_layers$river, NULL, "Jaringan Sungai", "Sungai", fixed_fill = "#0284C7"),
        make_raster_panel(padu_layers$tss,         "Konsentrasi TSS", "TSS (mg/L)")
      )
    ),
    list(
      label = sprintf("PADU-KH\nSkor: %s", scores$kh),
      plots = list(
        make_vector_panel(padu_layers$coral,    NULL, "Terumbu Karang", "Coral",    fixed_fill = "#F97316"),
        make_vector_panel(padu_layers$seagrass, NULL, "Padang Lamun",   "Seagrass", fixed_fill = "#10B981"),
        make_vector_panel(padu_layers$mangrove, NULL, "Mangrove",       "Mangrove", fixed_fill = "#15803D")
      )
    ),
    list(
      label = sprintf("PADU-RTm\nSkor: %s", scores$rtp),
      plots = list(
        make_raster_panel(padu_layers$industry,  "Jarak ke Pabrik",         "Jarak (m)"),
        make_raster_panel(padu_layers$pelayaran, "Jarak ke Alur Pelayaran", "Jarak (m)"),
        make_raster_panel(padu_layers$popdens,   "Kepadatan Penduduk",      "Jiwa/km2")
      )
    ),
    list(
      label = sprintf("PADU-AKS\nSkor: %s", scores$se),
      plots = list(
        make_raster_panel(padu_layers$rs,        "Jarak ke Rumah Sakit", "Jarak (m)"),
        make_raster_panel(padu_layers$pelabuhan, "Jarak ke Pelabuhan",   "Jarak (m)"),
        make_raster_panel(padu_layers$pasar,     "Jarak ke Pasar",       "Jarak (m)"),
        make_raster_panel(padu_layers$jalan,     "Jarak ke Jalan",       "Jarak (m)")
      )
    ),
    list(
      label = sprintf("PADU-KB\nSkor: %s", scores$ki),
      plots = list(
        make_vector_panel(padu_layers$krb, ki_col, "Kawasan Rawan Bencana (KRB)", "KRB")
      )
    )
  )

  grDevices::png(out_png, width = 12.5, height = 14.0, units = "in", res = dpi, bg = "white")
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::grid.newpage()

  # Master title at top (3.5%), then 6 compact equal rows
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(7, 1, heights = grid::unit(c(0.035, rep(0.965 / 6, 6)), "npc"))))
  grid::grid.text(
    sprintf("Kolase Peta Input PADU — ID PU %s", pu_id),
    vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1),
    gp = grid::gpar(fontsize = 13, fontface = "bold", col = "#0F172A")
  )

  for (r_idx in seq_along(rows_spec)) {
    row_obj <- rows_spec[[r_idx]]
    row_bg <- if (r_idx %% 2L == 1L) "#FFFFFF" else "#F1F5F9"
    grid::pushViewport(grid::viewport(layout.pos.row = r_idx + 1L, layout.pos.col = 1))
    grid::grid.rect(gp = grid::gpar(fill = row_bg, col = "#CBD5E1", lwd = 0.5))

    # Left-justified row header (12% width)
    grid::pushViewport(grid::viewport(x = 0.006, y = 0.5, width = 0.115, height = 0.92, just = c("left", "center")))
    grid::grid.rect(gp = grid::gpar(fill = "#E2E8F0", col = "#94A3B8", lwd = 0.6))
    grid::grid.text(
      row_obj$label,
      x = grid::unit(0.08, "npc"), y = grid::unit(0.5, "npc"),
      just = c("left", "center"),
      gp = grid::gpar(fontsize = 9.5, fontface = "bold", col = "#0F172A")
    )
    grid::popViewport()

    # Right area: 4-slot left-aligned (rata kiri) layout
    n_p <- length(row_obj$plots)
    slot_w <- if (!is.null(row_obj$slot_w)) row_obj$slot_w else 0.25
    grid::pushViewport(grid::viewport(x = 0.128, y = 0.5, width = 0.866, height = 0.96, just = c("left", "center")))
    for (p_idx in seq_len(n_p)) {
      px <- (p_idx - 1) * slot_w
      print(
        row_obj$plots[[p_idx]],
        vp = grid::viewport(x = px, y = 0.5, width = slot_w - 0.008, height = 1.0, just = c("left", "center"))
      )
    }
    grid::popViewport()
    grid::popViewport()
  }
  out_png
}

#' Build concise Indonesian narrative text for status & reconciliation summary
#' @keywords internal
.build_id_pu_narrative <- function(row_df) {
  get_chr <- function(col, default = "-") {
    if (col %in% names(row_df) && !is.na(row_df[[col]][1]) && nzchar(as.character(row_df[[col]][1]))) {
      as.character(row_df[[col]][1])
    } else default
  }
  get_num <- function(col, digits = 2) {
    if (col %in% names(row_df) && is.finite(suppressWarnings(as.numeric(row_df[[col]][1])))) {
      sprintf(paste0("%.", digits, "f"), as.numeric(row_df[[col]][1]))
    } else "-"
  }

  fungsi_val  <- get_chr("fungsi")
  status_pen  <- get_chr("status_penafisan", "Tidak Tertapis")
  layer_pen   <- get_chr("penafisan_layer", "Tidak ada")
  r_locked    <- if ("RTRW_locked" %in% names(row_df) && isTRUE(as.logical(row_df$RTRW_locked[1]))) "Terkunci" else "Terbuka"
  z_locked    <- if ("RZWP3K_locked" %in% names(row_df) && isTRUE(as.logical(row_df$RZWP3K_locked[1]))) "Terkunci" else "Terbuka"
  clip_side   <- get_chr("clipped_side", "Tidak dipotong")

  status_txt <- paste0(
    "Fungsi: ", fungsi_val, "\n",
    "Penafisan Legal: ", status_pen,
    if (!identical(layer_pen, "Tidak ada") && !identical(layer_pen, "-")) paste0(" (", layer_pen, ")") else "", "\n",
    "Kunci Zona: RTRW [", r_locked, "] | RZWP3K [", z_locked, "]\n",
    "Sisi Evaluasi (Cookie-Cutter): ", clip_side
  )

  adm_r <- get_chr("admin_rtrw")
  adm_z <- get_chr("admin_rzwp3k")
  adm_txt <- if (identical(adm_r, adm_z)) adm_r else paste0(adm_r, " / ", adm_z)

  rec_sys   <- get_chr("recommendation")
  r_old     <- get_chr("RTRW")
  z_old     <- get_chr("RZWP3K")
  r_new     <- get_chr("RTRW_new", r_old)
  z_new     <- get_chr("RZWP3K_new", z_old)
  dec_r     <- get_chr("user_decision_rtrw", r_new)
  dec_z     <- get_chr("user_decision_rzwp3k", z_new)
  ser_old   <- get_num("idx_serasi", 2)
  ser_new   <- get_num("idx_serasi_new", 2)
  pad_old   <- get_num("idx_padan", 2)
  pad_new   <- get_num("idx_padan_new", 2)

  bullets <- c(
    sprintf("• PU %s (Grup %s) berlokasi di %s dengan pasangan fungsi %s.",
            get_chr("id_pu"), get_chr("id_group"), adm_txt, fungsi_val),
    sprintf("• Status penafisan: %s (RTRW %s, RZWP3K %s).", status_pen, r_locked, z_locked)
  )
  if (!identical(rec_sys, "-")) {
    bullets <- c(
      bullets,
      sprintf("• Rekomendasi sistem: %s -> Alternatif RTRW: %s | RZWP3K: %s (SERASI %s -> %s; PADAN %s -> %s).",
              rec_sys, r_new, z_new, ser_old, ser_new, pad_old, pad_new)
    )
  }
  if (!identical(get_chr("user_decision_rtrw", ""), "") || !identical(get_chr("user_decision_rzwp3k", ""), "")) {
    bullets <- c(
      bullets,
      sprintf("• Keputusan akhir: RTRW [%s -> %s] | RZWP3K [%s -> %s].",
              r_old, dec_r, z_old, dec_z)
    )
  }
  list(
    status_txt        = status_txt,
    keputusan_bullets = paste(bullets, collapse = "\n"),
    adm_txt           = adm_txt
  )
}

#' Export One Styled Excel Summary Workbook per id_pu with Maps and Inset
#'
#' @description
#' Exports one formatted `.xlsx` workbook per requested `id_pu` into `out_dir`
#' (e.g. `id_pu_337_summary.xlsx`), filtered by `target_id_pu` and/or
#' `target_id_group` (union; if both are `NULL`, exports all rows in `pairs_df`).
#' Each workbook uses a concise 2-panel layout: Left Panel for initial
#' conditions (`Peta RTRW Awal`, `Peta RZWP3K Awal`, `Informasi PU`,
#' `Penilaian kompatabilitas dan integrasi`), Right Panel for Step 5
#' alternatives, Step 6 reconciliation decisions, reconciled maps, and an
#' overall-extent inset map showing where the `id_pu` lies within RTRW & RZWP3K.
#'
#' @param pairs_df Data frame combining `pairs_padan`, `pairs_alternatif`, and
#'   optionally `user_decision_rtrw` / `user_decision_rzwp3k`.
#' @param ml_obj Multilayer object (`ml_padan` or `adj_ml`) containing
#'   `features` and `eval_units`.
#' @param rtrw_orig Original `sf` RTRW polygon layer.
#' @param rzwp3k_orig Original `sf` RZWP3K polygon layer.
#' @param rtrw_rec Optional reconciled `sf` RTRW polygon layer (`reconciled_res$rtrw_harmonized`).
#' @param rzwp3k_rec Optional reconciled `sf` RZWP3K polygon layer (`reconciled_res$rzwp3k_harmonized`).
#' @param nama_field_rtrw Character column name for RTRW zone in `rtrw_orig`.
#' @param nama_field_rzwp3k Character column name for RZWP3K zone in `rzwp3k_orig`.
#' @param target_id_pu Optional vector of `id_pu` values to export.
#' @param target_id_group Optional vector of `id_group` values to export.
#' @param out_dir Output directory where per-`id_pu` `.xlsx` files will be written.
#' @param dpi Numeric DPI for embedded map thumbnails (default `150`).
#' @param verbose Logical; print progress messages.
#'
#' @return Invisibly returns a character vector of written `.xlsx` file paths.
#' @export
export_id_pu_summary_excel <- function(pairs_df,
                                       ml_obj,
                                       rtrw_orig,
                                       rzwp3k_orig,
                                       rtrw_rec = NULL,
                                       rzwp3k_rec = NULL,
                                       nama_field_rtrw = "NAMOBJ",
                                       nama_field_rzwp3k = "NAMOBJ",
                                       target_id_pu = NULL,
                                       target_id_group = NULL,
                                       out_dir,
                                       map_out_dir = NULL,
                                       padu_layers = list(),
                                       insert_maps = FALSE,
                                       dpi = 150,
                                       verbose = TRUE) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("Package 'openxlsx' is required for export_id_pu_summary_excel().")
  }
  stopifnot(is.data.frame(pairs_df), nrow(pairs_df) > 0L)

  # Union filter on target_id_pu and/or target_id_group
  if (!is.null(target_id_pu) || !is.null(target_id_group)) {
    keep <- rep(FALSE, nrow(pairs_df))
    if (!is.null(target_id_pu))    keep <- keep | (as.character(pairs_df$id_pu) %in% as.character(target_id_pu))
    if (!is.null(target_id_group)) keep <- keep | (as.character(pairs_df$id_group) %in% as.character(target_id_group))
    sel_df <- pairs_df[keep, , drop = FALSE]
  } else {
    sel_df <- pairs_df
  }

  if (nrow(sel_df) == 0L) {
    stop("Tidak ada id_pu yang cocok dengan filter target_id_pu / target_id_group.")
  }

  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  if (is.null(map_out_dir)) map_out_dir <- file.path(out_dir, "maps")
  if (!dir.exists(map_out_dir)) dir.create(map_out_dir, recursive = TRUE, showWarnings = FALSE)

  # Ensure consistent CRS and build write_id_group_maps()-style inset silhouette once
  feats_sf <- ml_obj$features
  target_crs <- if (!is.null(feats_sf)) sf::st_crs(feats_sf) else sf::st_crs(rtrw_orig)
  if (!is.null(feats_sf) && sf::st_crs(feats_sf) != target_crs) feats_sf <- sf::st_transform(feats_sf, target_crs)

  feats_inset <- suppressWarnings(sf::st_simplify(feats_sf[, "source"], dTolerance = 500, preserveTopology = TRUE))
  full_bb <- sf::st_bbox(feats_inset)

  # Styles
  st_navy <- openxlsx::createStyle(
    fontColour = "#FFFFFF", fgFill = "#1B365D", halign = "center", valign = "center",
    textDecoration = "bold", border = "TopBottomLeftRight", borderColour = "#1E293B", wrapText = TRUE
  )
  st_orange <- openxlsx::createStyle(
    fontColour = "#1E293B", fgFill = "#ED7D31", halign = "left", valign = "center",
    textDecoration = "bold", border = "TopBottomLeftRight", borderColour = "#1E293B"
  )
  st_label <- openxlsx::createStyle(
    fontColour = "#1E293B", fgFill = "#D9E1F2", halign = "left", valign = "center",
    border = "TopBottomLeftRight", borderColour = "#94A3B8", wrapText = TRUE
  )
  st_val <- openxlsx::createStyle(
    fontColour = "#0F172A", fgFill = "#FFFFFF", halign = "left", valign = "center",
    border = "TopBottomLeftRight", borderColour = "#94A3B8", wrapText = TRUE
  )
  st_zone <- openxlsx::createStyle(
    fontColour = "#0F172A", fgFill = "#FFFFFF", halign = "center", valign = "center",
    textDecoration = "bold", border = "TopBottomLeftRight", borderColour = "#94A3B8", wrapText = TRUE
  )

  fmt_num <- function(x, digits = 2, empty_val = "-") {
    val <- suppressWarnings(as.numeric(x))
    if (length(val) == 0L || is.na(val) || !is.finite(val)) empty_val else sprintf(paste0("%.", digits, "f"), val)
  }
  get_col <- function(df, col, default = "-") {
    if (col %in% names(df) && !is.na(df[[col]][1]) && nzchar(as.character(df[[col]][1]))) {
      as.character(df[[col]][1])
    } else default
  }

  out_paths <- character(nrow(sel_df))

  # 1 workbook per id_pu
  for (i in seq_len(nrow(sel_df))) {
    row_df <- sel_df[i, , drop = FALSE]
    pu_id  <- as.character(row_df$id_pu[1])
    sh_nm  <- substr(paste0("PU_", pu_id), 1L, 31L)
    if (isTRUE(verbose)) message(sprintf("[%d/%d] Membuat %s ...", i, nrow(sel_df), sprintf("id_pu_%s_summary.xlsx", pu_id)))

    wb <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(wb, sh_nm, gridLines = FALSE)
    openxlsx::pageSetup(wb, sh_nm, orientation = "landscape", fitToWidth = 1, fitToHeight = 1)

    # Locate focus geometry & tight PU bounding box (prefer eval_units so giant coastal polygons don't zoom out)
    focus_r <- if (!is.null(feats_sf)) feats_sf[feats_sf$id == row_df$id_rtrw[1], , drop = FALSE] else NULL
    focus_z <- if (!is.null(feats_sf)) feats_sf[feats_sf$id == row_df$id_rzwp3k[1], , drop = FALSE] else NULL

    eval_pu_geom <- if (!is.null(ml_obj$eval_units) && nrow(ml_obj$eval_units) > 0L) {
      ml_obj$eval_units[as.character(ml_obj$eval_units$id_pu) == pu_id, , drop = FALSE]
    } else NULL
    if (!is.null(eval_pu_geom) && nrow(eval_pu_geom) > 0L && sf::st_crs(eval_pu_geom) != target_crs) {
      eval_pu_geom <- sf::st_transform(eval_pu_geom, target_crs)
    }

    zoom_ref <- if (!is.null(eval_pu_geom) && nrow(eval_pu_geom) > 0L) {
      eval_pu_geom
    } else if (!is.null(focus_r) && nrow(focus_r) > 0L && !is.null(focus_z) && nrow(focus_z) > 0L) {
      bb_fr <- sf::st_bbox(focus_r); bb_fz <- sf::st_bbox(focus_z)
      area_fr <- (bb_fr[["xmax"]] - bb_fr[["xmin"]]) * (bb_fr[["ymax"]] - bb_fr[["ymin"]])
      area_fz <- (bb_fz[["xmax"]] - bb_fz[["xmin"]]) * (bb_fz[["ymax"]] - bb_fz[["ymin"]])
      if (area_fr <= area_fz) focus_r else focus_z
    } else if (!is.null(focus_r) && nrow(focus_r) > 0L) {
      focus_r
    } else {
      focus_z
    }

    bb <- sf::st_bbox(zoom_ref)
    dx <- max(150, bb[["xmax"]] - bb[["xmin"]])
    dy <- max(150, bb[["ymax"]] - bb[["ymin"]])
    # Keep PU filling ~70% of the 2.8:2.4 thumbnail frame
    half_x <- max(dx * 0.65, dy * 0.65 * (2.8 / 2.4))
    half_y <- half_x * (2.4 / 2.8)
    cx <- (bb[["xmin"]] + bb[["xmax"]]) * 0.5
    cy <- (bb[["ymin"]] + bb[["ymax"]]) * 0.5
    xr <- c(cx - half_x, cx + half_x)
    yr <- c(cy - half_y, cy + half_y)

    hl_box <- data.frame(
      xmin = bb[["xmin"]] - 0.04 * dx, xmax = bb[["xmax"]] + 0.04 * dx,
      ymin = bb[["ymin"]] - 0.04 * dy, ymax = bb[["ymax"]] + 0.04 * dy
    )
    hl_inset_box <- data.frame(
      xmin = bb[["xmin"]] - max(dx * 0.15, (full_bb[["xmax"]] - full_bb[["xmin"]]) * 0.02),
      xmax = bb[["xmax"]] + max(dx * 0.15, (full_bb[["xmax"]] - full_bb[["xmin"]]) * 0.02),
      ymin = bb[["ymin"]] - max(dy * 0.15, (full_bb[["ymax"]] - full_bb[["ymin"]]) * 0.02),
      ymax = bb[["ymax"]] + max(dy * 0.15, (full_bb[["ymax"]] - full_bb[["ymin"]]) * 0.02)
    )
    focus_pt <- suppressWarnings(sf::st_centroid(sf::st_union(zoom_ref)))
    focus_pt <- sf::st_sf(geometry = focus_pt)

    # Render 4 standalone PNGs to map_out_dir:
    # 1) Zoomed RTRW Awal, 2) Zoomed RZWP3K Awal, 3) write_id_group_maps()-style Inset, 4) 2x3 PADU Collage
    if (is.null(focus_r) || nrow(focus_r) == 0L) focus_r <- zoom_ref
    if (is.null(focus_z) || nrow(focus_z) == 0L) focus_z <- zoom_ref

    img_r_awal  <- file.path(map_out_dir, sprintf("id_pu_%s_rtrw_awal.png", pu_id))
    img_z_awal  <- file.path(map_out_dir, sprintf("id_pu_%s_rzwp3k_awal.png", pu_id))
    img_inset   <- file.path(map_out_dir, sprintf("id_pu_%s_inset.png", pu_id))
    img_collage <- file.path(map_out_dir, sprintf("id_pu_%s_padu_collage.png", pu_id))

    zoom_bm_layer <- .fetch_basemap_layer(xr, yr, target_crs, max_zoom = 16L)

    .render_pu_only_map(focus_r, "#F59E0B", xr, yr, hl_box, img_r_awal, bm_layer = zoom_bm_layer, dpi = dpi)
    .render_pu_only_map(focus_z, "#0EA5E9", xr, yr, hl_box, img_z_awal, bm_layer = zoom_bm_layer, dpi = dpi)
    .render_id_pu_inset_map(feats_inset, full_bb, hl_inset_box, img_inset, dpi = dpi)

    padu_scores <- list(
      ke  = fmt_num(row_df$idx_padu_ke[1], 2),
      hs  = fmt_num(row_df$idx_padu_hs[1], 2),
      kh  = fmt_num(row_df$idx_padu_kh[1], 2),
      rtp = fmt_num(if ("idx_padu_rtp" %in% names(row_df)) row_df$idx_padu_rtp[1] else row_df$idx_padu_rtm[1], 2),
      se  = fmt_num(if ("idx_padu_se"  %in% names(row_df)) row_df$idx_padu_se[1]  else row_df$idx_padu_aks[1], 2),
      ki  = fmt_num(if ("idx_padu_ki"  %in% names(row_df)) row_df$idx_padu_ki[1]  else row_df$idx_padu_kb[1], 2)
    )
    .render_padu_collage(padu_layers, zoom_ref, xr, yr, padu_scores, pu_id, img_collage, dpi = dpi)

    narr <- .build_id_pu_narrative(row_df)

    # Column widths: A,B (Left Panel) | C (Spacer) | D,E,F (Right Panel)
    openxlsx::setColWidths(wb, sh_nm, cols = 1:6, widths = c(36, 36, 3, 32, 32, 32))
    openxlsx::setRowHeights(wb, sh_nm, rows = 1:12, heights = c(26, 185, 28, 22, 22, 36, 24, 88, 118, 34, 185, 30))

    # --- LEFT PANEL (Cols A-B) ---
    openxlsx::writeData(wb, sh_nm, "Peta RTRW Awal",   startCol = 1, startRow = 1)
    openxlsx::writeData(wb, sh_nm, "Peta RZWP3K Awal", startCol = 2, startRow = 1)
    openxlsx::addStyle(wb, sh_nm, st_navy, rows = 1, cols = 1:2, gridExpand = TRUE)

    openxlsx::addStyle(wb, sh_nm, st_val, rows = 2, cols = 1:2, gridExpand = TRUE)
    if (isTRUE(insert_maps)) {
      openxlsx::insertImage(wb, sh_nm, img_r_awal, startRow = 2, startCol = 1, width = 2.95, height = 2.45, units = "in")
      openxlsx::insertImage(wb, sh_nm, img_z_awal, startRow = 2, startCol = 2, width = 2.95, height = 2.45, units = "in")
    }

    openxlsx::writeData(wb, sh_nm, get_col(row_df, "RTRW"),   startCol = 1, startRow = 3)
    openxlsx::writeData(wb, sh_nm, get_col(row_df, "RZWP3K"), startCol = 2, startRow = 3)
    openxlsx::addStyle(wb, sh_nm, st_zone, rows = 3, cols = 1:2, gridExpand = TRUE)

    openxlsx::writeData(wb, sh_nm, "Informasi PU", startCol = 1, startRow = 4)
    openxlsx::mergeCells(wb, sh_nm, cols = 1:2, rows = 4)
    openxlsx::addStyle(wb, sh_nm, st_orange, rows = 4, cols = 1:2, gridExpand = TRUE)

    luas_txt <- sprintf("Luas Area RTRW  : %s ha\nLuas Area RZWP3K: %s ha",
                        fmt_num(row_df$area_ha_rtrw[1], 1), fmt_num(row_df$area_ha_rzwp3k[1], 1))
    left_info <- list(
      c("ID PU", paste0(pu_id, " (Grup ", get_col(row_df, "id_group"), ")")),
      c("Luas Area", luas_txt),
      c("Administrasi", narr$adm_txt),
      c("Status kawasan rencana dan pemanfaatan", narr$status_txt)
    )
    for (k in seq_along(left_info)) {
      r <- 4L + k
      openxlsx::writeData(wb, sh_nm, left_info[[k]][1], startCol = 1, startRow = r)
      openxlsx::writeData(wb, sh_nm, left_info[[k]][2], startCol = 2, startRow = r)
      openxlsx::addStyle(wb, sh_nm, st_label, rows = r, cols = 1)
      openxlsx::addStyle(wb, sh_nm, st_val,   rows = r, cols = 2)
    }

    openxlsx::writeData(wb, sh_nm, "Penilaian kompatabilitas dan integrasi", startCol = 1, startRow = 9)
    openxlsx::mergeCells(wb, sh_nm, cols = 1:2, rows = 9)
    openxlsx::addStyle(wb, sh_nm, st_orange, rows = 9, cols = 1:2, gridExpand = TRUE)

    padu_txt <- paste(
      sprintf("PADU-KE  : %s", padu_scores$ke),
      sprintf("PADU-HS  : %s", padu_scores$hs),
      sprintf("PADU-KH  : %s", padu_scores$kh),
      sprintf("PADU-RTm : %s", padu_scores$rtp),
      sprintf("PADU-AKS : %s", padu_scores$se),
      sprintf("PADU-KB  : %s", padu_scores$ki),
      sprintf("PADU Komposit: %s", fmt_num(row_df$idx_padu_final[1], 2)),
      sep = "\n"
    )
    left_scores <- list(
      c("Indeks SERASI Awal", fmt_num(row_df$idx_serasi[1], 2)),
      c("Indeks PADU Awal", padu_txt),
      c("Indeks PADAN/IL Awal", fmt_num(row_df$idx_padan[1], 2))
    )
    for (k in seq_along(left_scores)) {
      r <- 9L + k
      openxlsx::writeData(wb, sh_nm, left_scores[[k]][1], startCol = 1, startRow = r)
      openxlsx::writeData(wb, sh_nm, left_scores[[k]][2], startCol = 2, startRow = r)
      openxlsx::addStyle(wb, sh_nm, st_label, rows = r, cols = 1)
      openxlsx::addStyle(wb, sh_nm, st_val,   rows = r, cols = 2)
    }
    # Adjust row 11 height for PADU multiline + maps on right
    openxlsx::setRowHeights(wb, sh_nm, rows = 10:12, heights = c(34, 185, 30))

    # --- RIGHT PANEL (Cols D-F) ---
    openxlsx::writeData(wb, sh_nm, "Penentuan alternatif rekomendasi", startCol = 4, startRow = 1)
    openxlsx::mergeCells(wb, sh_nm, cols = 4:6, rows = 1)
    openxlsx::addStyle(wb, sh_nm, st_orange, rows = 1, cols = 4:6, gridExpand = TRUE)

    right_alt <- list(
      c("Rekomendasi Sistem", get_col(row_df, "recommendation", "")),
      c("Alternatif RTRW", get_col(row_df, "RTRW_new", "")),
      c("Alternatif RZWP3K", get_col(row_df, "RZWP3K_new", "")),
      c("Indeks SERASI alternatif", fmt_num(row_df$idx_serasi_new[1], 2, empty_val = "")),
      c("Indeks PADAN alternatif", fmt_num(row_df$idx_padan_new[1], 2, empty_val = ""))
    )
    for (k in seq_along(right_alt)) {
      r <- 1L + k
      openxlsx::writeData(wb, sh_nm, right_alt[[k]][1], startCol = 4, startRow = r)
      openxlsx::writeData(wb, sh_nm, right_alt[[k]][2], startCol = 5, startRow = r)
      openxlsx::mergeCells(wb, sh_nm, cols = 5:6, rows = r)
      openxlsx::addStyle(wb, sh_nm, st_label, rows = r, cols = 4)
      openxlsx::addStyle(wb, sh_nm, st_val,   rows = r, cols = 5:6, gridExpand = TRUE)
    }

    openxlsx::writeData(wb, sh_nm, "Keputusan rekonsiliasi", startCol = 4, startRow = 7)
    openxlsx::mergeCells(wb, sh_nm, cols = 4:6, rows = 7)
    openxlsx::addStyle(wb, sh_nm, st_orange, rows = 7, cols = 4:6, gridExpand = TRUE)

    dec_r <- get_col(row_df, "user_decision_rtrw", "")
    dec_z <- get_col(row_df, "user_decision_rzwp3k", "")
    dec_txt <- if (nzchar(dec_r) || nzchar(dec_z)) paste0("RTRW: ", dec_r, " | RZWP3K: ", dec_z) else ""
    openxlsx::writeData(wb, sh_nm, "Keputusan", startCol = 4, startRow = 8)
    openxlsx::writeData(wb, sh_nm, dec_txt, startCol = 5, startRow = 8)
    openxlsx::mergeCells(wb, sh_nm, cols = 5:6, rows = 8)
    openxlsx::addStyle(wb, sh_nm, st_label, rows = 8, cols = 4)
    openxlsx::addStyle(wb, sh_nm, st_val,   rows = 8, cols = 5:6, gridExpand = TRUE)

    openxlsx::writeData(wb, sh_nm, "Ringkasan & Catatan", startCol = 4, startRow = 9)
    openxlsx::writeData(wb, sh_nm, narr$keputusan_bullets, startCol = 5, startRow = 9)
    openxlsx::mergeCells(wb, sh_nm, cols = 5:6, rows = 9)
    openxlsx::addStyle(wb, sh_nm, st_label, rows = 9, cols = 4)
    openxlsx::addStyle(wb, sh_nm, st_val,   rows = 9, cols = 5:6, gridExpand = TRUE)

    openxlsx::writeData(wb, sh_nm, "Peta RTRW Hasil Rekonsiliasi",     startCol = 4, startRow = 10)
    openxlsx::writeData(wb, sh_nm, "Peta RZWP3K Hasil Rekonsiliasi",   startCol = 5, startRow = 10)
    openxlsx::writeData(wb, sh_nm, "Peta Lokasi (Extent RTRW-RZWP3K)", startCol = 6, startRow = 10)
    openxlsx::addStyle(wb, sh_nm, st_navy, rows = 10, cols = 4:6, gridExpand = TRUE)

    openxlsx::addStyle(wb, sh_nm, st_val, rows = 11, cols = 4:6, gridExpand = TRUE)
    if (isTRUE(insert_maps)) {
      openxlsx::insertImage(wb, sh_nm, img_inset, startRow = 11, startCol = 6, width = 2.65, height = 2.40, units = "in")
    }

    openxlsx::writeData(wb, sh_nm, dec_r, startCol = 4, startRow = 12)
    openxlsx::writeData(wb, sh_nm, dec_z, startCol = 5, startRow = 12)
    openxlsx::writeData(wb, sh_nm, sprintf("Lokasi PU %s (Grup %s)", pu_id, get_col(row_df, "id_group")), startCol = 6, startRow = 12)
    openxlsx::addStyle(wb, sh_nm, st_zone, rows = 12, cols = 4:6, gridExpand = TRUE)

    xlsx_path <- file.path(out_dir, sprintf("id_pu_%s_summary.xlsx", pu_id))
    openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
    out_paths[i] <- xlsx_path
  }

  if (isTRUE(verbose)) {
    message(sprintf("[export_id_pu_summary_excel] %d file Excel di %s | PNG peta di %s",
                    length(out_paths), out_dir, map_out_dir))
  }
  invisible(out_paths)
}

#' Export One Summary CSV File per id_pu
#'
#' @description
#' Exports one structured `Field,Value` CSV file per `id_pu` into `out_dir`
#' (e.g. `id_pu_12_summary.csv`), filtered by `target_id_pu` and/or
#' `target_id_group` (union; if both are `NULL`, exports all rows in `pairs_df`).
#'
#' @param pairs_df Data frame combining `pairs_padan`, `pairs_alternatif`, and
#'   optionally `user_decision_rtrw` / `user_decision_rzwp3k`.
#' @param target_id_pu Optional vector of `id_pu` values to export.
#' @param target_id_group Optional vector of `id_group` values to export.
#' @param out_dir Output directory where per-`id_pu` CSV files will be written.
#' @param verbose Logical; print progress messages.
#'
#' @return Invisibly returns a character vector of written CSV file paths.
#' @export
export_id_pu_summary_csv <- function(pairs_df,
                                     target_id_pu = NULL,
                                     target_id_group = NULL,
                                     out_dir,
                                     verbose = TRUE) {
  stopifnot(is.data.frame(pairs_df), nrow(pairs_df) > 0L)

  if (!is.null(target_id_pu) || !is.null(target_id_group)) {
    keep <- rep(FALSE, nrow(pairs_df))
    if (!is.null(target_id_pu))    keep <- keep | (as.character(pairs_df$id_pu) %in% as.character(target_id_pu))
    if (!is.null(target_id_group)) keep <- keep | (as.character(pairs_df$id_group) %in% as.character(target_id_group))
    sel_df <- pairs_df[keep, , drop = FALSE]
  } else {
    sel_df <- pairs_df
  }

  if (nrow(sel_df) == 0L) {
    stop("Tidak ada id_pu yang cocok dengan filter target_id_pu / target_id_group.")
  }

  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  fmt_num <- function(x, digits = 2, empty_val = "-") {
    val <- suppressWarnings(as.numeric(x))
    if (length(val) == 0L || is.na(val) || !is.finite(val)) empty_val else sprintf(paste0("%.", digits, "f"), val)
  }
  get_col <- function(df, col, default = "-") {
    if (col %in% names(df) && !is.na(df[[col]][1]) && nzchar(as.character(df[[col]][1]))) {
      as.character(df[[col]][1])
    } else default
  }

  out_paths <- character(nrow(sel_df))
  for (i in seq_len(nrow(sel_df))) {
    row_df <- sel_df[i, , drop = FALSE]
    pu_id  <- as.character(row_df$id_pu[1])
    narr   <- .build_id_pu_narrative(row_df)

    dec_r <- get_col(row_df, "user_decision_rtrw", get_col(row_df, "RTRW_new", get_col(row_df, "RTRW")))
    dec_z <- get_col(row_df, "user_decision_rzwp3k", get_col(row_df, "RZWP3K_new", get_col(row_df, "RZWP3K")))

    tbl <- data.frame(
      Field = c(
        "ID PU",
        "ID Group",
        "Zona RTRW Awal",
        "Zona RZWP3K Awal",
        "Luas Area RTRW (ha)",
        "Luas Area RZWP3K (ha)",
        "Administrasi",
        "Status kawasan rencana dan pemanfaatan",
        "Indeks SERASI Awal",
        "PADU KE",
        "PADU HS",
        "PADU KH",
        "PADU RTm",
        "PADU AKS",
        "PADU KB",
        "Indeks PADU Komposit Awal",
        "Indeks PADAN/IL Awal",
        "Rekomendasi Sistem",
        "Alternatif RTRW",
        "Alternatif RZWP3K",
        "Indeks SERASI Alternatif",
        "Indeks PADAN Alternatif",
        "Keputusan RTRW",
        "Keputusan RZWP3K",
        "Ringkasan & Catatan"
      ),
      Value = c(
        pu_id,
        get_col(row_df, "id_group"),
        get_col(row_df, "RTRW"),
        get_col(row_df, "RZWP3K"),
        fmt_num(row_df$area_ha_rtrw[1], 2),
        fmt_num(row_df$area_ha_rzwp3k[1], 2),
        narr$adm_txt,
        gsub("\n", " | ", narr$status_txt, fixed = TRUE),
        fmt_num(row_df$idx_serasi[1], 2),
        fmt_num(row_df$idx_padu_ke[1], 2),
        fmt_num(row_df$idx_padu_hs[1], 2),
        fmt_num(row_df$idx_padu_kh[1], 2),
        fmt_num(row_df$idx_padu_rtm[1], 2),
        fmt_num(row_df$idx_padu_aks[1], 2),
        fmt_num(row_df$idx_padu_kb[1], 2),
        fmt_num(row_df$idx_padu_final[1], 2),
        fmt_num(row_df$idx_padan[1], 2),
        get_col(row_df, "recommendation"),
        get_col(row_df, "RTRW_new", get_col(row_df, "RTRW")),
        get_col(row_df, "RZWP3K_new", get_col(row_df, "RZWP3K")),
        fmt_num(row_df$idx_serasi_new[1], 2),
        fmt_num(row_df$idx_padan_new[1], 2),
        dec_r,
        dec_z,
        gsub("\n", " | ", narr$keputusan_bullets, fixed = TRUE)
      ),
      stringsAsFactors = FALSE
    )

    csv_path <- file.path(out_dir, sprintf("id_pu_%s_summary.csv", pu_id))
    utils::write.csv(tbl, csv_path, row.names = FALSE, fileEncoding = "UTF-8")
    out_paths[i] <- csv_path
  }

  if (isTRUE(verbose)) {
    message(sprintf("[export_id_pu_summary_csv] %d file CSV tersimpan di: %s", length(out_paths), out_dir))
  }
  invisible(out_paths)
}

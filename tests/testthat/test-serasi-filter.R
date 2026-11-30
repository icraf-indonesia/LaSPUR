make_rect_sf <- function(xmin, ymin, xmax, ymax, crs = 32751, attrs = list()) {
  pts <- matrix(c(
    xmin, ymin,
    xmax, ymin,
    xmax, ymax,
    xmin, ymax,
    xmin, ymin
  ), ncol = 2, byrow = TRUE)
  poly <- sf::st_polygon(list(pts))
  sfc <- sf::st_sfc(poly, crs = crs)
  df <- as.data.frame(attrs, stringsAsFactors = FALSE)
  if (nrow(df) == 0) df <- data.frame(id_test = 1)
  sf::st_sf(df, geometry = sfc)
}

build_multilayer_fixture <- function(crs = 32751) {
  # R1: (0,0)-(100,100) [1 ha]; Z1: (100,0)-(1100,100) [10 ha] -> pair id_pu = 1
  # R2: (0,200)-(100,300) [1 ha]; Z2: (100,200)-(1100,300) [10 ha] -> pair id_pu = 2
  # R3: (0,400)-(100,500) [1 ha]; Z3: (100,400)-(1100,500) [10 ha] -> pair id_pu = 3
  features <- dplyr::bind_rows(
    make_rect_sf(0,   0,   100,  100, crs = crs, attrs = list(id = "R1", source = "RTRW",   zone_class = "Industri", area_ha = 1,  n_pairs = 1L)),
    make_rect_sf(0,   200, 100,  300, crs = crs, attrs = list(id = "R2", source = "RTRW",   zone_class = "Industri", area_ha = 1,  n_pairs = 1L)),
    make_rect_sf(0,   400, 100,  500, crs = crs, attrs = list(id = "R3", source = "RTRW",   zone_class = "Industri", area_ha = 1,  n_pairs = 1L)),
    make_rect_sf(100, 0,   1100, 100, crs = crs, attrs = list(id = "Z1", source = "RZWP3K", zone_class = "Konservasi", area_ha = 10, n_pairs = 1L)),
    make_rect_sf(100, 200, 1100, 300, crs = crs, attrs = list(id = "Z2", source = "RZWP3K", zone_class = "Konservasi", area_ha = 10, n_pairs = 1L)),
    make_rect_sf(100, 400, 1100, 500, crs = crs, attrs = list(id = "Z3", source = "RZWP3K", zone_class = "Konservasi", area_ha = 10, n_pairs = 1L))
  )

  pairs <- tibble::tibble(
    id_pu     = c(1L, 2L, 3L),
    id_rtrw   = c("R1", "R2", "R3"),
    id_rzwp3k = c("Z1", "Z2", "Z3"),
    RTRW      = rep("Industri", 3),
    RZWP3K    = rep("Konservasi", 3),
    idx_serasi = rep(0, 3)
  )

  shared_lines <- sf::st_sf(
    id_pu = c(1L, 2L, 3L),
    geometry = sf::st_sfc(
      sf::st_linestring(matrix(c(100, 0, 100, 100), ncol = 2, byrow = TRUE)),
      sf::st_linestring(matrix(c(100, 200, 100, 300), ncol = 2, byrow = TRUE)),
      sf::st_linestring(matrix(c(100, 400, 100, 500), ncol = 2, byrow = TRUE)),
      crs = crs
    )
  )

  list(features = features, pairs = pairs, shared_lines = shared_lines)
}

test_that("flag_adjacent_pu_filters applies strict AND across multiple filter layers and ignores boundary touches", {
  adj <- build_multilayer_fixture()

  # Filter A overlaps R1 (50% of R1) and R2 (50% of R2), and only touches R3 boundary (x=100..150? Wait: R3 is 0..100, so x=-50..0 touches R3 edge!)
  filter_a <- dplyr::bind_rows(
    make_rect_sf(0,   0,   50, 100, crs = 32751, attrs = list(name = "A1")),
    make_rect_sf(0,   200, 50, 300, crs = 32751, attrs = list(name = "A2")),
    make_rect_sf(-50, 400, 0,  500, crs = 32751, attrs = list(name = "A_touch"))
  )

  # Filter B overlaps Z1 (20% of Z1: x=100..300) and Z3 (20% of Z3), NOT pair 2
  filter_b <- dplyr::bind_rows(
    make_rect_sf(100, 0,   300, 100, crs = 32751, attrs = list(name = "B1")),
    make_rect_sf(100, 400, 300, 500, crs = 32751, attrs = list(name = "B3"))
  )

  flagged <- flag_adjacent_pu_filters(
    x             = adj,
    filter_layers = list(Kebijakan_A = filter_a, Kebijakan_B = filter_b)
  )

  # Pair 1: R1 hit A AND Z1 hit B -> Tidak dilibatkan
  # Pair 2: hit A only -> Dilibatkan (strict AND)
  # Pair 3: R3 touched A (area = 0, ignored) & Z3 hit B -> Dilibatkan
  expect_equal(flagged$pairs$status_penafisan, c("Tidak dilibatkan", "Dilibatkan", "Dilibatkan"))
  expect_match(flagged$pairs$penafisan_layer[1], "Kebijakan_A \\(RTRW: 50\\.0%\\); Kebijakan_B \\(RZWP3K: 20\\.0%\\)")
  expect_match(flagged$pairs$penafisan_layer[2], "Kebijakan_A \\(RTRW: 50\\.0%\\)")
  expect_match(flagged$pairs$penafisan_layer[3], "Kebijakan_B \\(RZWP3K: 20\\.0%\\)")

  filtered <- filter_serasi_penafisan(flagged)
  expect_equal(filtered$pairs$id_pu, c(2L, 3L))
  expect_equal(sort(filtered$features$id), c("R2", "R3", "Z2", "Z3"))
  expect_equal(filtered$shared_lines$id_pu, c(2L, 3L))
})

test_that("flag_adjacent_pu_filters checks min_overlap_pct per individual polygon side", {
  adj <- build_multilayer_fixture()

  # R1 is 100x100 = 10,000 m2; overlap 20x100 = 2,000 m2 (20% of R1, < 2% of R1+Z1 combined)
  # R2 is 100x100 = 10,000 m2; overlap 5x100 = 500 m2 (5% of R2)
  filter_a <- dplyr::bind_rows(
    make_rect_sf(0, 0,   20, 100, crs = 32751, attrs = list(name = "A1")),
    make_rect_sf(0, 200, 5,  300, crs = 32751, attrs = list(name = "A2"))
  )

  flagged <- flag_adjacent_pu_filters(
    x               = adj,
    filter_layers   = list(LayerA = filter_a),
    min_overlap_pct = 10
  )

  expect_equal(flagged$pairs$status_penafisan, c("Tidak dilibatkan", "Dilibatkan", "Dilibatkan"))
})

test_that("flag_adjacent_pu_filters works on classic Step 2 sf inputs with paired_sf and auto-reprojects CRS", {
  # Paired rows (pre-dissolve) and dissolved idx_serasi_map
  paired <- dplyr::bind_rows(
    make_rect_sf(0,   0,   100,  100, crs = 32751, attrs = list(id = "R1", id_pu = 1L, RTRW = "Hutan",    RZWP3K = NA_character_)),
    make_rect_sf(100, 0,   1100, 100, crs = 32751, attrs = list(id = "Z1", id_pu = 1L, RTRW = NA_character_, RZWP3K = "Konservasi")),
    make_rect_sf(0,   200, 100,  300, crs = 32751, attrs = list(id = "R2", id_pu = 2L, RTRW = "Industri", RZWP3K = NA_character_)),
    make_rect_sf(100, 200, 1100, 300, crs = 32751, attrs = list(id = "Z2", id_pu = 2L, RTRW = NA_character_, RZWP3K = "Pelabuhan"))
  )

  dissolved <- dplyr::bind_rows(
    make_rect_sf(0, 0,   1100, 100, crs = 32751, attrs = list(id = "R1_Z1", id_pu = 1L, RTRW = "Hutan",    RZWP3K = "Konservasi", idx_serasi = 0)),
    make_rect_sf(0, 200, 1100, 300, crs = 32751, attrs = list(id = "R2_Z2", id_pu = 2L, RTRW = "Industri", RZWP3K = "Pelabuhan",  idx_serasi = 0.5))
  )

  # Filter layer in EPSG:4326 covering id_pu = 1's R1 polygon
  filter_wgs84 <- sf::st_transform(make_rect_sf(0, 0, 50, 100, crs = 32751), 4326)

  flagged <- flag_adjacent_pu_filters(
    x             = dissolved,
    filter_layers = list(FilterWgs = filter_wgs84),
    paired_sf     = paired
  )

  expect_s3_class(flagged, "sf")
  expect_equal(flagged$status_penafisan, c("Tidak dilibatkan", "Dilibatkan"))
  expect_match(flagged$penafisan_layer[1], "FilterWgs \\(RTRW: 50\\.0%\\)")
  expect_true(is.na(flagged$penafisan_layer[2]))

  filtered <- filter_serasi_penafisan(flagged)
  expect_equal(filtered$id_pu, 2L)
})

test_that("flag_adjacent_pu_filters handles empty/missing filter layers gracefully and filter_serasi_penafisan errors if all excluded", {
  adj <- build_multilayer_fixture()

  flagged_empty <- suppressWarnings(
    flag_adjacent_pu_filters(adj, filter_layers = list(Missing = "nonexistent_filter_layer.shp"))
  )
  expect_equal(flagged_empty$pairs$status_penafisan, rep("Dilibatkan", 3))
  expect_true(all(is.na(flagged_empty$pairs$penafisan_layer)))

  # Cover all 3 pairs so all become "Tidak dilibatkan"
  cover_all <- make_rect_sf(-10, -10, 1200, 600, crs = 32751)
  flagged_all <- flag_adjacent_pu_filters(adj, filter_layers = list(CoverAll = cover_all))
  expect_equal(flagged_all$pairs$status_penafisan, rep("Tidak dilibatkan", 3))
  expect_error(
    filter_serasi_penafisan(flagged_all),
    "Semua id_pu berstatus 'Tidak dilibatkan'"
  )
})

test_that("flag_adjacent_pu_filters supports >50% OR logic, Tertapis/Dilibatkan, n_penafisan_layers, and legal conflicts", {
  adj <- build_multilayer_fixture()

  # R1: 60% covered by Kebijakan_1 (Kawasan Hutan) AND 60% by Kebijakan_2 (LP2B) -> Tertapis + legal_conflict
  # R2: 60% covered by Kebijakan_1 (Kawasan Hutan), 20% by Kebijakan_2 -> Tertapis (single legal class)
  # R3: 40% covered by Kebijakan_1, 30% by Kebijakan_2 -> Dilibatkan, n_penafisan_layers = 2
  f1 <- dplyr::bind_rows(
    make_rect_sf(0, 0,   60, 100, crs = 32751, attrs = list(KELAS = "Kawasan Hutan")),
    make_rect_sf(0, 200, 60, 300, crs = 32751, attrs = list(KELAS = "Kawasan Hutan")),
    make_rect_sf(0, 400, 40, 500, crs = 32751, attrs = list(KELAS = "Kawasan Hutan"))
  )
  f2 <- dplyr::bind_rows(
    make_rect_sf(0, 0,   60, 100, crs = 32751, attrs = list(KELAS = "LP2B")),
    make_rect_sf(0, 200, 20, 300, crs = 32751, attrs = list(KELAS = "LP2B")),
    make_rect_sf(0, 400, 30, 500, crs = 32751, attrs = list(KELAS = "LP2B"))
  )

  flagged <- flag_adjacent_pu_filters(
    x = adj,
    filter_layers = list(
      Kebijakan_1 = list(sf = f1, class_col = "KELAS"),
      Kebijakan_2 = list(sf = f2, class_col = "KELAS")
    ),
    min_overlap_pct = 50,
    logic           = "any",
    strict_gt       = TRUE,
    status_labels   = c(excluded = "Tertapis", included = "Dilibatkan")
  )

  expect_equal(flagged$pairs$status_penafisan, c("Tertapis", "Tertapis", "Dilibatkan"))
  expect_equal(flagged$pairs$n_penafisan_layers, c(2L, 2L, 2L))
  expect_equal(flagged$pairs$legal_conflict, c(TRUE, FALSE, FALSE))
  expect_match(flagged$pairs$legal_class_rtrw[1], "^Konflik Kebijakan:")
  expect_equal(flagged$pairs$legal_class_rtrw[2], "Kawasan Hutan")
  expect_true(is.na(flagged$pairs$legal_class_rtrw[3]))
})

test_that("prepare_multilayer_alternatives and reconcile_multilayer_step2 lock legal layers and flag 1-to-many conflicts", {
  matriks <- tibble::tibble(
    class1 = c("Industri", "Kawasan Hutan", "Kawasan Hutan", "Industri", "Pariwisata"),
    class2 = c("Konservasi", "Konservasi", "Pelabuhan", "Pelabuhan", "Konservasi"),
    idx_serasi = c(0.1, 0.9, 0.4, 0.6, 0.8)
  )
  r_prio <- tibble::tibble(RTRW = c("Industri", "Kawasan Hutan", "Pariwisata"), Prioritas = c(2, 1, 2))
  z_prio <- tibble::tibble(RZWP3K = c("Konservasi", "Pelabuhan"), Prioritas = c(1, 2))

  pairs_padan <- tibble::tibble(
    id_pu              = c(1L, 2L, 3L),
    id_rtrw            = c("R1", "R2", "R3"),
    id_rzwp3k          = c("Z1", "Z1", "Z2"),
    RTRW               = c("Industri", "Industri", "Industri"),
    RZWP3K             = c("Konservasi", "Konservasi", "Pelabuhan"),
    area_ha_rtrw       = c(10, 10, 10),
    area_ha_rzwp3k     = c(50, 50, 20),
    idx_serasi         = c(0.1, 0.1, 0.6),
    idx_padu_final     = c(0.5, 0.5, 0.5),
    idx_padan          = c(0.3, 0.3, 0.55),
    status_penafisan   = c("Tertapis", "Dilibatkan", "Tertapis"),
    n_penafisan_layers = c(1L, 0L, 2L),
    legal_class_rtrw   = c("Kawasan Hutan", NA_character_, "Konflik Kebijakan: Kawasan Hutan | LP2B"),
    legal_class_rzwp3k = c(NA_character_, NA_character_, NA_character_),
    legal_conflict     = c(FALSE, FALSE, TRUE)
  )

  alts <- prepare_multilayer_alternatives(pairs_padan, matriks, r_prio, z_prio)
  expect_equal(alts$RTRW_locked, c(TRUE, FALSE, TRUE))
  expect_equal(alts$alt_RTRW[1], "Kawasan Hutan")
  expect_equal(alts$alt_RTRW[3], "Konflik Kebijakan")
  expect_equal(alts$recommendation[3], "Konflik Kebijakan (Manual)")

  # Reconciliation on original polygons: Z1 has 2 pairs (id_pu 1 -> Pelabuhan, id_pu 2 -> Konservasi) -> 1-to-many conflict!
  rtrw_v <- dplyr::bind_rows(
    make_rect_sf(0, 0,   100, 100, attrs = list(RTRW = "Industri")),
    make_rect_sf(0, 100, 100, 200, attrs = list(RTRW = "Industri")),
    make_rect_sf(0, 300, 100, 400, attrs = list(RTRW = "Industri"))
  )
  rzwp_v <- dplyr::bind_rows(
    make_rect_sf(100, 0,   300, 200, attrs = list(RZWP3K = "Konservasi")),
    make_rect_sf(100, 300, 300, 400, attrs = list(RZWP3K = "Pelabuhan"))
  )
  features_sf <- dplyr::bind_rows(
    dplyr::mutate(rtrw_v, id = paste0("R", 1:3), source = "RTRW"),
    dplyr::mutate(rzwp_v, id = paste0("Z", 1:2), source = "RZWP3K")
  )
  ml_obj <- list(features = features_sf, pairs = pairs_padan)

  recon_tbl <- tibble::tibble(
    id_pu                = c(1L, 2L, 3L),
    user_decision_rtrw   = c("Kawasan Hutan", "Pariwisata", "Kawasan Hutan"),
    user_decision_rzwp3k = c("Pelabuhan", "Konservasi", "Pelabuhan")
  )

  rec <- reconcile_multilayer_step2(recon_tbl, ml_obj, rtrw_v, rzwp_v, matriks)
  expect_equal(rec$rtrw_harmonized$Zoning_New, c("Kawasan Hutan", "Pariwisata", "Kawasan Hutan"))
  expect_equal(rec$rtrw_harmonized$Reconcile, c("Reconciled", "Reconciled", "Reconciled"))
  expect_equal(rec$rzwp3k_harmonized$Reconcile, c("Konflik Multi-Pasangan", "Unchanged"))
  expect_equal(rec$rzwp3k_harmonized$Zoning_New[1], "Konservasi")
  expect_equal(nrow(rec$conflicts_rzwp3k), 1L)
})

test_that("filter_adjacent_serasi, split eval areas, summary workbook, and multilayer bipartite plots work", {
  adj <- build_multilayer_fixture()
  adj$pairs$area_ha_rtrw   <- c(6, 4, 10)
  adj$pairs$area_ha_rzwp3k <- c(10, 10, 10)
  adj$pairs$length         <- c(1600, 2000, 1200)
  adj$pairs$idx_serasi     <- c(0.25, 0.25, 0.25)
  adj$pairs$admin          <- c("KecA_KecA", "KecA_KecA", "KecB_KecB")
  adj$pairs$fungsi         <- c("Lindung", "Budidaya", "Lindung")
  adj$pairs$id_group       <- c(1L, 1L, 2L)

  # Only pair 1 satisfies area > 5 ha, idx_serasi in [0, 0.5], and length >= 1500 m
  filtered <- filter_adjacent_serasi(adj, min_area_ha = 5, strict_area_gt = TRUE,
                                     min_idx_serasi = 0, max_idx_serasi = 0.5,
                                     min_length_m = 1500)
  expect_equal(filtered$pairs$id_pu, 1L)
  expect_equal(sort(filtered$features$id), c("R1", "Z1"))

  # build_eval_units computes separated area_eval_rtrw_ha and area_eval_rzwp3k_ha
  ev <- build_eval_units(filtered, ratio_k = 5, min_buffer_m = 100, use_voronoi = FALSE)
  expect_true(all(c("area_eval_rtrw_ha", "area_eval_rzwp3k_ha") %in% names(ev$pairs)))
  expect_true(all(c("area_eval_rtrw_ha", "area_eval_rzwp3k_ha") %in% names(ev$eval_units)))

  # export_serasi_summary_tables writes all 6 expected sheets
  tmp_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp_xlsx), add = TRUE)
  sheets <- export_serasi_summary_tables(adj$pairs, filtered$pairs, tmp_xlsx)
  expect_true(file.exists(tmp_xlsx))
  expect_equal(
    openxlsx::getSheetNames(tmp_xlsx),
    c("Overview", "By_id_group", "By_Conflict_Combination", "By_Administration", "By_SERASI_Index", "By_Function")
  )
  expect_equal(sheets$Overview$n_pairs, c(3L, 1L))

  # write_id_group_bipartite_plots works directly on multilayer pairs
  tmp_bp <- tempfile("bp_")
  on.exit(unlink(tmp_bp, recursive = TRUE), add = TRUE)
  res_bp <- write_id_group_bipartite_plots(adj$pairs, out_dir = tmp_bp, verbose = FALSE)
  expect_true(length(list.files(tmp_bp, pattern = "\\.png$")) >= 1L)

  # write_id_group_maps exports one PNG per id_group with inset, north arrow, and clean legend
  tmp_gm <- tempfile("gm_")
  on.exit(unlink(tmp_gm, recursive = TRUE), add = TRUE)
  res_gm <- write_id_group_maps(adj, eval_units_sf = ev$eval_units, out_dir = tmp_gm, use_basemap = FALSE, verbose = FALSE)
  expect_equal(length(res_gm), 2L)
  expect_true(all(file.exists(res_gm)))
})

# =============================================================================
# 04_generate_maps.R
# Generate PNG maps from FABLE downscaled Land Use Change (LUC) data
# =============================================================================
#
# Usage:
#   Rscript 04_generate_maps.R                      # every scenario with downscaled data + all diffs
#   Rscript 04_generate_maps.R "UP50 - Current Trends"   # one scenario (label from scenarios.csv) + all diffs
#   Rscript 04_generate_maps.R diff                 # diffs only, skip scenario maps
#   Rscript 04_generate_maps.R missing              # only scenarios/diffs whose maps aren't complete yet
#                                                   # (what the launchers run every time — a no-op once
#                                                   # everything exists, picks up a newly added UP otherwise)
#
# Scenarios are discovered from data/xlsx/scenarios.csv — a scenario is
# processed only if its downscaled LUC file exists on disk:
#   data/luc/downscaled_LUC_UP<up>_<ct|ndc>.rds
# (<ct|ndc> derived from whether the scenario's xlsx filename contains "NDC").
# Adding a new UP's downscaled data later needs no code changes here — the
# next run just picks it up. A difference map is generated for a given UP
# only when BOTH its Current Trends and NDC downscaled files exist.
#
# Input:
#   data/luc/downscaled_LUC_UP<n>_ct.rds / _ndc.rds  (one pair per UP that has them)
#   data/luc/id_raster.tif
#   data/shapefiles/br_states.shp
#   data/shapefiles/br_biomes.shp
#
# Output:
#   data/maps/UP<n>_ct/landcover/    landcover_<Class>_<year>.png
#   data/maps/UP<n>_ct/transitions/  outflow_<Class>_<year>.png
#                                    transition_<From>_to_<To>_<year>.png
#   data/maps/UP<n>_ndc/landcover/, /transitions/          (same shape)
#   data/maps/diff/UP<n>/landcover/  landcover_<Class>_<year>.png  (NDC - CT, diverging)
#   data/maps/diff/UP<n>/transitions/ outflow_<Class>_<year>.png
#                                     transition_<From>_to_<To>_<year>.png
#
# Required packages:
#   install.packages(c("terra", "dplyr", "RColorBrewer"))
# =============================================================================

library(terra)
library(dplyr)
library(RColorBrewer)

# =============================================================================
# 0.  Configuration
# =============================================================================

# ── Discover scenarios with downscaled LUC data ───────────────────────────────
# The UP token used for file/folder naming is read directly off the xlsx
# filename (e.g. "UP51a" out of "FABLECalculator_BRA_UP51a_NDC.xlsx"), not
# reconstructed from the numeric `up` column via sprintf("UP%d", ...) — `up`
# may not be a clean integer forever (e.g. "UP51a", a revised UP51 with
# updated Mapbiomas/IBGE land-use data, alongside the original UP51), and
# %d would error on a non-integer value. `up` itself stays purely numeric,
# used only for "which calibration is newest" (run_diff()'s per-UP pairing
# below) — never for path construction.
#
# rds paths are matched case-insensitively (list.files(ignore.case=TRUE))
# rather than a hardcoded-case sprintf() path — the person providing these
# .rds files has used both "ct"/"ndc" and "CT"/"NDC" naming at different
# times, and this also keeps the script portable to the case-sensitive
# Mac/Ubuntu launchers.
scenario_up_token <- function(file) sub(".*_(UP[0-9]+[A-Za-z]*)_.*", "\\1", file)

find_downscaled_rds <- function(up_token, pathway) {
  files <- list.files("data/luc",
                      pattern    = sprintf("^downscaled_LUC_%s_%s\\.rds$", up_token, pathway),
                      full.names = TRUE, ignore.case = TRUE)
  if (length(files) == 0) NA_character_ else files[1]
}

scenario_meta <- read.csv("data/xlsx/scenarios.csv", stringsAsFactors = FALSE)
scenario_meta$up_token <- vapply(scenario_meta$file, scenario_up_token, character(1))
scenario_meta$pathway  <- ifelse(grepl("NDC", scenario_meta$file, ignore.case = TRUE), "ndc", "ct")
scenario_meta$rds      <- mapply(find_downscaled_rds, scenario_meta$up_token, scenario_meta$pathway)
scenario_meta$dir_out  <- sprintf("data/maps/%s_%s", scenario_meta$up_token, scenario_meta$pathway)

available_meta <- scenario_meta[!is.na(scenario_meta$rds), ]
if (nrow(available_meta) == 0)
  stop("No scenarios have downscaled LUC data yet (data/luc/downscaled_LUC_<UPtoken>_<ct|ndc>.rds not found for any scenario in scenarios.csv).")

scenarios <- setNames(
  lapply(seq_len(nrow(available_meta)), function(i) {
    list(rds = available_meta$rds[i], dir_out = available_meta$dir_out[i], label = available_meta$label[i])
  }),
  sprintf("%s_%s", available_meta$up_token, available_meta$pathway)
)

cat("Scenarios with downscaled data:", paste(names(scenarios), collapse = ", "), "\n")
missing_meta <- scenario_meta[is.na(scenario_meta$rds), ]
if (nrow(missing_meta) > 0)
  cat("Skipping (no downscaled data yet):", paste(missing_meta$label, collapse = ", "), "\n")

# ── Per-scenario unit scale factor ────────────────────────────────────────────
# Different downscaling runs have reported `value` in different raw units:
# UP50's rds is in hectares (needs *0.001 to reach the "1000 ha"/kha unit the
# legend and scale_breaks are calibrated to); UP51a's rds (Mapbiomas
# Collection 10 + IBGE) turned out to already be roughly in kha, so the old
# hardcoded 0.001 undercounted its maps by ~1000x ("tudo com valor muito
# baixo" — reported directly by the user after checking the UP51a maps).
# Rather than hardcode a second magic constant (which would just repeat the
# same failure mode for the *next* differently-scaled data source), the scale
# factor is derived per scenario by cross-checking the raw downscaled total
# land area against the FABLE Calculator's own total for the same
# scenario+year (data/processed/df_scenarios.rds, already produced by
# 01_process_data.R) — both should describe the same ~850 Mha of Brazil, so
# their ratio is exactly the correction needed, whatever convention that
# scenario's downscaling run happened to use.
#
# That reference file is data/processed/df_scenarios.rds. The launchers run
# this script *before* the app has had a chance to (re)build it, so on a fresh
# clone it doesn't exist yet, and right after a new scenario is added to
# scenarios.csv it exists but doesn't contain that scenario — in both cases
# compute_scale_factor() would silently fall back to 0.001 and draw wrong maps.
# So rebuild it here first (same trigger as 02_shiny_app.R's needs_reprocess()).
processed_scenarios_stale <- function() {
  f <- "data/processed/df_scenarios.rds"
  if (!file.exists(f)) return(TRUE)
  if (!setequal(unique(readRDS(f)$scenario), scenario_meta$label)) return(TRUE)
  src <- c("data/xlsx/scenarios.csv", file.path("data/xlsx", scenario_meta$file))
  max(file.info(src[file.exists(src)])$mtime) > file.info(f)$mtime
}
if (processed_scenarios_stale()) {
  cat("data/processed/df_scenarios.rds is missing or out of date — running 01_process_data.R first.\n")
  # own environment: it defines its own `scenario_meta` etc. that must not clobber ours
  suppressPackageStartupMessages(source("01_process_data.R", local = new.env()))
}
df_scenarios_calc <- if (file.exists("data/processed/df_scenarios.rds")) {
  readRDS("data/processed/df_scenarios.rds")
} else {
  message("data/processed/df_scenarios.rds not found — falling back to the legacy hardcoded 0.001 scale factor for every scenario. Run 01_process_data.R first if maps come out at the wrong scale.")
  NULL
}
# Other Land = CalcOtherLand + NewOtherLand, as on the Land Use tab (landuse_map):
# the downscaled "otherland" class includes the recently-converted stock too.
# Omitting it understated the reference total whenever the rds starts at a year
# where NewOtherLand is already > 0 (UP51b from 2020: 0.29%, so its maps came
# out 0.29% low). Rds that start at 2000 (NewOtherLand = 0) are unaffected.
# CalcNewForest is in too: the rds' "newforest" class counts in the raw total
# now that it is no longer dropped (it is 0 in 2020, where the reference year
# lands, so today's factors don't move — this just keeps the two sides equal).
CALC_AREA_COLS <- c("CalcForest", "CalcNewForest", "CalcCropland", "CalcPasture", "CalcOtherLand", "NewOtherLand", "CalcUrban")

compute_scale_factor <- function(luc, label) {
  fallback <- 0.001
  if (is.null(df_scenarios_calc)) return(fallback)
  calc_rows <- df_scenarios_calc[df_scenarios_calc$scenario == label, ]
  if (nrow(calc_rows) == 0) return(fallback)
  common_years <- intersect(unique(luc$year), as.integer(calc_rows$Year))
  if (length(common_years) == 0) return(fallback)
  ref_year  <- min(common_years)
  raw_total <- sum(luc$value[luc$year == ref_year & !is.na(luc$lu.to)], na.rm = TRUE)
  calc_row  <- calc_rows[as.integer(calc_rows$Year) == ref_year, ][1, ]
  calc_total_kha <- sum(as.numeric(calc_row[, CALC_AREA_COLS]), na.rm = TRUE)
  if (!is.finite(raw_total) || raw_total == 0 || !is.finite(calc_total_kha)) return(fallback)
  factor <- calc_total_kha / raw_total
  cat(sprintf("  Scale factor for %s: %.6f (reference year %d: raw total %.0f vs Calculator total %.1f kha)\n",
             label, factor, ref_year, raw_total, calc_total_kha))
  factor
}

args <- commandArgs(trailingOnly = TRUE)
diff_only <- FALSE
missing_only <- FALSE
if (length(args) > 0) {
  arg <- trimws(args[1])
  if (tolower(arg) == "diff") {
    diff_only <- TRUE
  } else if (tolower(arg) == "missing") {
    missing_only <- TRUE
    # in this mode a scenario/diff that's incomplete is topped up file by file:
    # every PNG (or ".nodiff" marker) that already exists is left alone, so
    # adding a new map type only generates that type, not the whole set again.
  } else {
    match_label <- available_meta$label[tolower(available_meta$label) == tolower(arg)]
    if (length(match_label) == 1) {
      key <- names(scenarios)[sapply(scenarios, function(s) s$label == match_label)]
      scenarios <- scenarios[key]
    } else {
      stop("Unknown argument '", arg, "'. Use: diff | a scenario label from scenarios.csv (with downscaled data), e.g. \"UP50 - Current Trends\"")
    }
  }
}

brazil_ext <- ext(-75, -33, -36, 6.75)

# TRUE when, in "missing" mode, this output already exists (a diff may have left
# a ".nodiff" marker instead of a PNG) — callers skip the work for it.
already_done <- function(out_file) {
  missing_only && (file.exists(out_file) || file.exists(sub("\\.png$", ".nodiff", out_file)))
}

# Same breaks as LAND_BREAKS in the MAgPIE scenario viewer (whole numbers, 0.001
# kept as the "greater than zero" cut) — explicit user request, so the legends of
# both apps' area maps read identically. Was c(0, 0.001, 5.9, 16.8, 37.3, 71.1,
# 130.4, 211.5, 260, 310).
scale_breaks <- c(0, 0.001, 6, 17, 37, 71, 130, 212, 260, 310)

class_palettes <- list(
  Forest    = brewer.pal(9, "Greens"),
  NewForest = brewer.pal(9, "Greens"),   # same green as Forest, own value scale below
  Cropland  = brewer.pal(9, "Reds"),
  Pasture   = brewer.pal(9, "Purples"),
  OtherLand = brewer.pal(9, "RdPu"),
  Urban     = brewer.pal(9, "Greys")
)

luc_classes <- names(class_palettes)

# NewForest (afforested land) uses Forest's green palette AND the same 0-310
# scale_breaks as every other class (explicit user request, so maps stay
# comparable across classes). Note its cells only hold 0-15 thousand ha, so on
# this scale the map is mostly the palest greens — that is the scale, not a bug.

# Different downscaling runs have used different casing for lu.to/lu.from
# (UP50's rds: "Forest", "Cropland", ... already Title Case; UP51a's rds:
# "forest", "cropland", "newforest", ... all lowercase). Normalizing to the
# canonical spelling right after reading means every downstream filter/palette
# lookup (which is hardcoded to luc_classes' Title Case) works regardless of
# source casing. "newforest" maps to NewForest like the others; an rds that
# has no such class at all (UP50, UP48, UP46) is detected by luc_has_class()
# and gets a ".noclass" marker instead of a misleading all-zero map.
LUC_CLASS_CANONICAL <- setNames(luc_classes, tolower(luc_classes))
luc_has_class <- function(luc, cls) any(luc$lu.to == cls, na.rm = TRUE)
normalize_luc_classes <- function(df) {
  df %>% mutate(lu.to = unname(LUC_CLASS_CANONICAL[tolower(lu.to)]),
                lu.from = unname(LUC_CLASS_CANONICAL[tolower(lu.from)]))
}

key_transitions <- list(
  list(from = "Forest",    to = "Cropland",  pal = brewer.pal(9, "Reds")),
  list(from = "Forest",    to = "Pasture",   pal = brewer.pal(9, "Purples")),
  list(from = "Cropland",  to = "Forest",    pal = brewer.pal(9, "Greens")),
  list(from = "Pasture",   to = "Cropland",  pal = brewer.pal(9, "Reds")),
  list(from = "OtherLand", to = "Cropland",  pal = brewer.pal(9, "Reds")),
  list(from = "Pasture",   to = "NewForest", pal = brewer.pal(9, "Greens")),
  list(from = "Cropland",  to = "NewForest", pal = brewer.pal(9, "Greens")),
  list(from = "OtherLand", to = "NewForest", pal = brewer.pal(9, "Greens"))
)

# Difference map (NDC - CT): diverging RdBu, blue = NDC more, red = NDC less
# 1001 colours so white sits exactly at 0 (each step = 0.62 * 1000 ha)
diff_ceil <- 310
diff_pal  <- colorRampPalette(brewer.pal(11, "RdBu"))(1001)

# =============================================================================
# 1.  Shared spatial objects
# =============================================================================

id_raster    <- rast("data/luc/id_raster.tif")
brazil_states <- vect("data/shapefiles/br_states.shp")
brazil_biomes <- vect("data/shapefiles/br_biomes.shp")

cat("ID raster loaded:", nrow(id_raster), "rows x", ncol(id_raster), "cols\n")

# =============================================================================
# 2.  Helper: classify id_raster with a data frame of id_c -> value
# =============================================================================

to_raster <- function(df) {
  if (nrow(df) == 0) {
    # A genuinely empty class/year/transition slice (confirmed for UP51a:
    # Urban never loses area to any other class in any year — zero outflow
    # rows exist at all, not just for one year) — classify() itself requires
    # a non-empty reclass matrix, so this isn't "missing data" to skip, it's
    # a real all-zero result. Every valid (non-NA) id_raster cell becomes 0;
    # cells outside Brazil (already NA in id_raster) stay NA, same as the
    # normal path below. A subsequent diff of two all-zero rasters correctly
    # falls into plot_diff()'s existing "no difference" (.nodiff) branch.
    r <- classify(id_raster, cbind(-Inf, Inf, 0))
    return(terra::extend(r, brazil_ext))
  }
  reclass_mat <- as.matrix(df[, c("id_c", "value")])
  r <- classify(id_raster, reclass_mat, others = NA)
  terra::extend(r, brazil_ext)
}

# Draws an area map with the shared 0-310 class legend. A raster holding a single
# value (all zero: NewForest in Current Trends, a class with no outflow, ...) is
# NOT handed to plot(breaks = ) — some terra versions then ignore the breaks and
# paint the whole country in the darkest colour with a single legend square.
# Instead the value is mapped to its class by hand and drawn as a categorical
# raster with every class in the legend (all_levels), so the result is the same
# (lightest colour = 0, full legend) on any machine.
plot_area_map <- function(r, pal) {
  rng <- unlist(terra::global(r, "range", na.rm = TRUE))
  if (all(is.finite(rng)) && rng[1] != rng[2]) {
    plot(r, col = pal, breaks = scale_breaks, legend = "bottomright",
         mar = c(1.5, 0.5, 4, 0.5), plg = list(title = "1000 ha", cex = 0.8))
    return(invisible(NULL))
  }
  nb  <- length(scale_breaks) - 1
  v   <- if (is.finite(rng[1])) min(max(rng[1], scale_breaks[1]), scale_breaks[nb + 1] - 1e-6) else 0
  cls <- which(v >= scale_breaks[1:nb] & v < scale_breaks[2:(nb + 1)])[1]
  rc  <- terra::classify(r * 0 + cls, cbind(cls - 0.5, cls + 0.5, cls), include.lowest = TRUE)
  levels(rc) <- data.frame(id = 1:nb,
                           label = paste(scale_breaks[1:nb], scale_breaks[2:(nb + 1)], sep = " - "))
  plot(rc, col = pal, type = "classes", all_levels = TRUE, legend = "bottomright",
       mar = c(1.5, 0.5, 4, 0.5), plg = list(title = "1000 ha", cex = 0.8))
  invisible(NULL)
}

# =============================================================================
# 3.  Map generation (one scenario at a time)
# =============================================================================

run_scenario <- function(sc) {

  cat("\n============================================================\n")
  cat(" Scenario:", sc$label, "\n")
  cat(" Output:  ", sc$dir_out, "\n")
  cat("============================================================\n")

  dir.create(file.path(sc$dir_out, "landcover"),   showWarnings = FALSE, recursive = TRUE)
  dir.create(file.path(sc$dir_out, "transitions"), showWarnings = FALSE, recursive = TRUE)

  luc <- readRDS(sc$rds) |>
    rename(year = times) |>
    mutate(
      id_c = ifelse(grepl("_a$", ns),
                    as.numeric(sub("_a$", "", ns)) + 1e6,
                    as.numeric(ns)),
      year = as.integer(year)
    ) |>
    normalize_luc_classes()

  cat("LUC rows:", nrow(luc), "| Years:", paste(sort(unique(luc$year)), collapse = ", "), "\n")
  scale_factor <- compute_scale_factor(luc, sc$label)

  # --- Part 1: Land Cover Maps ---
  cat("\n--- Part 1: Land Cover ---\n")

  for (cls in luc_classes) {
    pal <- class_palettes[[cls]]
    # A downscaling run that never had this class (the UP50/48/46 rds have no
    # "newforest") would give an all-zero map that reads as "no afforestation";
    # leave a marker instead so the app can say the data isn't there.
    if (!luc_has_class(luc, cls)) {
      writeLines(character(0), file.path(sc$dir_out, "landcover", sprintf("landcover_%s.noclass", cls)))
      cat("  Skipping", cls, "- the downscaled data has no such class\n")
      next
    }
    for (yr in sort(unique(luc$year))) {
      out_file  <- file.path(sc$dir_out, "landcover",
                             sprintf("landcover_%s_%d.png", cls, yr))
      if (already_done(out_file)) next

      df_yr <- luc |>
        filter(lu.to == cls, year == yr) |>
        group_by(id_c) |>
        summarise(value = sum(value, na.rm = TRUE) * scale_factor, .groups = "drop")

      total_mha <- sum(df_yr$value) / 1000
      r         <- to_raster(df_yr)

      png(out_file, width = 820, height = 780, res = 100)
      plot_area_map(r, pal)
      title(main = sprintf("%s\n%s | %d | Total: %.2f Mha", sc$label, cls, yr, total_mha),
            adj = 1, cex.main = 0.9)
      terra::plot(brazil_states, border = "lightgray", lwd = 0.1, add = TRUE)
      terra::plot(brazil_biomes, border = "black",     lwd = 1,   add = TRUE)
      dev.off()
      cat("  Saved:", out_file, "\n")
    }
  }

  # --- Part 2a: Total outflow FROM each class ---
  cat("\n--- Part 2a: Outflows ---\n")

  for (cls in luc_classes) {
    if (cls == "NewForest") next   # afforested land never converts back: no outflow exists
    pal <- class_palettes[[cls]]
    for (yr in sort(unique(luc$year))) {
      out_file  <- file.path(sc$dir_out, "transitions",
                             sprintf("outflow_%s_%d.png", cls, yr))
      if (already_done(out_file)) next

      df_yr <- luc |>
        filter(lu.from == cls, lu.to != cls, year == yr) |>
        group_by(id_c) |>
        summarise(value = sum(value, na.rm = TRUE) * scale_factor, .groups = "drop")

      total_mha <- sum(df_yr$value) / 1000
      r         <- to_raster(df_yr)

      png(out_file, width = 820, height = 780, res = 100)
      plot_area_map(r, pal)
      title(main = sprintf("%s\nLoss of %s | %d | Total: %.2f Mha", sc$label, cls, yr, total_mha),
            adj = 1, cex.main = 0.9)
      terra::plot(brazil_states, border = "lightgray", lwd = 0.1, add = TRUE)
      terra::plot(brazil_biomes, border = "black",     lwd = 1,   add = TRUE)
      dev.off()
      cat("  Saved:", out_file, "\n")
    }
  }

  # --- Part 2b: Key transition pairs ---
  cat("\n--- Part 2b: Key transitions ---\n")

  for (tr in key_transitions) {
    # same reasoning as the land cover maps: no New Forest class, no map
    if (!luc_has_class(luc, tr$to)) next
    for (yr in sort(unique(luc$year))) {
      label     <- sprintf("%s_to_%s", tr$from, tr$to)
      out_file  <- file.path(sc$dir_out, "transitions",
                             sprintf("transition_%s_%d.png", label, yr))
      if (already_done(out_file)) next

      df_yr <- luc |>
        filter(lu.from == tr$from, lu.to == tr$to, year == yr) |>
        group_by(id_c) |>
        summarise(value = sum(value, na.rm = TRUE) * scale_factor, .groups = "drop")

      total_mha <- sum(df_yr$value) / 1000
      r         <- to_raster(df_yr)

      png(out_file, width = 820, height = 780, res = 100)
      plot_area_map(r, tr$pal)
      title(main = sprintf("%s\n%s -> %s | %d | Total: %.2f Mha", sc$label, tr$from, tr$to, yr, total_mha),
            adj = 1, cex.main = 0.9)
      terra::plot(brazil_states, border = "lightgray", lwd = 0.1, add = TRUE)
      terra::plot(brazil_biomes, border = "black",     lwd = 1,   add = TRUE)
      dev.off()
      cat("  Saved:", out_file, "\n")
    }
  }

  cat("\nScenario", sc$label, "done.\n")
}

# =============================================================================
# 4.  Difference maps (NDC - CT), one per UP that has both pathways downscaled
# =============================================================================

load_luc <- function(rds_path) {
  readRDS(rds_path) |>
    rename(year = times) |>
    mutate(
      id_c = ifelse(grepl("_a$", ns),
                    as.numeric(sub("_a$", "", ns)) + 1e6,
                    as.numeric(ns)),
      year = as.integer(year)
    ) |>
    normalize_luc_classes()
}

run_diff_for_up <- function(up_token, ct_rds, ct_label, ndc_rds, ndc_label) {

  dir_diff <- sprintf("data/maps/diff/%s", up_token)
  cat("\n============================================================\n")
  cat(" Difference maps (NDC - CT), ", up_token, "\n")
  cat(" Output:  ", dir_diff, "\n")
  cat("============================================================\n")

  dir.create(file.path(dir_diff, "landcover"),   showWarnings = FALSE, recursive = TRUE)
  dir.create(file.path(dir_diff, "transitions"), showWarnings = FALSE, recursive = TRUE)

  luc_ct  <- load_luc(ct_rds)
  luc_ndc <- load_luc(ndc_rds)
  # CT and NDC of the same UP normally share a downscaling run/convention,
  # but each gets its own cross-checked scale factor anyway rather than
  # assuming that — cheap to compute, and correct even if they ever diverge.
  scale_ct  <- compute_scale_factor(luc_ct,  ct_label)
  scale_ndc <- compute_scale_factor(luc_ndc, ndc_label)

  years <- sort(unique(luc_ct$year))

  plot_diff <- function(r_diff, title_text, out_file, ceil = diff_ceil) {
    mm <- as.numeric(minmax(r_diff, compute = TRUE))
    if (is.finite(mm[1]) && mm[1] == mm[2]) {
      writeLines(character(0), sub("\\.png$", ".nodiff", out_file))
      cat("  No diff:", sub("\\.png$", ".nodiff", out_file), "\n")
      return(invisible(NULL))
    }

    png(out_file, width = 820, height = 780, res = 100)
    plot(r_diff,
         col    = diff_pal,
         range  = c(-ceil, ceil),
         legend = "bottomright",
         mar    = c(1.5, 0.5, 4, 0.5),
         plg    = list(title = "1000 ha", cex = 0.8))
    title(main = title_text, adj = 1, cex.main = 0.9)
    terra::plot(brazil_states, border = "lightgray", lwd = 0.1, add = TRUE)
    terra::plot(brazil_biomes, border = "black",     lwd = 1,   add = TRUE)
    dev.off()
    cat("  Saved:", out_file, "\n")
  }

  # --- Part 1: Land Cover ---
  cat("\n--- Part 1: Land Cover ---\n")

  for (cls in luc_classes) {
    # needs the class in BOTH runs, same reasoning as in run_scenario()
    if (!luc_has_class(luc_ct, cls) || !luc_has_class(luc_ndc, cls)) {
      writeLines(character(0), file.path(dir_diff, "landcover", sprintf("landcover_%s.noclass", cls)))
      cat("  Skipping", cls, "- not in both downscaled runs\n")
      next
    }
    for (yr in years) {
      out_file <- file.path(dir_diff, "landcover", sprintf("landcover_%s_%d.png", cls, yr))
      if (already_done(out_file)) next

      df_ct  <- luc_ct  |> filter(lu.to == cls, year == yr) |>
                group_by(id_c) |> summarise(value = sum(value) * scale_ct, .groups = "drop")
      df_ndc <- luc_ndc |> filter(lu.to == cls, year == yr) |>
                group_by(id_c) |> summarise(value = sum(value) * scale_ndc, .groups = "drop")

      r_diff    <- to_raster(df_ndc) - to_raster(df_ct)
      delta_mha <- (sum(df_ndc$value) - sum(df_ct$value)) / 1000

      plot_diff(r_diff,
                sprintf("Difference (NDC - CT)\n%s | %d | %+.2f Mha", cls, yr, delta_mha),
                out_file)
    }
  }

  # --- Part 2a: Outflows ---
  cat("\n--- Part 2a: Outflows ---\n")

  for (cls in luc_classes) {
    if (cls == "NewForest") next   # nothing ever leaves it, see run_scenario()
    for (yr in years) {
      out_file <- file.path(dir_diff, "transitions", sprintf("outflow_%s_%d.png", cls, yr))
      if (already_done(out_file)) next

      df_ct  <- luc_ct  |> filter(lu.from == cls, lu.to != cls, year == yr) |>
                group_by(id_c) |> summarise(value = sum(value) * scale_ct, .groups = "drop")
      df_ndc <- luc_ndc |> filter(lu.from == cls, lu.to != cls, year == yr) |>
                group_by(id_c) |> summarise(value = sum(value) * scale_ndc, .groups = "drop")

      r_diff    <- to_raster(df_ndc) - to_raster(df_ct)
      delta_mha <- (sum(df_ndc$value) - sum(df_ct$value)) / 1000

      plot_diff(r_diff,
                sprintf("Difference (NDC - CT)\nLoss of %s | %d | %+.2f Mha", cls, yr, delta_mha),
                out_file)
    }
  }

  # --- Part 2b: Key transitions ---
  cat("\n--- Part 2b: Key transitions ---\n")

  for (tr in key_transitions) {
    if (!luc_has_class(luc_ct, tr$to) || !luc_has_class(luc_ndc, tr$to)) next
    label <- sprintf("%s_to_%s", tr$from, tr$to)
    for (yr in years) {
      out_file <- file.path(dir_diff, "transitions", sprintf("transition_%s_%d.png", label, yr))
      if (already_done(out_file)) next

      df_ct  <- luc_ct  |> filter(lu.from == tr$from, lu.to == tr$to, year == yr) |>
                group_by(id_c) |> summarise(value = sum(value) * scale_ct, .groups = "drop")
      df_ndc <- luc_ndc |> filter(lu.from == tr$from, lu.to == tr$to, year == yr) |>
                group_by(id_c) |> summarise(value = sum(value) * scale_ndc, .groups = "drop")

      r_diff    <- to_raster(df_ndc) - to_raster(df_ct)
      delta_mha <- (sum(df_ndc$value) - sum(df_ct$value)) / 1000

      plot_diff(r_diff,
                sprintf("Difference (NDC - CT)\n%s -> %s | %d | %+.2f Mha", tr$from, tr$to, yr, delta_mha),
                out_file)
    }
  }

  cat("\nDifference maps for", up_token, "done.\n")
}

run_diff <- function() {
  # Grouped by up_token (the literal "UP51a"/"UP50"/... string from the
  # filename), not the numeric `up` column — two rows only pair up for a
  # diff when they're the exact same calibration, and up_token is what
  # actually identifies that (up itself is just a ranking number now, see
  # the comment above scenario_up_token()).
  up_tokens <- sort(unique(available_meta$up_token))
  for (tok in up_tokens) {
    rows <- available_meta[available_meta$up_token == tok, ]
    ct_row  <- rows[rows$pathway == "ct", ]
    ndc_row <- rows[rows$pathway == "ndc", ]
    if (nrow(ct_row) == 1 && nrow(ndc_row) == 1) {
      if (missing_only && maps_complete(sprintf("data/maps/diff/%s", tok))) {
        cat("Up to date, skipping difference maps for", tok, "\n")
        next
      }
      run_diff_for_up(tok, ct_row$rds[1], ct_row$label[1], ndc_row$rds[1], ndc_row$label[1])
    } else {
      cat("\nSkipping diff for", tok, "— needs both Current Trends and NDC downscaled data.\n")
    }
  }
}

# =============================================================================
# 5.  Run
# =============================================================================

# A scenario/diff counts as complete once the very last file its run writes
# exists (the last key transition in the last year — the only one that can't
# be there after an interrupted run). A diff may instead leave a ".nodiff"
# marker in that slot when the two scenarios are numerically identical.
last_transition <- function(to_new_forest = TRUE) {
  keys <- if (to_new_forest) key_transitions else
    Filter(function(tr) tr$to != "NewForest", key_transitions)
  tr <- keys[[length(keys)]]
  sprintf("transition_%s_to_%s_2050", tr$from, tr$to)
}
# Also requires the NewForest land-cover slot to be settled (its last PNG, a
# ".nodiff", or the ".noclass" marker for runs without that class) — a folder
# generated before NewForest existed isn't "complete", and `missing` mode then
# tops it up with just those files.
maps_complete <- function(dir) {
  # runs without the NewForest class have no *_to_NewForest maps
  last_file <- last_transition(!file.exists(file.path(dir, "landcover", "landcover_NewForest.noclass")))
  any(file.exists(file.path(dir, "transitions", paste0(last_file, c(".png", ".nodiff"))))) &&
    any(file.exists(file.path(dir, "landcover",
                              c("landcover_NewForest_2050.png", "landcover_NewForest_2050.nodiff",
                                "landcover_NewForest.noclass"))))
}

if (!diff_only) for (sc in scenarios) {
  if (missing_only && maps_complete(sc$dir_out)) {
    cat("Up to date, skipping:", sc$label, "\n")
    next
  }
  run_scenario(sc)
}
run_diff()

cat("\nAll done.\n")

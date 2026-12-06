#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 12_supp_table_initial_population.R
#
# Purpose:
#   Supplementary table: resident and introduced individuals per age class at
#   the start of the scenario simulations, for each introduction intensity.
#
# Inputs:
#   initial_population_summary.csv, written by script 03 (local) or
#   cluster_files/3_create_sim_files.R (cluster: <nemo dir>/input_files/).
#   Use the cluster copy for the final table: that is what was simulated.
#   optional: manuscript/supplementary/parameterization/parameterization_runs
#             (calibration runs, local only) for equilibrium mean +- SE
#
# Outputs:
#   output/analysis/tables/TableS_initial_population.csv
#   LaTeX rows printed to the console
#
# Notes:
#   - All scenarios start from the same burn-in state (1 replicate, year 500),
#     so the starting numbers are exact (no SE).
#   - Residents displaced by planting were redistributed at random over the
#     unplanted patches (refill_sylvatica_to_baseline() in script 03), so the
#     resident numbers are identical for all intensities and configurations.
#   - Introduced individuals enter stage 1 (PLANTING_SCHEME = c(0, 20, 0, 0)),
#     i.e. the sapling class (ages 1-3; pop_age_structure {0, 1, 4, 40}).
# ------------------------------------------------------------------------------

suppressPackageStartupMessages(library(data.table))

INIT_SUMMARY <- "input/input_files/initial_population_summary_cluster.csv"  # from the cluster runs

N_PATCHES  <- 625
PATCH_M2   <- 16
STAND_HA   <- N_PATCHES * PATCH_M2 / 1e4   # = 1 ha, so counts = ind./ha
PER_PATCH  <- 20                           # introduced saplings per planted patch
AGE_LABELS <- c("Seedlings", "Saplings", "Juveniles", "Adults")  # stage 0..3

ini <- fread(INIT_SUMMARY)

# every layout and replicate within an intensity must start identically
chk <- unique(ini[, !c("sim_name", "configuration", "run_id")])
stopifnot(nrow(chk) == uniqueN(ini$prop_orientalis))

tab <- rbindlist(lapply(seq_len(nrow(chk)), function(i) {
  r <- chk[i]
  data.table(
    intensity        = r$prop_orientalis,
    planted_patches  = r$ori_stage1 / PER_PATCH,
    planted_area_ha  = r$ori_stage1 / PER_PATCH * PATCH_M2 / 1e4,
    age_class        = factor(AGE_LABELS, levels = AGE_LABELS),
    resident_per_ha  = unlist(r[, paste0("syl_stage", 0:3), with = FALSE]) / STAND_HA,
    introduced_per_ha = unlist(r[, paste0("ori_stage", 0:3), with = FALSE]) / STAND_HA
  )
}))
setorder(tab, intensity, age_class)

dir.create("output/analysis/tables", recursive = TRUE, showWarnings = FALSE)
fwrite(tab, "output/analysis/tables/TableS_initial_population.csv")
print(tab)

cat(sprintf(
  "\nPlanting density within planted patches: %s ind./ha (%d per %d m2 patch)\n",
  format(PER_PATCH / PATCH_M2 * 1e4, big.mark = ","), PER_PATCH, PATCH_M2
))

# ---- LaTeX rows (intensity and area only on the first row of each block) ----
fmt <- function(x) ifelse(x == 0, "--", prettyNum(x, big.mark = ","))
tab[, first := age_class == AGE_LABELS[1]]
tab[, block_end := age_class == AGE_LABELS[4] & intensity != max(intensity)]
tex <- tab[, sprintf("%s & %s & %s & %s & %s \\\\%s",
                     ifelse(first, paste0(intensity * 100, "\\%"), ""),
                     ifelse(first, sprintf("%.2f", planted_area_ha), ""),
                     age_class, fmt(resident_per_ha), fmt(introduced_per_ha),
                     ifelse(block_end, " \\midrule", ""))]
cat("\n", paste(tex, collapse = "\n"), "\n", sep = "")

# ---- optional: equilibrium stand structure from the calibration runs --------
# Year-500 mean, SD and SE over the replicates of the retained K/b combination
# (dispersed_p25_r01, neutral, 20 replicates). These are total individuals of
# all genotypes; demography is genotype-blind without selection. SD shows
# whether the single burn-in used for the scenarios is a typical draw.
# Only runs if the (git-ignored) calibration outputs exist locally.
runs_root <- "manuscript/supplementary/parameterization/parameterization_runs"
if (dir.exists(runs_root)) {
  f <- list.files(runs_root, pattern = "_k30_b0\\.03\\.txt$",
                  recursive = TRUE, full.names = TRUE)
  f <- f[grepl("/run/", gsub("\\\\", "/", f))]
  stopifnot(length(f) >= 1)
  cal <- rbindlist(lapply(f, function(x) {
    hdr  <- names(fread(x, nrows = 0))
    cols <- intersect(c("replicate", "generation", paste0("a", 0:3, ".tot")), hdr)
    if (!"a0.tot" %in% cols) cols <- c(cols, "off.tot")   # older outputs
    dt <- fread(x, select = cols)
    setnames(dt, "off.tot", "a0.tot", skip_absent = TRUE)
    dt[generation == 500, c("replicate", paste0("a", 0:3, ".tot")), with = FALSE]
  }))
  cal <- melt(cal, id.vars = "replicate", variable.name = "stage", value.name = "N")
  cal_sum <- cal[, .(mean_per_ha = mean(N) / STAND_HA,
                     sd_per_ha   = sd(N) / STAND_HA,
                     se_per_ha   = sd(N) / sqrt(.N) / STAND_HA,
                     n_reps      = .N), by = stage]
  cal_sum[, age_class := AGE_LABELS[as.integer(sub("a(\\d)\\.tot", "\\1", stage)) + 1]]
  cat("\nCalibration runs (K = 30, b = 0.03), year 500:\n")
  print(cal_sum[, .(age_class, mean_per_ha, sd_per_ha, se_per_ha, n_reps)], digits = 4)
}

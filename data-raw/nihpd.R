# Build R/sysdata.rda from the NIHPD Objective 2 pediatric MRI templates using
# RMINC and mincresample.
#
# Source: NIHPD Objective 2 asymmetric pediatric MRI templates
# (nihpd_obj2_asym_minc2), 11 age bins from 0 to 60 months, available from the
# McConnell Brain Imaging Centre, Montreal Neurological Institute, McGill
# University:
#   https://www.bic.mni.mcgill.ca/ServicesAtlases/NIHPD-obj2
#
# Licence: LicenseRef-HPND-MNI. See inst/COPYRIGHTS for the full copyright and
# permission notice (Copyright (C) 1993-2004 Vladimir S. Fonov, Louis Collins,
# McConnell Brain Imaging Centre, Montreal Neurological Institute, McGill
# University).
#
# Citations:
# - Fonov VS, Evans AC, McKinstry RC, Almli CR, Collins DL (2009). Unbiased
#   nonlinear average age-appropriate brain templates from birth to adulthood.
#   NeuroImage, 47(Suppl 1):S102.
#   https://doi.org/10.1016/S1053-8119(09)70884-5
# - Fonov V, Evans AC, Botteron K, Almli CR, McKinstry RC, Collins DL, Brain
#   Development Cooperative Group (2011). Unbiased average age-appropriate
#   atlases for pediatric studies. NeuroImage, 54(1):313-327.
#   https://doi.org/10.1016/j.neuroimage.2010.07.033
#
# Requirements: RMINC and mincresample (from minc-toolkit-v2) on PATH.
#
# Usage:
#   Rscript data-raw/nihpd.R /path/to/nihpd_obj2_asym_minc2
#
# Processing:
# 1. Resample each 1 mm MINC2 volume (159 x 233 x 195 in z, y, x order) to
#    2 mm isotropic (80 x 117 x 98 in z, y, x; 98 x 117 x 80 in R x, y, z order
#    from RMINC::mincArray()) with mincresample (-trilinear -double) centred on
#    each 2 x 2 x 2 voxel block.
# 2. Threshold the resampled 44-60 month brain mask at >= 0.5 and write a
#    binary 2 mm mask with RMINC::mincWriteVolume().
# 3. Fit the voxelwise linear model T2w ~ age across all 11 age bins (n = 11,
#    df = 9, using each bin midpoint in months) inside the 2 mm brain mask with
#    RMINC::mincLm().
# 4. Extract four aligned 98 x 117 x 80 integer arrays with RMINC::mincArray():
#    - nihpd_anatomy: 44-60 month T1w template rounded to integers (0 to 100).
#    - nihpd_stats: tvalue-age inside the brain mask (0 outside), stored * 100.
#    - nihpd_effect: beta-age inside the brain mask (0 outside), stored * 100.
#    - nihpd_labels: 0 outside the brain mask, 1 inside with anatomy < 85 (CSF
#      and grey matter), 2 inside with anatomy >= 85 (white matter).

suppressPackageStartupMessages(library(RMINC))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) {
  stop("Usage: Rscript data-raw/nihpd.R <nihpd_dir>")
}
src_dir <- args[1]
if (!dir.exists(src_dir)) {
  stop("Input directory does not exist: ", src_dir)
}

mincresample <- Sys.which("mincresample")
if (!nzchar(mincresample)) {
  stop("mincresample is not on PATH. Load minc-toolkit-v2 before running this script.")
}

bins <- data.frame(
  tag = c("00-02", "02-05", "05-08", "08-11", "11-14", "14-17",
          "17-21", "21-27", "27-33", "33-44", "44-60"),
  age = c(1.0, 3.5, 6.5, 9.5, 12.5, 15.5, 19.0, 24.0, 30.0, 38.5, 52.0),
  stringsAsFactors = FALSE
)

f_t1_1mm <- file.path(src_dir, "nihpd_asym_44-60_t1w.mnc")
f_mask_1mm <- file.path(src_dir, "nihpd_asym_44-60_mask.mnc")
bins$t2w_1mm <- file.path(src_dir, sprintf("nihpd_asym_%s_t2w.mnc", bins$tag))

required_files <- c(f_t1_1mm, f_mask_1mm, bins$t2w_1mm)
missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files) > 0L) {
  stop("Missing input MINC files: ", paste(missing_files, collapse = ", "))
}

# Inspect the 1 mm grid in file order (z, y, x) and compute the centred 2 mm
# grid in world order (x, y, z) for mincresample.
sizes_1mm <- minc.dimensions.sizes(f_t1_1mm)
seps_1mm <- minc.separation.sizes(f_t1_1mm)
if (!all(seps_1mm == 1)) {
  stop("Expected 1 mm positive step sizes, got: ", paste(seps_1mm, collapse = ", "))
}
start_2mm <- as.numeric(mincConvertVoxelToWorld(f_t1_1mm, 0.5, 0.5, 0.5))
nelem_2mm <- as.integer(ceiling(rev(sizes_1mm) / 2))

tmp_dir <- tempfile("nihpd-2mm-")
dir.create(tmp_dir, recursive = TRUE)
on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

resample_to_2mm <- function(infile, outfile) {
  status <- system2(
    mincresample,
    c(
      "-2", "-clobber", "-quiet", "-trilinear", "-double",
      "-step", "2", "2", "2",
      "-nelements", as.character(nelem_2mm),
      "-start", as.character(start_2mm),
      infile, outfile
    )
  )
  if (!identical(status, 0L)) {
    stop("mincresample failed (exit ", status, ") for: ", infile)
  }
}

f_t1_2mm <- file.path(tmp_dir, "nihpd_asym_44-60_t1w_2mm.mnc")
f_mask_soft <- file.path(tmp_dir, "nihpd_asym_44-60_mask_soft_2mm.mnc")
f_mask_2mm <- file.path(tmp_dir, "nihpd_asym_44-60_mask_2mm.mnc")
bins$t2w <- file.path(tmp_dir, sprintf("nihpd_asym_%s_t2w_2mm.mnc", bins$tag))

resample_to_2mm(f_t1_1mm, f_t1_2mm)
resample_to_2mm(f_mask_1mm, f_mask_soft)
for (i in seq_len(nrow(bins))) {
  resample_to_2mm(bins$t2w_1mm[i], bins$t2w[i])
}

# Verify 2 mm isotropic spacing on the resampled template.
seps_2mm <- minc.separation.sizes(f_t1_2mm)
if (!all(seps_2mm == 2)) {
  stop("Expected 2 mm resampled step sizes, got: ", paste(seps_2mm, collapse = ", "))
}

# Write a binary 2 mm brain mask (threshold >= 0.5) for mincLm().
mask_bin <- as.numeric(mincGetVolume(f_mask_soft) >= 0.5)
mincWriteVolume(mask_bin, f_mask_2mm, like.filename = f_mask_soft, clobber = TRUE)

# Fit voxelwise T2w ~ age across the 11 age bins (n = 11, df = 9) with RMINC.
model <- mincLm(t2w ~ age, data = bins, mask = f_mask_2mm)

# Extract volumes in R (x, y, z) array order via RMINC::mincArray().
anat <- mincArray(mincGetVolume(f_t1_2mm))
mask <- mincArray(mincGetVolume(f_mask_2mm)) >= 0.5
tstat <- mincArray(model, "tvalue-age")
beta <- mincArray(model, "beta-age")

d <- dim(anat)
if (!identical(d, c(98L, 117L, 80L))) {
  stop("Unexpected 2 mm array dimensions: ", paste(d, collapse = " x "))
}

tstat[!mask | !is.finite(tstat)] <- 0
beta[!mask | !is.finite(beta)] <- 0

nihpd_anatomy <- array(as.integer(round(anat)), dim = d)
nihpd_stats <- array(as.integer(round(tstat * 100)), dim = d)
nihpd_effect <- array(as.integer(round(beta * 100)), dim = d)

nihpd_labels <- array(0L, dim = d)
nihpd_labels[mask] <- 1L
nihpd_labels[mask & nihpd_anatomy >= 85L] <- 2L

# Save with version 2 so R >= 2.10 can read it (R CMD build would otherwise add
# a dependency on R >= 3.5.0).
save(nihpd_anatomy, nihpd_stats, nihpd_effect, nihpd_labels,
     file = "R/sysdata.rda", compress = "xz", compression_level = 9L, version = 2L)

in_mask <- nihpd_labels > 0L
cat(sprintf("Saved R/sysdata.rda (%d bytes)\n", file.info("R/sysdata.rda")$size))
cat(sprintf("  dim: %s | brain voxels: %d (label 1: %d, label 2: %d)\n",
            paste(d, collapse = " x "), sum(in_mask),
            sum(nihpd_labels == 1L), sum(nihpd_labels == 2L)))
cat(sprintf("  anatomy range: [%d, %d]\n", min(nihpd_anatomy), max(nihpd_anatomy)))
cat(sprintf("  stats range:   [%.2f, %.2f] (p1..p99 in mask: [%.2f, %.2f])\n",
            min(nihpd_stats) / 100, max(nihpd_stats) / 100,
            quantile(nihpd_stats[in_mask] / 100, 0.01),
            quantile(nihpd_stats[in_mask] / 100, 0.99)))
cat(sprintf("  effect range:  [%.2f, %.2f] (p1..p99 in mask: [%.2f, %.2f])\n",
            min(nihpd_effect) / 100, max(nihpd_effect) / 100,
            quantile(nihpd_effect[in_mask] / 100, 0.01),
            quantile(nihpd_effect[in_mask] / 100, 0.99)))
cat(sprintf("  cor(effect, stats) in brain mask: %.4f\n",
            cor(nihpd_effect[in_mask], nihpd_stats[in_mask])))

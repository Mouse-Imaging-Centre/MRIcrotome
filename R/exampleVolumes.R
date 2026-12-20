#' Example volumes for the examples and the vignette
#'
#' Returns four real, aligned 3D neuroimaging volumes in a 98 x 117 x 80 voxel
#' space (2 mm isotropic), so that the examples, tests, and vignette run
#' without external MINC files or RMINC.
#'
#' @details All four arrays come from the NIHPD Objective 2 asymmetric
#'   pediatric MRI templates (\code{nihpd_obj2_asym_minc2}, 11 age bins from
#'   0 to 60 months,
#'   \url{https://www.bic.mni.mcgill.ca/ServicesAtlases/NIHPD-obj2}),
#'   resampled from 1 mm to 2 mm isotropic with \code{mincresample} (trilinear
#'   interpolation centred on each 2 x 2 x 2 voxel block), modelled with
#'   \code{RMINC::mincLm()}, and stored in \code{(x, y, z)} array order
#'   (matching \code{RMINC::mincArray()} and the default
#'   \code{RMINC_flip_image = TRUE} orientation).
#'
#'   \describe{
#'     \item{\code{anatomy}}{The 44--60 month T1-weighted head template, read
#'       with \code{RMINC::mincGetVolume()} and \code{RMINC::mincArray()}, with
#'       values from 0 to 100. Background air is below 10, cerebrospinal fluid
#'       and grey matter inside the brain mask are roughly 45 to 84, and white
#'       matter is 85 to 96. Use \code{low = 30, high = 95} (or similar) so air
#'       around the head renders black.}
#'     \item{\code{stats}}{Voxelwise t-statistics (\code{tvalue-age}) from
#'       \code{RMINC::mincLm()} for \code{T2w ~ age} across the 11 age bins
#'       (\eqn{n = 11}, \eqn{df = 9}, using each bin's midpoint in months),
#'       masked to the 44--60 month brain mask (0 outside the brain mask).
#'       Values range from -25.98 to 29.73 (1st to 99th percentile inside the
#'       brain: -8.71 to 6.11). Negative values show developmental white-matter
#'       myelination (decreasing T2w intensity with age).}
#'     \item{\code{effect}}{Voxelwise regression slope (\code{beta-age}, in T2w
#'       intensity units per month) from the same \code{RMINC::mincLm()} model,
#'       masked to the brain mask (0 outside). Values range from -1.38 to 1.77
#'       (1st to 99th percentile inside the brain: -0.76 to 0.89). Inside the
#'       brain mask, \code{cor(effect, stats)} is approximately 0.86, so effect
#'       size and statistical strength are distinct.}
#'     \item{\code{labels}}{Integer tissue classes derived from the 44--60
#'       month brain mask and T1-weighted intensity: 0 outside the brain mask,
#'       1 for dark brain tissue (cerebrospinal fluid and grey matter,
#'       \code{anatomy < 85}), and 2 for bright brain tissue (white matter,
#'       \code{anatomy >= 85}).}
#'   }
#'
#'   The volumes are identical on every call; the function does not use the
#'   random number generator.
#'
#'   The source templates are distributed under the permissive
#'   \code{LicenseRef-HPND-MNI} licence (Copyright (C) 1993-2004 Vladimir S.
#'   Fonov, Louis Collins, McConnell Brain Imaging Centre, Montreal
#'   Neurological Institute, McGill University; see \code{COPYRIGHTS} in the
#'   installed package).
#'
#' @references
#'   Fonov VS, Evans AC, McKinstry RC, Almli CR, Collins DL (2009).
#'   Unbiased nonlinear average age-appropriate brain templates from birth to
#'   adulthood. \emph{NeuroImage}, 47(Suppl 1), S102.
#'   \doi{10.1016/S1053-8119(09)70884-5}
#'
#'   Fonov V, Evans AC, Botteron K, Almli CR, McKinstry RC, Collins DL, Brain
#'   Development Cooperative Group (2011). Unbiased average age-appropriate
#'   atlases for pediatric studies. \emph{NeuroImage}, 54(1), 313--327.
#'   \doi{10.1016/j.neuroimage.2010.07.033}
#'
#' @return A list with four 98 x 117 x 80 3D arrays: \code{anatomy},
#'   \code{stats}, \code{effect}, and \code{labels}.
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' str(v)
#' sliceSeries(nrow = 2, ncol = 3, dimension = 3, begin = 22, end = 56) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   legend("t-statistics") %>%
#'   draw()
exampleVolumes <- function() {
  list(
    anatomy = nihpd_anatomy + 0,
    stats = nihpd_stats / 100,
    effect = nihpd_effect / 100,
    labels = nihpd_labels
  )
}

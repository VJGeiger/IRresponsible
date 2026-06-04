# =============================================================================
# data-raw/generate_example_spectra.R
#
# Generates the three synthetic ATR-FTIR example spectra shipped in
# inst/example_data/.  Run this script to regenerate them.
#
# IMPORTANT — what these files are:
#   These are SYNTHETIC spectra constructed by placing Lorentzian / Gaussian
#   absorption bands at literature-documented wavenumber positions and depths.
#   They are NOT raw instrument recordings.  They exist solely to give users
#   runnable, self-contained examples that exercise IRresponsible without
#   needing real data files.
#
# Peak positions sourced from (all public-domain or freely accessible):
#   NIST WebBook — https://webbook.nist.gov  (public domain, US Govt)
#     Ethanol  Coblentz No. 8789  (CAS 64-17-5)
#     Acetone  Coblentz No. 6831  (CAS 67-64-1)
#     Caffeine SDBS-IR-NIDA-31120 (CAS 58-08-2)
#   SDBS — https://sdbs.db.aist.go.jp  (AIST Japan, free access)
#   Paradkar & Irudayaraj (2002) — FTIR-ATR caffeine bands
#     DOI: 10.1039/b209591j
#   Rajam et al. (2013) — caffeine FTIR identification
#
# Output format: Spectragryph CSV
#   Row 1  : free-text title / metadata header
#   Row 2  : column-descriptor header
#   Row 3+ : wavenumber;transmission  (European format — comma decimal)
#   Separator: semicolon (";")
#
# Run with:   source("data-raw/generate_example_spectra.R")
# =============================================================================

set.seed(42)

# ---- Band shape functions ---------------------------------------------------

lorentz <- function(wn, center, depth, hw) {
  depth / (1 + ((wn - center) / hw)^2)
}

gauss_band <- function(wn, center, depth, hw) {
  depth * exp(-log(2) * ((wn - center) / hw)^2)
}

# ---- Spectrum builder -------------------------------------------------------
# peaks_df : data.frame(wn, depth, fwhm, shape)
#   wn     wavenumber of band center (cm-1)
#   depth  how deep the trough goes below baseline (% T units)
#   fwhm   full width at half maximum (cm-1)
#   shape  "lorentz" or "gauss"

synth_spectrum <- function(wn_grid, peaks_df, noise_sd = 0.4) {
  tm <- rep(100.0, length(wn_grid))

  for (i in seq_len(nrow(peaks_df))) {
    hw <- peaks_df$fwhm[i] / 2
    band <- if (peaks_df$shape[i] == "lorentz") {
      lorentz(wn_grid, peaks_df$wn[i], peaks_df$depth[i], hw)
    } else {
      gauss_band(wn_grid, peaks_df$wn[i], peaks_df$depth[i], hw)
    }
    tm <- tm - band
  }

  tm <- tm + rnorm(length(wn_grid), 0, noise_sd)
  pmin(pmax(tm, 2.0), 100.0)
}

# ---- Spectragryph CSV writer ------------------------------------------------

write_spectragryph_csv <- function(wn, tm, path, compound, cas) {
  eu <- function(x, d = 2) gsub("\\.", ",", formatC(round(x, d), format = "f", digits = d))
  header1 <- paste0("##TITLE=", compound, " CAS ", cas,
                    " (synthetic example spectrum for IRresponsible)")
  header2 <- "##XUNITS=1/CM;##YUNITS=TRANSMITTANCE;##END="
  rows <- paste(eu(wn), eu(tm), sep = ";")
  writeLines(c(header1, header2, rows), path, useBytes = FALSE)
  message("Written: ", basename(path))
}


# =============================================================================
# Wavenumber grid
# =============================================================================
wn <- seq(4000, 500, by = -2)

# =============================================================================
# ETHANOL  C2H5OH  CAS 64-17-5
# ATR peaks: NIST/Coblentz #8789, SDBS
# =============================================================================
ethanol_peaks <- data.frame(
  wn    = c(3339, 2975, 2930, 1454, 1379, 1238, 1089, 1050,  882),
  depth = c(  62,   44,   38,   22,   12,   25,   80,   55,   18),
  fwhm  = c( 280,   28,   22,   18,   14,   20,   28,   22,   16),
  shape = c("gauss", rep("lorentz", 8)),
  stringsAsFactors = FALSE
)
# Assignment reference:
#  3339 br s  O-H stretch (H-bonded)
#  2975 s     C-H asym stretch
#  2930 s     C-H sym stretch
#  1454 m     CH3 asym deformation
#  1379 w     CH3 sym deformation
#  1238 m     C-O-H in-plane bend
#  1089 vs    C-O stretch (primary alcohol)
#  1050 s     C-C-O stretch
#   882 m     C-C stretch

# =============================================================================
# ACETONE  C3H6O  CAS 67-64-1
# ATR peaks: NIST/Coblentz #6831, SDBS SDBS-IR-NIDA-50485
# =============================================================================
acetone_peaks <- data.frame(
  wn    = c(2963, 2924, 1715, 1428, 1364, 1222, 1090,  904,  787),
  depth = c(  28,   22,   88,   25,   20,   48,   18,   10,   22),
  fwhm  = c(  22,   18,   20,   18,   16,   24,   18,   14,   18),
  shape = rep("lorentz", 9),
  stringsAsFactors = FALSE
)
# Assignment reference:
#  2963 m     C-H asym stretch
#  2924 m     C-H sym stretch
#  1715 vs    C=O stretch (saturated ketone, diagnostic)
#  1428 m     CH3 asym deformation
#  1364 m     CH3 sym deformation
#  1222 s     C-C-C asym stretch
#  1090 m     C-C stretch
#   904 w     skeletal deformation
#   787 m     C-C=O deformation

# =============================================================================
# CAFFEINE  C8H10N4O2  CAS 58-08-2
# ATR peaks: SDBS SDBS-IR-NIDA-31120
#            Paradkar & Irudayaraj (2002) DOI:10.1039/b209591j
#            Rajam et al. (2013)
# =============================================================================
caffeine_peaks <- data.frame(
  wn    = c(3111, 2963, 1699, 1659, 1545, 1481, 1360, 1281, 1229,  975,  745),
  depth = c(  12,   10,   82,   75,   55,   28,   48,   22,   25,   12,   45),
  fwhm  = c(  18,   16,   18,   18,   20,   16,   18,   16,   16,   14,   20),
  shape = rep("lorentz", 11),
  stringsAsFactors = FALSE
)
# Assignment reference:
#  3111 w     aromatic/vinyl C-H stretch
#  2963 w     N-CH3 C-H stretch
#  1699 vs    C=O stretch (C2 position)
#  1659 vs    C=O stretch (C6 position)
#  1545 s     C=N / C=C ring stretch
#  1481 m     N-CH3 deformation + ring vibration
#  1360 s     C-N stretch
#  1281 m     C-N stretch
#  1229 m     C-N + C-C stretch
#   975 w     ring deformation
#   745 s     ring out-of-plane bending

# =============================================================================
# Generate and write
# =============================================================================

out_dir <- file.path("inst", "example_data")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

write_spectragryph_csv(wn, synth_spectrum(wn, ethanol_peaks),
                       file.path(out_dir, "ethanol.csv"),  "Ethanol",  "64-17-5")
write_spectragryph_csv(wn, synth_spectrum(wn, acetone_peaks),
                       file.path(out_dir, "acetone.csv"),  "Acetone",  "67-64-1")
write_spectragryph_csv(wn, synth_spectrum(wn, caffeine_peaks),
                       file.path(out_dir, "caffeine.csv"), "Caffeine", "58-08-2")

message("Done.  Files written to ", normalizePath(out_dir))

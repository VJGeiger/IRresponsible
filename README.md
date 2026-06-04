# IRresponsible <img src="man/figures/logo.png" align="right" height="139"/>

<!-- badges: start -->
<!-- badges: end -->

**IR Spectra Peak Picker and Formatter for Chemical Publications**

`IRresponsible` reads ATR-FTIR spectra exported from
[Spectragryph](https://www.effemm2.de/spectragryph/) as CSV files, normalises
the transmission axis, detects absorption peaks, assigns intensity labels, and
produces:

- A **formatted text file** (ν̃max, ATR, cm⁻¹) ready to paste into a manuscript.
- A **verification PNG** showing which peaks were picked and their intensity class.

Batch processing of entire folders is fully supported.

---

## Installation

```r
# Development version from GitHub:
# install.packages("remotes")
remotes::install_github("yourname/IRresponsible")
```

---

## Quick start

```r
library(IRresponsible)

# --- Single file -----------------------------------------------------------
spec  <- read_ir("compound_A.csv")
peaks <- pick_peaks(spec)

cat(format_peaks(peaks))
#> ν̃max (ATR) / cm⁻¹: 3320 (s), 2956 (m), 2924 (m), 1714 (vs), 1254 (m), 698 (s).

ir_plot(spec, peaks, title = "Compound A")

# --- Batch -----------------------------------------------------------------
batch_process("path/to/spectra/")
# Writes *_IRpeaks.txt and *_IRpeaks.png into path/to/spectra/IR_output/
```

---

## Tuning parameters

All settings live in `ir_params()`. Copy, modify, and pass to any function:

```r
p <- ir_params(
  peak_m                 = 8,    # stricter: fewer, more prominent peaks
  threshold_low_wn_mult  = 0.9,  # tighter fingerprint region
  cutoff_vs              = 15,   # very strong only below 15 % T
  cutoff_s               = 35,
  cutoff_m               = 60
)

batch_process("path/to/spectra/", params = p)
```

### Parameter reference

| Parameter | Default | Effect |
|---|---|---|
| `peak_m` | `5` | Half-window for peak detection. ↑ → fewer, sharper peaks. |
| `threshold_high_wn_mult` | `1.0` | Mean multiplier for region > 2000 cm⁻¹. |
| `threshold_low_wn_mult` | `1.0` | Mean multiplier for region < 2000 cm⁻¹. |
| `cutoff_vs` | `20` | % T below which → **vs**. |
| `cutoff_s` | `40` | % T below which → **s**. |
| `cutoff_m` | `65` | % T below which → **m**. Above → **w**. |
| `csv_sep` | `";"` | Column separator in input CSV. |
| `csv_skip` | `2` | Header rows to discard (Spectragryph default). |

---

## Input format

Spectragryph CSV files with:
- European number format (`.` as thousands separator, `,` as decimal).
- Two header rows (skipped automatically).
- Column 1: wavenumber (cm⁻¹), Column 2: transmission (%).

---

## Intensity classification

| Label | Meaning | Default range |
|---|---|---|
| vs | very strong | < 20 % T |
| s | strong | 20–40 % T |
| m | medium | 40–65 % T |
| w | weak | ≥ 65 % T |

All cutoffs adjustable via `ir_params()`.

---

## Dependencies

- **ggplot2** — verification plots only.
- Base R handles everything else.

---

## Development

```r
devtools::document()  # regenerate documentation from roxygen2 tags
devtools::test()      # run the test suite
devtools::check()     # full R CMD check
```

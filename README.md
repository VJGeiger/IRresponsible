# IRresponsible

**Automated ATR-FTIR peak picking, annotation, and publication formatting for R.**

## What it does

1. **Reads** CSV spectra from any IR software (configurable format)
2. **Optionally overlays** a batch of spectra and highlights peaks shared across the series — useful for selecting which peaks to report from a compound class
3. **Picks peaks** per spectrum with tunable sensitivity
4. **Labels** each peak by intensity (vs / s / m / w) and optionally by functional group (O-H, C=O, C-H aliph, …)
5. **Exports** a ready-to-paste publication string and a verification PNG per file

---

## Install

```r
# install.packages("remotes")
remotes::install_github("yourusername/IRresponsible")
```

---

## Quick start

```r
library(IRresponsible)

# 1. Set parameters
p <- ir_params(peak_m = 6, cutoff_vs = 18)

# 2. Explore consensus peaks across a compound series
all_spec <- load_spectra("path/to/spectra/", params = p)
freq     <- consensus_peaks(all_spec, min_fraction = 0.9)
consensus_plot(all_spec, freq, interactive = TRUE)  # needs plotly

# 3a. Feed consensus peaks into the batch run
#     Only peaks present in >=90% of spectra are plotted and reported.
#     Pass report_peaks = NULL (or omit it) to report all detected peaks.
p2 <- ir_params(peak_m = 6, report_peaks = consensus_to_wn(freq))
batch_process("path/to/spectra/", params = p2)

# 3b. Or define the relevant peaks manually
p3 <- ir_params(report_peaks = c(2924, 1714, 1254), report_tolerance = 20)
batch_process("path/to/spectra/", params = p3)

# 3c. Single file — check before batch
spec  <- read_ir("compound_A.csv", p)
peaks <- pick_peaks(spec, p)
ir_plot(spec, peaks, title = "Compound A")
cat(format_peaks(peaks, p), "\n")
```

---

## CSV format options

`ir_params()` supports any CSV layout your software produces:

| Export style | Parameters |
|---|---|
| European decimal (`,` = decimal, `.` = thousands) | `number_format = "european"` (default), `csv_sep = ";"` |
| English / standard (`"1234.56"`) | `number_format = "standard"`, adjust `csv_sep` |
| Custom / other | `number_format = "custom"`, `number_parse_fn = myFn` |

Skip rows and select columns with `csv_skip`, `col_wn`, `col_tm`.

---

## Functional-group assignment

By default each peak is labelled with a common group (e.g. `C=O str (ester/acid)`). Supply your own table or disable:

```r
# Disable
p <- ir_params(assignment_table = NULL)

# Custom table
my_tbl <- data.frame(
  wn_high = c(3700, 1750),
  wn_low  = c(3200, 1680),
  label   = c("O-H", "C=O"),
  stringsAsFactors = FALSE
)
p <- ir_params(assignment_table = my_tbl)
```

---

## Output

For each file `batch_process()` writes to `IR_output/` (or your chosen folder):

- `<stem>_IRpeaks.txt` — ready to paste into a manuscript  
  e.g. `ν̃max (ATR) / cm⁻¹: 3320 (s, O-H str (H-bond)), 1714 (vs, C=O str (ester/acid)), 698 (s).`
- `<stem>_IRpeaks.png` — verification plot with circles colour-coded by intensity

---

## Dependencies

**Required:** `ggplot2`  
**Optional:** `plotly` (for `consensus_plot(interactive = TRUE)`)

---

## License

MIT

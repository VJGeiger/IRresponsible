# IRresponsible
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/VJGeiger/IRresponsible/actions/workflows/r.yml/badge.svg)](https://github.com/VJGeiger/IRresponsible/actions/workflows/r.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![GitHub release](https://img.shields.io/github/v/release/VJGeiger/IRrespnsible)](https://github.com/VJGeiger/IRrespnsible/releases)
[![Code size](https://img.shields.io/github/languages/code-size/VJGeiger/IRrespnsible)](https://github.com/VJGeiger/IRrespnsible)
[![Repo size](https://img.shields.io/github/repo-size/VJGeiger/IRrespnsible)](https://github.com/VJGeiger/IRrespnsible)

**Automated ATR-FTIR peak picking, annotation, and publication formatting for R.**


---

## Table of contents

1. [What it does](#what-irresponsible-does)
2. [Install](#install)
3. [Quick start](#quick-start)
4. [Full workflow](#full-workflow)
5. [CSV format auto-detection](#csv-format-auto-detection)
6. [Functional-group assignment](#functional-group-assignment)
7. [Output](#output)
8. [Dependencies](#dependencies)
9. [Citation](#citation)
10. [Contributing](#contributing)
11. [License](#license)

---

## What IRresponsible does

For every synthetic chemist, and organic chemists especially, at the time of the publication 
analytic data is required. Often, one of five necessary analytics ends up as IR spectrum, because
it is cheap and fast. Hence, often more than hundred spectra are (often) hand converted into
small labeled texts like 

```
v~max (ATR) / cm-1: 3320 (s, O-H), 1714 (vs, C=O), 698 (s).
```
or similar. Journals often ask for the "signature peaks" which is a (imho) biased standard since for 
more specialized compounds signature peaks could be just not known and are, therefore, ignored. 

IRresponsible is aimed at batch conversion of .csv files and it offers multiple services:
- Finding all peaks and reporting with labels like `m`or `vs` of a single spectrum.
- Identifying the "signature peaks" by overlaying spectra of the same screening, highlighting consenous peaks, i.e. peaks that appear in a lot of the spectra.
- Batch conversion of a folder of spectra in .csv format to spectra pictures (.png) and .txt files containing the information for the SI
- For the batch conversion one can chose:
  - Pick & report all peaks 
  - Pick & report all peaks that have been identified as consensus
  - Pick & report all peaks around a given set of wavenumbers 
  - For all the above: One can adapt the labes, i.e. C=0, C-H_aliph, ...
  
---

## Install

```r
# install.packages("remotes")
remotes::install_github("VJGeiger/IRresponsible")
```

---

## Quick start

```r
library(IRresponsible)

# Single spectrum
spec  <- read_ir("compound_A.csv")
peaks <- pick_peaks(spec)
ir_plot(spec, peaks, title = "Compound A")
cat(format_peaks(peaks), "\n")

-----------------------------------------
ν̃max (ATR) / cm⁻¹: 2964 (w, C-H), 2924 (w, C-H), 1716 (vs, C=O), 1428 (w), 1364 (w), 1222 (m), 1090 (w), 904 (w), 788 (w). 
```
![](man/figures/ir_plot_acetone.png)

Or just batch-process a whole folder.

```r

# Whole folder
batch_process("path/to/spectra/")
```

---

## Full workflow
<p align="center">
  <img src="man/figures/workflow.svg" alt="IRresponsible workflow" width="80%"/>
</p>

### Step 1 - Explore your data

Load all spectra and find peaks shared across the series:

```r
all_spec <- load_spectra("path/to/spectra/")
freq     <- consensus_peaks(all_spec, min_fraction = 0.5)
consensus_plot(all_spec, freq, interactive = TRUE)  # needs plotly
```

Adjust `min_fraction` until the highlighted regions match the peaks you care about.
Use `show_all = TRUE` to see all detected bins regardless of threshold.

### Step 2 - Tune parameters on one spectrum

```r
spec  <- read_ir("representative.csv")
peaks <- pick_peaks(spec)
ir_plot(spec, peaks, title = "check")
```

Key parameters in `ir_params()`:

| Parameter | Effect |
|---|---|
| `peak_m` | Half-window for peak detection. Increase to suppress noise; decrease to catch shoulders. Default `5`. |
| `anchor_vs / anchor_s / anchor_m` | Anchor points (% T) for intensity labels. Shifted per-spectrum by `diffcrit = median - mean`. |
| `ch_region_mult` | Looser filter for the C-H region (2800-3150 cm-1). Default `0.33`. |

### Step 3 - Customise functional-group labels

```r
# See what labels exist
list_labels()

# Add a label for your compound class
tbl <- peak_custom_label(1320, 1250, "P=O str")
tbl <- peak_custom_label(1720, 1630, "C=O str (thioester)", table = tbl)

# Remove a label
tbl <- peak_remove_label("fingerprint region", table = tbl)

# Edit a region
tbl <- peak_edit_label("C=O str", wn_high = 1780, wn_low = 1640, table = tbl)
```

### Step 4 - Run the batch

```r
# Report only consensus peaks
p <- ir_params(
  report_peaks     = consensus_to_wn(freq),
  assignment_table = tbl
)
batch_process("path/to/spectra/", params = p)

# Or define peaks manually
p <- ir_params(
  report_peaks     = c(1280, 1120, 980),
  report_tolerance = 20,
  assignment_table = tbl
)
batch_process("path/to/spectra/", params = p)

# Or report all detected peaks
batch_process("path/to/spectra/", params = ir_params(assignment_table = tbl))
```

### Step 5 - Verify output

Each spectrum produces:
- `<stem>_IRpeaks.txt` -- paste directly into manuscript or ESI
- `<stem>_IRpeaks.png` -- verification plot; circles colour-coded by intensity

---

## CSV format auto-detection

`read_ir()` auto-detects separator (`;`, `,`, tab), number format (European or standard), and the number of header lines. No configuration needed for most exports.

If auto-detection fails, inspect with:

```r
raw_lines <- readLines("spectrum.csv", n = 6)
raw_lines
```

---

## Functional-group assignment

The built-in table (`inst/extdata/ir_group_assignments.csv`) is intentionally sparse -- it covers only unambiguous diagnostic bands. Extend it for your compound class using the helper functions described in Step 3 above, or pass `assignment_table = NULL` to disable labelling entirely.

When multiple regions overlap, all matching labels are reported separated by ` / `.

---

## Output

Example output string:

```
v~max (ATR) / cm-1: 3320 (s, O-H str (H-bond)), 1714 (vs, C=O str (ester/acid)), 698 (s).
```

(The actual file uses the correct Unicode nu-tilde and superscript minus-one symbols.)

---

## Contributing

Contributions are welcome.Please open an issue before submitting a pull request 
so the approach can be discussed first. Bug reports with a minimal reproducible 
example and the output of `sessionInfo()` are especially helpful.

---

## Citation

If you use IRresponsible in published work, please cite:

```
Valentin Geiger. IRresponsible: Automated ATR-FTIR peak picking and
publication formatting for R. https://github.com/VJGeiger/IRresponsible
```

A journal submission is planned. Until then, a GitHub citation is appreciated.




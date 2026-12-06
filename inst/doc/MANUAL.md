# STR-validator manual

STR-validator is an R package for internal validation and process control of forensic short tandem repeat (STR) typing. It provides a Tcl/Tk desktop interface and R functions for data preparation, analytical thresholds, stutter, balance, dropout, concordance, mixtures, sensitivity, sizing precision and spectral pull-up.

This manual describes the development version of STR-validator. The [tutorial](TUTORIAL.md) works through the bundled data and includes examples for the analytical threshold methods. [Change history](../../NEWS)

## Contents

- [Install and launch](#install-and-launch)
- [Projects and workspace](#projects-and-workspace)
- [Prepare and verify data](#prepare-and-verify-data)
- [Analysis tools](#analysis-tools)
- [Analytical thresholds](#analytical-thresholds)
- [Sizing precision](#sizing-precision)
- [Plots and export](#plots-and-export)
- [Package files and troubleshooting](#package-files-and-troubleshooting)
- [References](#references)

## Install and launch

Install R 4.1 or newer for this development version. Use an R session with Tcl/Tk and access to a graphical desktop for the GUI. The analyses also run as R scripts. [R downloads](https://cran.r-project.org/) · [Package dependencies](../../DESCRIPTION)

```r
# CRAN release
install.packages("strvalidator")

# From the root of a source checkout with the import fix
install.packages(".", repos = NULL, type = "source")
```

For an offline installation, transfer a package archive and its dependencies for the target R version and platform. Install the dependencies first. Use `install.packages(path, repos = NULL, type = "source")` for a source archive or the appropriate binary type for the local package file.

```r
options(guiToolkit = "tcltk")
library(strvalidator)
packageVersion("strvalidator")
strvalidator()
```

On Windows, to start STR-validator from a shortcut, save the launch commands in a file named `.Rprofile` in a dedicated folder. Create a shortcut to the installed `Rgui.exe` with that folder as its **Start in** location. For an ordinary R or RStudio session, enter the commands directly in the console.

The **Welcome** tab links to support, source code and video tutorials. **Help** opens the help topic for the main window or the current dialog. **Save GUI settings** carries dialog choices forward, and **Print debug info to console** logs additional information for troubleshooting.

The screenshot shows the Welcome tab from the development checkout used for these guides.

<a href="strvalidator-welcome.jpg">
  <img src="strvalidator-welcome.jpg" alt="STR-validator Welcome tab with the Manual and Tutorial buttons" width="680">
</a>

STR-validator is distributed under GPL-2. [License at the documented revision](https://github.com/OskarHansson/strvalidator/blob/1aaccf0e4d134191851f29ca688c5a78a4b707a3/COPYING)

Click **Index** on the package help page or use `help(package = "strvalidator")` to browse functions. New R code should use exported snake_case names such as `calculate_at()` and `filter_profile()`. Many older names remain deprecated compatibility wrappers. Some installed help topics still use their older names, for example `help("calculateAT", package = "strvalidator")`. Check `args(calculate_at)` for the current argument names. Most `*_gui()` functions can also be opened independently. They typically take an `env` argument for the environment holding the input and result objects.

## Projects and workspace

The **Projects** tab lists project files in the selected folder. Select a project to see its description. **Open** replaces the current workspace, **Add** merges another project into it, and **Delete** removes the selected file from disk. Save current work before opening a different project. Check names before merging because same-named objects can be replaced.

The **Workspace** tab holds the current project's datasets and plots.

| Control | Use |
| --- | --- |
| **New**, **Open**, **Add** | Start a project, open a saved project, or merge a saved project into the workspace. |
| **Save As**, **Save** | Choose a folder and enter a project name in the **Save As** dialog. Use **Save** for subsequent changes and **Save As** for a new location or copy. |
| **Import**, **Export** | Bring in delimited tables or export selected datasets and plots. |
| **Refresh**, **View** | Refresh the object list and open the selected table or plot. The interactive table viewer supports sorting, searching and export. |
| **Rename**, **Delete** | Change the selected object's name or remove it from the workspace. |
| **Load objects from R workspace** | Create or load a data frame in the R console, click **Refresh** in this group and choose the object from its dropdown. |

**Save As** writes a data-only `.strv.json` project with a description and typed tables. It preserves allele strings, missing values and STR-validator kit and audit trail attributes. Supported tibbles and data tables reopen as plain data frames. Projects are limited to 64 MiB and approximately two million JSON values, including table metadata. GUI preferences and save paths are session state. Use **Export** to retain rendered plots. The save dialog asks before omitting unsupported workspace objects. Edit the description of an existing data-only project in **Projects → Description** and click **Save** there.

To convert a trusted legacy `.RData` or `.rda` project, choose **Open**, confirm the trust prompt, then choose **Save As** for the new copy. Selecting a legacy file in **Projects** displays a conversion message about its description.

## Prepare and verify data

### Import and reshape

1. Export the table from your genotyping software. For many validation analyses, a Genotypes table includes at least sample name, marker, allele and height. Include dye, measured size, data point, run, capillary and sample type when the analysis needs them. STR-validator normally uses R-style names such as `Sample.Name`, `Run.Name` and `Data.Point`.
2. Open **Workspace → Import**. Choose a file or a folder, set the delimiter and missing-value strings, and give the result a name. For batch import, use filename prefix, suffix and extension filters and inspect the selected files. File name and timestamp can be added for tracking. Auto trim and auto slim can be enabled at import or applied separately in **Tools**.
3. In **Tools → Trim**, set patterns for samples or columns and check the direction of the operation. For example, invert the GUI's sample selection to remove names matching `pos|neg|ladder`. Clear that checkbox to keep the matching controls or ladders. Empty and all-missing columns can also be removed.
4. In **Tools → Slim**, keep identifiers such as `Sample.Name`, `Marker` and `Dye` fixed and stack matching numbered columns such as `Allele.1`, `Height.1`, `Size.1` and their later positions. Each row in the long format represents one peak or a placeholder for a locus with no call. Keep empty loci when a downstream analysis counts missing loci or samples.
5. Use **Workspace → View** to review the sample count, headers, allele strings, numeric fields and missing values. Preserve allele labels such as `9.3`, `X`, `Y` and `OL` as text.

<a href="strvalidator-import.jpg">
  <img src="strvalidator-import.jpg" alt="Import dialog for set3.txt with tab separation, inverted sample trimming, and column slimming" width="520">
</a>

To import a single tab-delimited export in R, use `import()`. Its `na_strings` option controls the text values to treat as missing. See the [tutorial setup](TUTORIAL.md#1-prepare-the-example-data) for tested trim and slim settings.

```r
peaks <- strvalidator::import(folder = FALSE, import_file = "genotypes.txt",
                              na_strings = c("", "NA"))
```

### Profile matching and quality checks

Analyses that score known alleles need a verified reference with `Sample.Name`, `Marker` and `Allele` in long format. Many dialogs match replicate names to the reference name as a pattern. For instance, `03-A2.1` matches `A2` with exact matching off. Use **Check subsetting** in the analysis or **Tools → Check** to inspect the mapping, with the same case and matching options as the analysis. The reverse view helps find observed samples that match zero or multiple references. A shared substring such as `C2` in `03-BC2` can cause an unintended match. Rename or recode ambiguous IDs and repeat the check.

Review off-ladder calls and unexpected high or low peaks before analysis. Check the original electropherograms (EPGs), kit assignments, sizing and sample IDs. Track any exclusion or correction in the project record. Several functions attach a history of calls and settings to their results. PR #37 records dataset names as provided and summarizes tables passed as metadata by their dimensions. Use `attr(result, "audit trail", exact = TRUE)` to inspect the history in R. [PR #37](https://github.com/OskarHansson/strvalidator/pull/37)

### Workspace tools

| Tool | Use |
| --- | --- |
| **Edit**, **Columns**, **Combine** | Inspect or edit a table, change its columns, or append datasets. Compare names and types before combining. |
| **Filter** | Keep alleles matching a verified profile or filter by kit bins in the relevant dialog. **Invert** extracts peaks outside the reference profile. **Keep loci/sample even if no matching allele** and **Add missing loci** preserve information needed for missing-data analyses. |
| **Crop** | Discard rows or replace values by column and comparison. Set the comparison type, click **Apply** for each successive edit, then **Save**. Each edit applies to the current preview. |
| **Guess** | Infer a candidate reference from observed results and review it against verified genotypes before use. |
| **Dye**, **Marker**, **Size** | Add dye/color, missing markers, or estimated fragment size from the selected kit. Estimated sizes are useful for plotting and kit comparisons. Use measured sizes for sizing validation. |
| **Data** | Join columns from another dataset. Use exact `Sample.Name` for a per-sample amount or concentration. Add `Marker` as a second key for per-locus fields. Check matching and key uniqueness before analysis. |
| **Copies** | Calculate distinct observed alleles, allele copies and a heterozygote indicator. Use complete known profiles for the copy and heterozygote calculations. |
| **EPG**, **EPG2** | Produce a static or interactive EPG-like visualization from available peak data. |

## Analysis tools

Each module provides an analysis dialog and, where available, plot and **Statistics** dialogs. Check proposed kits and choose explicit result names when keeping alternative runs. Statistics dialogs let you choose a target, grouping columns, a field for counting distinct values and a quantile.

| Tab or group | Inputs and interpretation |
| --- | --- |
| **DryLab** | **Kits** manages kit definitions and can import GeneMapper ID-X bins and panels or GeneMarker kit definitions. **Plot Kit** shows marker ranges. **Analyse Overlap** compares bin overlap in the same dye, and **Analyse OL** explores off-ladder risk across kit definitions. Both depend on the selected kit definitions. |
| **Stutter** | Use slimmed peaks and a known reference. Choose backward/forward offsets and an overlap rule. Review any recoding of apparent stutter offsets. `Ratio` gives stutter height divided by parent height and `Type` gives the offset. Plot by parent allele or height and summarize by marker and type or across a broader group. |
| **Balance → Heterozygote balance** | Compare the two verified alleles at heterozygous loci. Define `Hb` as higher-molecular-weight/lower-molecular-weight peak height, the reciprocal, or smaller/larger height. Keep the definition constant across studies you compare. Inspect by marker, peak height or allele separation. |
| **Balance → Profile balance** | Choose the inter-locus metric and whether to group by dye. Proportional balance uses locus total peak height divided by profile total peak height, or by dye total when requested. Other options include peak- and marker-based normalization. |
| **Balance → Capillary balance** | Compare peak signal between capillaries. Retain capillary and run identifiers in the export and check injection and instrument grouping. Statistics are available by capillary, injection, run, instrument and plate row. |
| **Balance → Marker peak height ratio** | Compare marker peak signal across selected marker pairs. Inspect kit, marker pairs and the chosen peak-height metric. |
| **Concordance** | Compare allele calls across datasets. Check sample and marker matching, allele notation and missing calls before interpreting discordances. |
| **Dropout** | **Score** compares peaks with a verified profile at the specified analytical threshold. Score relative to the low-molecular-weight allele, high-molecular-weight allele, random allele or locus. Keep **Calculate average peak height** selected to obtain `H` for the threshold dialog. **Calculate** then takes the scored result and estimates stochastic thresholds at the selected dropout risk. **Model** fits and plots a chosen logistic model. **Plot** shows empirical distributions, dotplots or dropout heat maps. Inspect model fit and surviving peaks with a missing partner. Record the scoring threshold, risk, predictor, sex-marker exclusions and settings. |
| **Mixture** | Compare a mixture to known contributors and inspect observed and expected alleles, contributor or mixture metrics, dropout and additional peaks. Confirm contributor matching and the selected settings. |
| **Result → Result types** | Classify results as `No result`, `Mixture`, `Partial` or `Complete profile` and optionally define subtypes. A mixture is classified when a marker has more than two rows in the prepared per-peak input, so review repeated calls and artefacts. `Complete profile` requires a called allele in every retained row for the sample. Keep or add all required loci and filter to a known profile if the study measures recovery of expected calls. |
| **Result → Number of peaks** | Count calls per sample or marker and group totals by cutoffs. Use filtered peaks when the goal is to count expected alleles. |
| **Result → Summary statistics** | Calculate generic statistics or peak-height metrics. `calculate_height()` reports total peak height and observed peaks. With a reference it also provides expected observations, allele-copy counts, average peak height `H` and profile proportion. |
| **Result → Distributions, Drop-in tools, Profile slope** | Inspect distributions or groupwise cumulative plots, explore or filter candidate spikes and artefacts, plot contamination, or assess signal change with fragment size. Confirm candidates against the original data. |
| **Precision** | Calculate within-injection sizing repeatability and across-injection variation, or summarize measured size, data point and height by marker and allele. See [Sizing precision](#sizing-precision). |
| **Pull-up** | Calculate and plot spectral bleed-through. Include dye, peak heights and data points, and inspect candidates against EPGs. |

### Serial-dilution heatmaps

PR #42 adds two heatmaps alongside the existing dropout heat maps.

- **Balance → Heterozygote balance (intra-locus) → Heatmap.** Add a numeric dilution amount to each row of the `calculate_hb()` result by matching the exact sample name to an amount table. The plot uses the median `Hb` by amount and `Marker`.
- **Dropout → Heatmap.** Fit a comparable set of stochastic threshold models separately for each dilution amount with adequate observations. Append the result tables with an amount column and choose the point or conservative threshold column in the plot dialog. The plot groups by `Explanatory_variable` and summarizes existing estimates by their median.

Use one amount unit throughout. Grey cells indicate pairs with no finite value. The plots can be saved as workspace objects. In R use `plot_dilution_heatmap()`, with `amount_col`, `group_col` and `value_col` when using alternative columns. PR #42 also updates dropout plot mappings and fixes the dropout model's prediction-interval plotting path. [PR #42](https://github.com/OskarHansson/strvalidator/pull/42)

## Analytical thresholds

An analytical threshold (AT) is a peak-height cutoff in relative fluorescence units (RFU) used to distinguish signal from baseline noise. A stochastic threshold is estimated from dropout risk and is available in the **Dropout** tab. STR-validator calculates four direct estimates from baseline peaks together and provides a separate dilution-regression method.

Use these methods to compare estimates during validation. Document the selected method, settings, and intended workflow before applying a threshold to casework. SWGDAM recommends deriving the analytical and stochastic thresholds from the laboratory's sensitivity study. [SWGDAM 2026, §3](https://www.swgdam.org/_files/ugd/c380e4_d26decb4e4d44c4cb51e3ed45f9b9eea.pdf#page=4)

### Direct methods AT1, AT2, AT4 and AT7

**Study data.** For a SWGDAM sensitivity study, estimate analytical thresholds from baseline regions in samples near the laboratory's amplification target range. Exclude alleles, stutter and other non-noise artefacts. SWGDAM advises against using amplification negatives or reagent blanks for this estimate. Run blanks, extraction negatives and PCR negatives can help characterize background in their respective processes. [SWGDAM 2026, §§3.1.2 and 3.2.3](https://www.swgdam.org/_files/ugd/c380e4_d26decb4e4d44c4cb51e3ed45f9b9eea.pdf#page=4)

**GeneMapper ID-X export**

1. Make a study analysis method with a **1 RFU peak amplitude threshold** for each dye and analyze the samples. Inspect distances in data points between alleles, stutters and ILS-related pull-up.
2. Select the relevant samples, open **Samples Plot**, show all dyes and open the **Sizing Table**.
3. Include **Dye/Sample Peak**, **Sample File Name**, **Marker**, **Allele**, **Height** and **Data Point**. Preserve the asterisk on identified ILS peaks in **Dye/Sample Peak**. Use **Export Table** in the plot window. This export is commonly named with the suffix `SamplePlotSizingTable`.
4. Load the table into the workspace with the six columns `Dye.Sample.Peak`, `Sample.File.Name`, `Marker`, `Allele`, `Height` and `Data.Point`. Keep the ILS channel and all control rows for this workflow. The Sizing Table is already in per-peak format.

**Mask and calculate**

1. Open **AT → Calculate** beside **Calculate analytical threshold (AT1, AT2, AT4, AT7)**. Select the sample table and, for known-allele masking, a verified reference with `Sample.Name`, `Marker` and `Allele`. Check the sample matching.
2. Set **Mask high peaks** and the RFU cutoff if the design calls for it. Select **Mask sample alleles**, a scan window and either per-dye or across-dye masking as appropriate. Per-dye masking covers the known alleles in their channel. Across-dye masking can also cover signal at the same positions in other channels. Select **Mask ILS peaks** to cover a scan window around starred ILS peaks across dyes.
3. Click **Prepare and mask**, select representative samples and compare the flagged peaks with the original EPGs. Adjust and preview again as needed. The masking windows are in data points. The kit selector is used for shading the preview.
4. Specify `k`, the AT2 rank cutoff and the one-sided AT4 alpha. Click **Calculate**. Review all three outputs and preserve them with the chosen settings. In R use `mask_at()` for the preparation step and `calculate_at()` for the direct estimates.

<a href="strvalidator-analytical-thresholds.jpg">
  <img src="strvalidator-analytical-thresholds.jpg" alt="Direct analytical thresholds for synthetic noise_peaks with 200 RFU high-peak masking and a five-data-point ILS window" width="550">
</a>

| Method | Calculation in STR-validator |
| --- | --- |
| AT1 | Mean RFU plus `k × SD`, using the sample standard deviation of retained noise heights. |
| AT2 | Smallest observed height whose empirical cumulative fraction is strictly greater than the chosen cutoff. Tied heights share the fraction at the end of the tie. At a cutoff of 1, AT2 reports the maximum observed height. |
| AT4 | Mean RFU plus `abs(qt(alpha, m - 1)) × sqrt(1 + 1/n) × SD`, where `m` is the retained peak count for the group. The pooled all-dye estimate uses the total number of sample files for `n`. The sample, sample-by-dye and pooled-by-dye estimates use `n = 1`. |
| AT7 | `exp(mean(log(Height)) + k × sd(log(Height)))`, using positive RFU heights and the standard deviation on the natural-log scale. |

The default GUI result names end in `_at`, `_rank` and `_masked`:

- **Thresholds and statistics** are reported for each observed sample/dye pair, the corresponding sample, all samples pooled, and pooled separately by dye. The magnitudes and counts on the sample and pooled levels are repeated across relevant rows. PR #42 aligns results by sample and dye when some pairs have no unmasked observations. An entirely unavailable dye has missing pooled estimates. The calculation reports an error if no unmasked kit-dye peaks remain.
- **Rank table** records each distinct retained height, its rank fraction and observation count.
- **Prepared raw data** records `Dye`, `ILS` and the masking flags, including `Masked`. The calculation excludes the whole ILS dye identified from starred rows, even with ILS window masking off.

To inspect the distribution that actually contributed, use **Tools → Crop** on the prepared table. Discard `Masked` values unequal to `FALSE` using **Character** comparison, then discard rows whose `Dye` equals the ILS dye. Click **Apply** after each operation and **Save**. Use **Result → Distributions → Plot** on `Height`. Compare a raw RFU histogram with one using the logarithm transformation and base `2.718282` to assess the AT1 and AT7 assumptions. Check group counts and finite estimates before summarizing. An SD-based estimate needs at least two usable heights.

For an independent calculation, export the masked raw table, the retained rows and the rank table. In R or a spreadsheet, reproduce the same sample and dye grouping and use the same `k`, rank cutoff and alpha. Compare the resulting estimates and peak counts with the STR-validator summary.

### Choosing a tail probability

For ideal normal noise, the upper-tail probability at mean plus `k` standard deviations is `pnorm(k, lower.tail = FALSE)`. The same calculation applies on the log scale if log heights are normal. With 2,000 eligible noise peaks per profile the expected number above threshold is the product of 2,000 and that probability. These model-based examples assume a common marginal tail probability and do not predict a laboratory's observed false detections.

| `k` | One-sided coverage | Upper-tail probability per peak | Expected exceedances per 2,000 peaks |
| ---: | ---: | ---: | ---: |
| 2 | 97.7250% | 0.022750 | 45.50 |
| 3 | 99.8650% | 0.001350 | 2.70 |
| 4 | 99.9968% | 0.00003167 | 0.0633 |
| 5 | 99.999971% | 0.0000002867 | 0.000573 |

To assess the number of candidate noise peaks per profile, review `Sample.Peaks` from representative blank or negative runs with the optional masks off. The ILS dye is still excluded. Counts and peak distributions can change with kit, instrument, analysis range and sample type. Inspect the influence of spectral bleed-through and the sensitivity tradeoff before selecting study-specific settings. [Bregu et al.](https://pubmed.ncbi.nlm.nih.gov/23130820/) · [Mönich et al.](https://doi.org/10.1016/j.fsigen.2015.07.001) · [Rakay et al.](https://doi.org/10.1016/j.fsigen.2012.06.012) · [Gilder et al.](https://doi.org/10.1111/j.1556-4029.2006.00318.x)

### Dilution-regression method AT6

1. Analyze the serial dilutions in GeneMapper ID-X. Review the **Samples Plot**, remove verified artefacts and quality sensors from the analysis data and export the **Genotypes** table. Prepare slimmed peak data containing `Sample.Name`, `Marker`, `Allele` and `Height`, and a slimmed verified reference containing `Sample.Name`, `Marker` and `Allele`.
2. Put the amount amplified for each observed sample in a numeric `Amount` column in the peak table or in a separate `Sample.Name` / `Amount` table. Use exact observed sample names in the amount table and a common unit. Use picograms for the GUI's default x-axis label or override the label.
3. Open **AT → Calculate** beside **Calculate analytical threshold (AT6)**. Select the peak and reference tables. Select the amount table if the peak data lack `Amount`. Check subsetting, select linear or weighted linear regression, choose a significance level and click **Calculate**.
4. Inspect the `_at6` table and choose **AT → Plot → Plot AT6** to review the fitted line and observations. The table gives one row per amount with `Height` (mean `H`), `Sd`, `Weight`, `N`, `Alpha`, `Lower`, `Intercept`, `AT6`, `Std.Error` and `Slope`.

<a href="strvalidator-at6.jpg">
  <img src="strvalidator-at6.jpg" alt="AT6 linear regression with the synthetic peak, reference and amount tables selected and significance level 0.05" width="520">
</a>

The function fits mean `H` against amount after grouping by distinct amounts. Weighted fitting uses `1 / Sd^2`, so each amount needs usable replication with nonzero dispersion. The displayed upper estimate is `intercept + qt(1 - alpha, n - 1) × residual SD`, where `n` is the number of fitted amounts. `Lower` subtracts the same term. This indirect estimate assumes a suitable linear fit and that the measured blank mean falls within the lower and upper bounds. Compare the result with directly measured baseline noise and assess individual dyes and preparation conditions as appropriate to the study. In R use `calculate_at6()`. [Bregu et al.](https://pubmed.ncbi.nlm.nih.gov/23130820/)

## Sizing precision

**Precision → Calculate** is intended for repeated injections of test material. Use slimmed measured peaks with `Run.Name`, `Cap`, `Sample.Type`, `Marker`, `Allele` and `Size`. Select the kit and plate ID. Allelic ladder wells are excluded by default. Include them only when the design calls for it. To calculate deviations from nominal sizes in R, get the sizes with `get_kit(kit, what = "Size")` and pass that table to `calculate_precision()`.

- The **within** table describes repeatability across capillaries in each injection for each marker and allele. It reports the population SD, range, observed counts and absolute deviations from nominal size when available.
- The **across** table describes variation between injection means, with a population SD of those means. Interpret the statistic within the actual days, batches, instruments and replicate injections represented in the study. Two usable measurements are needed to calculate an SD at the relevant level.
- The **Plot** row in the **Precision** tab also opens the sizing calculation dialog. To inspect ladder-style boxplots, call `plot_precision_gui()` from R and choose the preparation environment.
- For descriptive ladder summaries, use the **Statistics** rows for `Size`, `Data.Point` or `Height` by `Marker` and `Allele`. These pooled summaries and their sample SD answer a different question from within- and across-injection sizing precision.

<a href="strvalidator-precision.jpg">
  <img src="strvalidator-precision.jpg" alt="Precision statistics dialog summarizing ladder_peaks by Marker and Allele with Size as the target" width="520">
</a>

### Expected observations

Select both tables in **Precision → Calculate → Expected observations** to compare against a known study design:

| Table | Required content |
| --- | --- |
| **Plate plan** | One row per planned test well with `Run.Name` and `Cap`. Use the same identifiers as in the peak export. |
| **Verified profile** | One row per distinct `Marker` and `Allele` expected in the material. List a homozygous allele once and preserve microvariants as text. |

<a href="strvalidator-sizing-precision.jpg">
  <img src="strvalidator-sizing-precision.jpg" alt="Sizing precision for the synthetic ESX17 peaks with the plate plan and verified profile selected" width="520">
</a>

For multiple test profiles, put a matching `Profile.ID` on both tables. For example, on a plate with one true ladder and 23 wells containing the same test material, list the 23 planned test wells and supply that material's profile once. The calculation distinguishes absent expected calls from observed wells with unusable sizes, including duplicate calls for the same allele in a well. Review `Missing.Caps`, `Unusable.Caps`, `N.Usable.Alleles` and `Obs.Complete` along with the sizing statistics.

With neither table selected, the calculation suggests the highest usable capillary count observed for each allele across comparable injections. It reports shortfalls from that suggestion and leaves planned study completeness unknown. Compare sizing against the measured allelic ladder separately when assessing a measured ladder window.

## Plots and export

Plot dialogs can expose theme, faceting, point size or shape, transparency, jitter, scale or axis limits, and label angle and justification. Axis limits often require both endpoints. Set a positive lower axis limit when displaying a logarithmic scale. Verify the chosen kit and marker order before interpreting a chart. **Save as object** keeps a ggplot in the workspace for later viewing or editing. **Save as image** opens the image export options.

For a batch export, select the result objects in **Workspace**, then click **Export**. Select **Use object names as file names** for distinct filenames, choose the destination folder and select the appropriate extension or **auto**. Clear **Overwrite existing files** to keep earlier exports. Open the exported files to check delimiters, decimal signs, missing values and plot dimensions. A text export contains table values. Preserve the project or save an R object separately if the analysis record needs R attributes such as the audit trail.

<a href="strvalidator-export.jpg">
  <img src="strvalidator-export.jpg" alt="Batch export with two tutorial tables selected, automatic file extensions, TAB delimiter and overwriting disabled" width="550">
</a>

## Package files and troubleshooting

- **Kit definitions.** `kit.txt` contains kit, marker, dye and allele/bin information used by detection, filtering and visualization. Work with the installed copy identified by `system.file("extdata", "kit.txt", package = "strvalidator")`. **DryLab → Kits** imports and edits definitions. Preserve existing kits when adding a kit and review marker order, dyes, virtual bins, sex markers and quality sensors. Detection can be ambiguous for similar kits or a small marker subset, so select the correct kit manually when needed.
- **Allele frequencies.** `database.txt` is a tab-delimited database accessed with `get_db()`. Keep `Database`, the database sample size `N`, and `Allele`. Marker columns follow `Allele` and have unique names. The bundled database readme describes its contents. [Bundled data files](../extdata/)
- **Language and locale.** `settings.txt` selects the GUI language and file encoding. Language files are under `extdata/languages`. For decimal parsing, verify the export before importing. With an R import explicitly set `dec` when using decimal commas and preserve allele labels as text.
- **Unexpected trimming or joins.** Test patterns on sample names before trimming. Check for case-insensitive matches, substring matches, inverted selection and independent removal of all-empty or all-missing columns. Review the primary and secondary join keys and compare before and after values.
- **Import reports `unused argument (na_strings = na_strings)`.** Install a build with the text import fix and restart R to load it. The original PR #42 snapshot still has this error.
- **Dialogs reopen with stale settings.** Temporarily clear **Save GUI settings**, reopen the dialog and set the inputs explicitly. If the GUI does not load, check `capabilities("tcltk")` and set `options(guiToolkit = "tcltk")` before launching.
- **Reproducibility or a suspected bug.** Record `sessionInfo()`, the package version or commit, study settings and the smallest reproducible example. The package uses `testthat` for regression tests. [Issue tracker](https://github.com/OskarHansson/strvalidator/issues) · [CRAN version archive](https://cran.r-project.org/src/contrib/Archive/strvalidator/)

## References

- Hansson O, Gill P, Egeland T. STR-validator: an open source platform for validation and process control. *Forensic Science International: Genetics*. 2014;13:154–166. [Article](https://pubmed.ncbi.nlm.nih.gov/25178680/)
- Gill P et al. ISFG recommendations on evaluation of STR typing results that may include dropout or drop-in using probabilistic methods. *Forensic Science International: Genetics*. 2012;6:679–688. [Article](https://doi.org/10.1016/j.fsigen.2012.06.002)
- Tvedebrink T et al. Evaluating the weight of evidence by using quantitative short tandem repeat data in DNA mixtures. *Journal of the Royal Statistical Society: Series C*. 2010;59:855–874. [Article](https://doi.org/10.1111/j.1467-9876.2010.00720.x)
- Bregu J et al. Analytical thresholds and sensitivity in forensic DNA analysis. *Journal of Forensic Sciences*. 2013;58:120–129. [Article](https://pubmed.ncbi.nlm.nih.gov/23130820/)
- Mönich UJ et al. Probabilistic characterisation of baseline noise in STR profiles. *Forensic Science International: Genetics*. 2015;19:107–122. [Article](https://doi.org/10.1016/j.fsigen.2015.07.001)
- Oskar Hansson's *STR-validator Manual* (2014), *STR-validator Tutorial* (version 9) and *Estimate Analytical Thresholds Using STR-validator* (2016) are the basis for these guides. [STR-validator website](https://sites.google.com/site/forensicapps/strvalidator)

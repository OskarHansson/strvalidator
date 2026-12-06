# STR-validator tutorial

Work through the PowerPlex ESX 17 serial-dilution example bundled with STR-validator. You will prepare the peaks and reference profiles, compare stutter and balance, score dropout, classify profiles, and inspect sizing variation. The final exercises use made-up inputs to demonstrate analytical thresholds and the serial-dilution heatmaps without requiring another instrument export.

Use a source build of the development version. GUI directions refer to the English Tcl/Tk interface. [Installation instructions](MANUAL.md#install-and-launch)

## Contents

- [1. Prepare the example data](#1-prepare-the-example-data)
- [2. Measure stutter](#2-measure-stutter)
- [3. Measure heterozygote and profile balance](#3-measure-heterozygote-and-profile-balance)
- [4. Score dropout and estimate stochastic thresholds](#4-score-dropout-and-estimate-stochastic-thresholds)
- [5. Classify profiles and count peaks](#5-classify-profiles-and-count-peaks)
- [6. Inspect fragment sizing](#6-inspect-fragment-sizing)
- [7. Add and edit data](#7-add-and-edit-data)
- [8. Estimate analytical thresholds](#8-estimate-analytical-thresholds)
- [9. Plot serial-dilution heatmaps](#9-plot-serial-dilution-heatmaps)
- [10. Save and export](#10-save-and-export)

## 1. Prepare the example data

Import [set3.txt](../extdata/set3.txt), the Genotypes table, and [ref3.txt](../extdata/ref3.txt), the verified reference profiles. In R, use `import()` to trim the controls and ladders from `set3` and reshape both tables to one row per peak. The next steps show the same preparation in the GUI.

```r
library(strvalidator)

example_dir <- system.file("extdata", package = "strvalidator", mustWork = TRUE)
import_example <- function(filename, ...) {
  import(folder = FALSE, import_file = file.path(example_dir, filename),
         file_name = FALSE, time_stamp = FALSE, auto_slim = TRUE, ...)
}

set3 <- import_example("set3.txt", auto_trim = TRUE,
                       trim_samples = "pos|neg|ladder", trim_invert = TRUE)
ref3 <- import_example("ref3.txt")
kit <- "ESX17"

length(unique(set3$Sample.Name))
sort(unique(ref3$Sample.Name))
head(set3)
check_subset(set3, ref3, reverse = TRUE)
```

Expect **32** observed samples, **1,609** rows after reshaping, and three reference profiles, `A2`, `F2` and `bc`. Representative names such as `03-A2.1` and `10-bc9` should each match one reference. The numbered columns have become one column each for allele, height, size and data point. The default `slim_na = TRUE` retains placeholder rows for loci with no observations.

### Open a GUI project

```r
library(strvalidator)
options(guiToolkit = "tcltk")
strvalidator()
```

<a href="strvalidator-welcome.jpg">
  <img src="strvalidator-welcome.jpg" alt="STR-validator Welcome tab with the Manual and Tutorial buttons" width="680">
</a>

1. Find the example folder by running `system.file("extdata", package = "strvalidator")` in the R console. Go to **Workspace → Import → Select file** and choose `set3.txt` from that folder. Leave the delimiter at **TAB** and enable **Auto trim samples** with `pos|neg|ladder` and **Invert** checked. Keep **Auto slim repeated columns** and **Keep all fixed** checked. Import as `set3`.
2. Repeat for `ref3.txt` with **Auto trim samples** cleared and **Auto slim repeated columns** checked. Import as `ref3`. Select `set3` in **Workspace** and click **View** to check the sample count and columns.
3. Choose **Save As**. In the file dialog, navigate to the folder, enter `esx17_tutorial` as the file name and click **Save**. This creates `esx17_tutorial.strv.json`.
4. Use **Save** as you add results. To resume later, use **Workspace → Open** or select the file in **Projects** and click **Open**. Open legacy R workspace files from sources you trust.

<a href="strvalidator-import.jpg">
  <img src="strvalidator-import.jpg" alt="Import dialog for set3.txt with tab separation, inverted sample trimming, and column slimming" width="520">
</a>

The GUI workspace and the R console each have their own result objects. Use the GUI directions or run the R examples. To reuse a console result in a later GUI exercise, load it from the R workspace dropdown.

## 2. Measure stutter

Use `set3` with its additional peaks intact. In **Stutter → Calculate**, choose `set3` and `ref3`, click **Check subsetting**, and select `ESX17` manually if the dialog proposes `ESX17Fast`. Set two backward and one forward stutter positions and select **no overlap between stutters and alleles**. To keep the original offsets in this exercise, set every value in the **Replace** column to `FALSE`. The screenshot shows the default values. Save the result as `set3_stutter`.

<a href="strvalidator-stutter.jpg">
  <img src="strvalidator-stutter.jpg" alt="Stutter ratio calculation for set3 and ref3 with ESX17, two backward positions and one forward position, showing the default Replace values" width="520">
</a>

In **Stutter → Plot**, select the result and plot the ratio by parent allele or peak height. In **Stutter → Statistics** beside **Calculate summary statistics by marker and stutter type**, select `Ratio`, group by `Marker` and `Type`, and use quantile `0.95`. Sort the resulting table by `Ratio.Perc.95` and check the count for each group.

```r
set3_stutter <- calculate_stutter(set3, ref3, back = 2, forward = 1, interference = 0)
stutter_summary <- calculate_statistics(set3_stutter, target = "Ratio",
                                        group = c("Marker", "Type"), count = "Allele",
                                        quant = 0.95)
nrow(set3_stutter)
head(stutter_summary)
```

The example returns **284** stutter observations. The ratio is the stutter height divided by the height of its putative parent allele.

## 3. Measure heterozygote and profile balance

1. In **Balance → Heterozygote balance (intra-locus) → Calculate**, choose `set3`, `ref3` and `ESX17`. Define Hb as **Smaller peak / larger peak**, remove sex markers and quality sensors, and save the result as `set3_hb`. Use **Plot → Hb vs. Height** to inspect the ratio against mean locus peak height. Try faceting by marker.
2. In that group's **Statistics** row for marker summaries, select `Hb` as the target, `Marker` as the grouping column and `0.05` as the quantile. Sort the results by `Hb.Perc.5` to inspect the lower tail.
3. In **Balance → Profile balance (inter-locus) → Calculate**, use the same sample, reference and kit. Choose **Proportional locus balance** and save as `set3_lb`. Use **Plot → Lb vs. Marker** to compare the proportion of profile peak height contributed by each locus.

<a href="strvalidator-heterozygote-balance.jpg">
  <img src="strvalidator-heterozygote-balance.jpg" alt="Heterozygote balance for set3 and ref3 using the smaller-to-larger peak ratio, with sex markers and quality sensors removed" width="520">
</a>

```r
set3_hb <- calculate_hb(set3, ref3, hb = 3, kit = kit, sex_rm = TRUE, qs_rm = TRUE)
hb_summary <- calculate_statistics(set3_hb, target = "Hb", group = "Marker", quant = 0.05)
head(hb_summary[order(hb_summary$Hb.Perc.5), ])

set3_lb <- calculate_lb(set3, ref3, option = "prop", kit = kit)
head(set3_lb)
```

With these settings, **vWA** has the lowest fifth percentile of Hb, about **0.261**. Use the low-tail ratio and the number of contributing observations together when comparing loci.

## 4. Score dropout and estimate stochastic thresholds

1. In **Dropout → Score**, select `set3`, `ref3` and `ESX17`. Keep all four scoring options and **Calculate average peak height** selected. The dialog proposes the minimum observed height as the scoring AT. Use that value for this example. For your own study, set the scoring AT to the cutoff you intend to evaluate. Save as `set3_dropout`.
2. In **Dropout → Calculate**, select the scored `set3_dropout` table and choose `ESX17`. Use a dropout probability of **0.01**, a conservative risk of **0.05** and remove sex markers. The resulting `set3_dropout_t` table contains the point and conservative thresholds for each model, with fit statistics and counts.
3. In **Dropout → Model**, select `set3_dropout`, choose the low-molecular-weight allele model with surviving-allele height, exclude sex markers and turn on **Print model** and **Draw prediction interval**. Click **Plot predicted drop-out probability**. Try x-axis limits of 0 and 1,500 RFU. To inspect the lower tail on a log scale, set positive y-axis limits such as 0.001 and 1. Review the curve, observed events and fit statistic.
4. In **Dropout → Plot**, try **ecdp** for the empirical cumulative distribution of surviving heights, **Dotplot** for individual observations, and **Average peak height** for a dropout heat map by marker. **Amount** and **Concentration** require the corresponding sample data. These plots show scored dropout observations. The separate **Dropout → Heatmap** added in PR #42 shows stochastic threshold estimates by dilution.

<a href="strvalidator-stochastic-threshold.jpg">
  <img src="strvalidator-stochastic-threshold.jpg" alt="Stochastic threshold calculation for set3_dropout with a dropout probability of 0.01 and conservative risk of 0.05" width="520">
</a>

```r
set.seed(42)
set3_dropout <- calculate_dropout(set3, ref3, kit = kit,
                                  threshold = min(set3$Height, na.rm = TRUE))
height_by_sample <- calculate_height(set3, ref3, kit = kit, qs_rm = TRUE,
                                     na_replace = 0, add = FALSE)
set3_dropout <- add_data(set3_dropout, height_by_sample, by_col = "Sample.Name")
set3_dropout_t <- calculate_all_t(set3_dropout, kit = kit, p_dropout = 0.01,
                                  p_conservative = 0.05, rm_sex = TRUE)
print(set3_dropout_t)

survivors <- subset(set3_dropout, Dropout == 1 & Heterozygous == 1 & is.finite(Rfu))
survivors[which.max(survivors$Rfu), c("Sample.Name", "Marker", "Rfu")]

sex_markers <- get_kit(kit, what = "Sex.Marker")
lmw <- subset(set3_dropout, !Marker %in% sex_markers & Heterozygous == 1 &
                Method1 %in% c(0, 1) & is.finite(Height))
lmw_threshold <- calculate_t(data.frame(Dep = lmw$Method1, Exp = lmw$Height),
                             p_dropout = 0.01)
lmw_threshold[c("T", "Tc")]
```

Check for a **622 RFU** surviving allele at **D19S433**. The low-molecular-weight peak-height model gives a point estimate of about **495 RFU** and a conservative estimate of **811 RFU**. Random-allele scoring depends on the random seed. Some threshold variants can have a missing estimate when the model or observed range gives no usable threshold. Review warnings, fit and sample size before interpreting estimates. For dilution-specific threshold fitting, subset the original peak data by amount, score dropout on that subset and then fit the models.

## 5. Classify profiles and count peaks

1. In **Tools → Filter**, select `set3` and `ref3`. Keep matching alleles, add missing loci and keep a locus or sample when there is no matching allele. Save as `set3_filter`. This table retains the alleles of interest and placeholders for loci with no calls.
2. In **Result → Result types → Calculate**, use `set3_filter` and `ESX17`. Leave **Add missing markers** off because the filtering step already added them. Define partial-profile cutoffs of `4,8,16`, and select **SGMPlus** if you want to identify partial profiles that cover the SGM Plus marker subset. Leave mixture subtypes blank. Use **Plot** and clear **Plot proportion** to see counts.
3. In **Result → Number of peaks → Calculate**, use `set3_filter` and enter cutoffs `0,10` with labels `No peaks,Ten peaks or less,More than ten peaks`. Plot the result with **Number of peaks → Plot**.

<a href="strvalidator-result-type.jpg">
  <img src="strvalidator-result-type.jpg" alt="Result type calculation for set3_filter using ESX17, partial-profile cutoffs of 4, 8 and 16, and the SGMPlus marker subset" width="520">
</a>

```r
set3_filter <- filter_profile(set3, ref3, kit = kit, add_missing_loci = TRUE,
                              keep_na = TRUE)
sgm_markers <- paste(get_kit("SGMPlus", what = "Marker"), collapse = "|")
set3_filter_type <- calculate_result_type(set3_filter, kit = kit,
                                          add_missing_marker = FALSE,
                                          partial_limits = c(4, 8, 16),
                                          subset_name = "SGMPlus", marker_subset = sgm_markers)
table(set3_filter_type$Type)

set3_filter_peaks <- calculate_peaks(
  set3_filter, bins = c(0, 10),
  labels = c("No peaks", "Ten peaks or less", "More than ten peaks")
)
table(unique(set3_filter_peaks[c("Sample.Name", "Group")])$Group)
```

Expect 23 samples labelled `Complete profile`, 8 labelled `Partial` and 1 labelled `No result`. The classifier assigns `Complete profile` when every retained row for the sample has a called allele. A heterozygous locus with one surviving allele can still meet that condition. Peak counts are repeated on per-peak rows, so count each sample once when tabulating groups.

## 6. Inspect fragment sizing

### Describe the bundled ladders

Keep the ladder rows from the original wide table, slim them and use the measured sizes. The example export contains only the first 20 peak positions for each locus, so some alleles in the full ESX17 ladder are absent from it.

```r
set3_ladder <- import_example("set3.txt", auto_trim = TRUE, trim_samples = "ladder")
kit_sizes <- get_kit(kit, what = "Size")
ladder_peaks <- merge(set3_ladder, kit_sizes[c("Marker", "Allele")],
                      by = c("Marker", "Allele"))
size_summary <- calculate_statistics(ladder_peaks, target = "Size",
                                     group = c("Marker", "Allele"), quant = 0.5)
head(size_summary[order(size_summary$Size.Sd, decreasing = TRUE), ])

vwa <- subset(ladder_peaks, Marker == "vWA")
ggplot2::ggplot(vwa, ggplot2::aes(Allele, Size)) +
  ggplot2::geom_boxplot() +
  ggplot2::labs(title = "ESX17 ladder sizes at vWA", y = "Measured size (bp)")
```

The three ladders give the largest sample SD at **vWA allele 16**, about **0.091 bp**. To reproduce the summary in the GUI, load `ladder_peaks` and use **Precision → Statistics** beside the size summary, grouping by `Marker` and `Allele`.

<a href="strvalidator-precision.jpg">
  <img src="strvalidator-precision.jpg" alt="Precision statistics dialog summarizing ladder_peaks by Marker and Allele with Size as the target" width="520">
</a>

### Calculate within- and across-injection precision

The bundled example lacks capillary and injection IDs. Use this separate example with two injections, two test capillaries and one allele to see the two sizing calculations.

```r
sizing_peaks <- data.frame(
  Run.Name = rep(c("inj1", "inj2"), each = 2),
  Cap = rep(c(1, 2), 2), Sample.Type = "Sample", Marker = "vWA",
  Allele = "16", Size = c(148.76, 148.84, 148.83, 148.93)
)
sizing <- calculate_precision(sizing_peaks, kit_sizes, plate_id = "Example")
sizing$within[c("Run.Name", "N.Observed.Alleles", "Mean.Size", "SD")]
sizing$across[c("N.Runs", "Mean.Size.Mean", "Mean.Size.SD")]
```

The within-injection population SDs are **0.04** and **0.05 bp**. The SD of the two injection means is also **0.04 bp**. To use the GUI, load `sizing_peaks`, choose **Precision → Calculate**, select `ESX17` and enter the plate ID. View both saved result tables.

Create a plate plan and verified allele profile to try the **Expected observations** inputs. Remove one measured row for the exercise while keeping its well in the plan. The corresponding within-injection row should report one missing expected observation and identify capillary 2.

```r
plate_plan <- unique(sizing_peaks[c("Run.Name", "Cap")])
expected_profile <- data.frame(Marker = "vWA", Allele = "16")
planned <- calculate_precision(sizing_peaks[-2, ], kit_sizes, plate_id = "Example",
                               plate_plan = plate_plan,
                               expected_profile = expected_profile)
planned$within[c("Run.Name", "N.Expected.Alleles",
                 "N.Missing.Alleles", "Missing.Caps", "Obs.Complete")]
```

The screenshot shows the four-row example with both expected-observation tables selected.

<a href="strvalidator-sizing-precision.jpg">
  <img src="strvalidator-sizing-precision.jpg" alt="Sizing precision for the synthetic ESX17 peaks with the plate plan and verified profile selected" width="520">
</a>

## 7. Add and edit data

- **Tools → Copies.** On `ref3`, select observed alleles, allele copies and the heterozygote indicator. Save as `ref3_cop`.
- **Tools → Data.** Add `Heterozygous` and `Copies` from `ref3_cop` to `set3_filter`. Use `Sample.Name` and `Marker` as the two keys. Turn off exact sample-name matching for these reference names and keep **Ignore case** on. For an amount table keyed by observed sample names, use exact matching on `Sample.Name` alone.
- **Result → Summary statistics → Calculate** beside **Calculate peak height metrics.** Select `set3` and `ref3` to obtain `TPH`, `H`, expected and observed counts, and profile proportion.
- **Tools → Crop.** Select `set3`, choose column `Allele` and **Discard values** equal to `OL` with **Character** comparison. Click **Apply**, then **Save** under a new name. The exercise preserves uncalled loci in the result.

```r
ref3_cop <- calculate_copies(ref3, observed = TRUE, copies = TRUE, heterozygous = TRUE)
set3_filter_copies <- add_data(set3_filter, ref3_cop, by_col = "Sample.Name",
                               then_by_col = "Marker", exact = FALSE,
                               what = c("Heterozygous", "Copies"))
set3_no_ol <- set3[is.na(set3$Allele) | set3$Allele != "OL", ]
head(set3_filter_copies[c("Sample.Name", "Marker", "Heterozygous", "Copies")])
head(height_by_sample)
```

## 8. Estimate analytical thresholds

The bundled Genotypes table lacks the low-RFU Sizing Table export used for direct thresholds. The first exercise uses a small artificial Sizing Table. The second uses a separate artificial dilution series with known amounts. For real exports and interpretation, follow the [analytical threshold reference](MANUAL.md#analytical-thresholds).

### Direct estimates AT1, AT2, AT4 and AT7

1. For real data, analyze the representative controls or known-profile samples in GeneMapper ID-X with a study peak amplitude threshold of **1 RFU** per dye. From **Samples Plot**, show all dyes and export the **Sizing Table**, including **Dye/Sample Peak**, **Sample File Name**, **Marker**, **Allele**, **Height** and **Data Point**. Keep the starred ILS labels.
2. In the exercise below, `blank_a.fsa` has only high peaks in the blue channel. Create `noise_peaks` by running the example and load it into **Workspace**. Open the first **AT → Calculate** dialog, select the table and mask heights above **200 RFU**. Leave sample-allele masking off for these blanks. Enable ILS masking with a range of **5 data points**.
3. Click **Prepare and mask** and select a sample to check the flagged peaks. Use `k = 3`, rank cutoff `0.90`, and alpha `0.01`, then click **Calculate**. This creates threshold, rank and masked raw-data tables. For real DNA-containing samples, also supply the verified reference and check the allele and cross-dye windows against the original EPGs.

<a href="strvalidator-analytical-thresholds.jpg">
  <img src="strvalidator-analytical-thresholds.jpg" alt="Direct analytical thresholds for synthetic noise_peaks with 200 RFU high-peak masking and a five-data-point ILS window" width="550">
</a>

```r
noise_peaks <- data.frame(
  Sample.File.Name = rep(c("blank_a.fsa", "blank_b.fsa"), each = 9),
  Dye.Sample.Peak = rep(c("B,1", "B,2", "B,3", "B,4",
                         "G,1", "G,2", "G,3", "G,4", "O,1*"), 2),
  Marker = "TH01", Allele = NA_character_,
  Height = c(240, 250, 260, 270, 12, 15, 20, 21, 1200,
             10, 14, 17, 40, 14, 18, 23, 24, 1200),
  Data.Point = rep(c(100, 200, 300, 495, 125, 225, 325, 498, 500), 2)
)
masked_noise <- mask_at(noise_peaks, mask_height = TRUE, height = 200,
                        mask_sample = FALSE, mask_ils = TRUE, range_ils = 5)
at <- calculate_at(masked_noise, k = 3, rank_t = 0.90, alpha = 0.01)
at_summary <- at[[1]]
at_rank <- at[[2]]
at_masked <- at[[3]]
at_summary[c("Sample.File.Name", "Dye", "Dye.Peaks", "Dye.AT2", "Global.AT2")]
at_rank

ils_dyes <- unique(at_masked$Dye[at_masked$ILS])
noise_used <- subset(at_masked, !Masked & !Dye %in% ils_dyes)
hist(noise_used$Height, main = "Retained noise heights", xlab = "Height (RFU)")
hist(log(noise_used$Height), main = "Log of retained noise heights", xlab = "ln(RFU)")
```

Expect three sample/dye groups, each with three retained peaks. The maxima of the groups are **20**, **17** and **23 RFU**. The pooled AT2 is **23 RFU**. `blank_a.fsa` has no blue row because no blue observations remain. With real data, inspect both histograms and peak counts by dye and sample before choosing the method and cutoff. To reproduce the histograms in the GUI, load `noise_used` and choose **Result → Distributions → Plot → Histogram** with target `Height`. For the log view, enable the transformation and set its base to `2.718282`.

### Dilution regression AT6

The peak table below represents eight samples from one verified profile. Each amount has two samples with different heights. Actual amount tables should use the amount in the PCR reaction and exact observed sample names. For your own data, export the cleaned **Genotypes** table from GeneMapper ID-X and remove quality sensors before this analysis.

```r
at6_ref <- data.frame(Sample.Name = "control", Marker = "TH01", Allele = c("8", "9"))
at6_amount <- data.frame(
  Sample.Name = sprintf("control_%02d", 1:8),
  Amount = rep(c(25, 50, 75, 100), each = 2)
)
at6_peaks <- data.frame(
  Sample.Name = rep(at6_amount$Sample.Name, each = 2),
  Marker = "TH01", Allele = rep(c("8", "9"), 8),
  Height = rep(c(37, 43, 75, 83, 117, 127, 148, 160), each = 2) * c(0.9, 1.1)
)
at6_result <- calculate_at6(at6_peaks, at6_ref, amount = at6_amount,
                            weighted = FALSE, alpha = 0.05)
at6_result[c("Amount", "Height", "Sd", "Lower", "Intercept", "AT6")]
```

In the GUI, load `at6_peaks`, `at6_ref` and `at6_amount`. Use the second **AT → Calculate** dialog. Select all three tables, **Linear regression** and significance level **0.05**, then click **Calculate**. Use **AT → Plot → Plot AT6** to see the height-versus-amount plot. The four rows repeat the intercept of **2.5 RFU** and the AT6 estimate of about **10.57 RFU**. You can also try **Weighted linear regression** because the example has a nonzero SD at each amount. Compare a real AT6 estimate with measured blank noise and review the fitted relationship before interpreting the estimate.

<a href="strvalidator-at6.jpg">
  <img src="strvalidator-at6.jpg" alt="AT6 linear regression with the synthetic peak, reference and amount tables selected and significance level 0.05" width="520">
</a>

## 9. Plot serial-dilution heatmaps

The bundled peak table has no verified per-sample amount column. The tables below illustrate the expected inputs using ng. For the balance plot, join the experimental amount to your `calculate_hb()` results by sample name. For the threshold plot, combine the result tables of separately fitted, comparable dropout models and add the dilution amount used for each fit.

```r
balance_by_amount <- data.frame(
  Amount = c(0.125, 0.125, 0.25, 0.25),
  Marker = c("TH01", "TH01", "TH01", "vWA"),
  Hb = c(0.50, 0.70, 0.82, 0.76)
)
balance_heatmap <- plot_dilution_heatmap(balance_by_amount)
print(balance_heatmap)

threshold_by_amount <- data.frame(
  Amount = c(0.125, 0.25), Explanatory_variable = "Random (Ph)",
  "P(dropout)=0.01@T" = c(60, 44), check.names = FALSE
)
threshold_heatmap <- plot_dilution_heatmap(
  threshold_by_amount, group_col = "Explanatory_variable", value_col = "P(dropout)=0.01@T"
)
print(threshold_heatmap)
```

For the first plot, load `balance_by_amount` into the GUI and use **Balance → Heterozygote balance (intra-locus) → Heatmap**. Select `Amount` as **Dilution amount column** and click **Plot**. At 0.125 ng, TH01 has a median of **0.60** and vWA has a grey cell because that pair has no observation.

<a href="tutorial-balance-heatmap.png">
  <img src="tutorial-balance-heatmap.png" alt="Median heterozygote balance by dilution amount, with a grey cell for vWA at 0.125 ng" width="680">
</a>

For the second, load `threshold_by_amount`, use **Dropout → Heatmap**, choose `Amount` and `P(dropout)=0.01@T`, and click **Plot**. Use **Save as object** to keep each plot.

<a href="tutorial-threshold-heatmap.png">
  <img src="tutorial-threshold-heatmap.png" alt="Stochastic threshold heatmap showing 60 RFU at 0.125 ng and 44 RFU at 0.25 ng" width="680">
</a>

## 10. Save and export

In the GUI, save the project. Select tables and plots in **Workspace**, then click **Export**. For example, select the stutter summary, dropout estimates, threshold results and saved heatmaps. Choose **Use object names as file names**, **auto** for the extension and your output folder. Clear **Overwrite existing files** to keep earlier exports. Check that you can open the resulting tables and images.

<a href="strvalidator-export.jpg">
  <img src="strvalidator-export.jpg" alt="Batch export with two tutorial tables selected, automatic file extensions, TAB delimiter and overwriting disabled" width="550">
</a>

From R, write a tab-delimited table and save a plot with explicit dimensions. This example writes to a temporary directory. To keep the files after closing R, set `output_dir` to a folder you control.

```r
output_dir <- tempfile("strvalidator-tutorial-")
dir.create(output_dir)
write.table(stutter_summary, file.path(output_dir, "stutter_summary.tsv"),
            sep = "\t", row.names = FALSE, na = "")
ggplot2::ggsave(file.path(output_dir, "balance_heatmap.png"), balance_heatmap,
                width = 7, height = 4, units = "in", dpi = 150)
list.files(output_dir)
```

Save the version, input names and study settings with the results. The [manual](MANUAL.md#plots-and-export) describes project formats, plot saving and how to retain the audit trail.

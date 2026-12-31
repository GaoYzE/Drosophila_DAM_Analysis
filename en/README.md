# Drosophila activity and sleep analysis

These four R scripts process one-minute activity counts from Drosophila Activity Monitors (DAM). The scripts provide English prompts, warnings and error messages. To switch from another edition in RStudio, choose **Session → Restart R** and source the English scripts. The commands, calculations and file formats are the same across all three editions. Some worksheet names, notes in exported files and legacy text retain their original wording. R, RStudio and third-party packages may use a different language.

> DAM Auto’s console prompts, warnings and error messages were translated from Chinese into English and Japanese using AI.

## Getting started

Use R 4.1 or later. In RStudio, open a file from the `R` folder as UTF-8 and click **Source**. Run the matching command below in the Console. Each script works independently.

| File | Command | What it does |
|---|---|---|
| [actgraph_auto.R](R/actgraph_auto.R) | `actgraph_auto()` | Review activity and periods of inactivity for each channel. Save the channels you want to exclude. |
| [ld_auto.R](R/ld_auto.R) | `ld_auto()` | Plot mean activity and sleep over a 24-hour light–dark (LD) cycle. |
| [continuous_auto.R](R/continuous_auto.R) | `continuous_auto()` | Follow activity and sleep across consecutive days, including the transition from LD to constant darkness (DD). |
| [dam_auto.R](R/dam_auto.R) | `dam_auto()` | Calculate 12 behavioural measures for each fly, compare groups and export figures. |

If you need to install the packages for all four scripts, run this once.

~~~r
install.packages(c("ggplot2", "ggetho", "ggprism", "patchwork", "openxlsx"))
~~~

## Review the channels once

1. Run `actgraph_auto()` and select a Monitor TXT file. Check the group name, lighting schedule and date range for each recording.
2. Inspect the channel plots and `Channel_review.csv`. Long stretches of zero counts warrant a closer look. They do not establish when a fly died.
3. At the channel prompt, enter the original channel numbers to exclude, for example `3,5,8-10`. Enter `0` to keep all channels. At the final prompt, type **Y** and press Enter to save `Channel_selection.csv`. Pressing Enter alone accepts **S** and saves only the plots and review table.
4. When you run one of the other scripts, select the `Channel_selection.csv` you want in the first file dialog. Keep the file alongside the original TXT files or in a folder one level below them. If there are multiple review folders, choose the list for the intended recording interval.

To set up groups and exclusions manually, select a Monitor TXT file instead. Confirm the analysis dates separately. Review the exclusions again if the analysis extends beyond the dates you checked.

## Reading the results

- **Channel review.** The scale runs from 0 to 50. A bar that extends beyond the scale is clipped in the plot. Its full count still contributes to the total.
- **Mean LD profiles.** For each fly, the script first averages the values recorded at the same Zeitgeber time across days. It then calculates the group mean and standard error of the mean (SEM) across flies. See `LD_bins.csv`.
- **Continuous recordings.** DD shading follows the previous lighting schedule as a visual reference. The flies remain in darkness throughout DD.
- **Group comparisons.** For two independent groups, the default follows the lab’s F-test procedure to choose between Welch’s and Student’s two-sided t-tests. For three or more groups, the script runs a one-way ANOVA and Tukey’s HSD test. These procedures assume independent observations.
- **Legacy.** Analyses of raw files also preserve the lab’s earlier output formats. A monitor error can leave a recorded zero in the legacy output. Check the status information before interpreting it as inactivity.

## Redrawing a plot

For LD profiles, select `LD_bins.csv`. For continuous recordings, select `Continuous_activity.csv` and keep `Continuous_sleep.csv`, `Continuous_info.csv` and `Continuous_settings.csv` in the same folder. For behavioural measures, select `Individuals.csv`. Redrawing leaves the earlier results in place.

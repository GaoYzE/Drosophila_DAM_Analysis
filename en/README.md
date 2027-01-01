### DAM Auto

DAM Auto is a set of R scripts for analysing activity and sleep in fruit flies. Import TXT files from a Drosophila Activity Monitor (DAM) to select channels, run statistical analyses and create publication-quality figures.

- **Review channels once.** Reuse saved group assignments and channel selections across analyses.
- **Automate statistical analysis.** Calculate 12 behavioural measures and compare them across groups.
- **Customise figures.** Choose from several plot styles and redraw figures from saved results.
- **Export results automatically.** Get both Excel and CSV files for further analysis.

Start with a Monitor TXT file containing one-minute activity counts from a Drosophila Activity Monitor (DAM). The four scripts work independently. If this is your first time using DAM Auto, start by reviewing the channels before plotting activity and sleep or comparing groups.

## Getting started

We recommend R 4.1 or later. Run the following command once in the RStudio Console to install the required packages.

~~~r
install.packages(c("ggplot2", "ggetho", "ggprism", "patchwork", "openxlsx"))
~~~

In RStudio, open `actgraph_auto.R` from the `R` folder as UTF-8 and click **Source**. Type `actgraph_auto()` in the Console and press Enter. For the other scripts, use the matching file and command in the table below.

| File | Command | What it does |
|---|---|---|
| [actgraph_auto.R](R/actgraph_auto.R) | `actgraph_auto()` | Review activity and periods of inactivity for each channel. Save the channels you want to exclude. |
| [ld_auto.R](R/ld_auto.R) | `ld_auto()` | Plot mean activity and sleep over a 24-hour light–dark (LD) cycle. |
| [continuous_auto.R](R/continuous_auto.R) | `continuous_auto()` | Follow activity and sleep across consecutive days, including the transition from LD to constant darkness (DD). |
| [dam_auto.R](R/dam_auto.R) | `dam_auto()` | Calculate 12 behavioural measures for each fly, compare groups and export figures. |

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
- **Group comparisons.** For two independent groups, the script uses an F-test by default to choose between a two-sided Welch’s t-test and a two-sided Student’s t-test. For three or more groups, the script runs a one-way ANOVA and Tukey’s HSD test. These procedures assume independent observations.
- **Legacy folder.** A zero in these tables can reflect a monitor error. Check the status information before interpreting it as inactivity.

## Redrawing a plot

For LD profiles, select `LD_bins.csv`. For continuous recordings, select `Continuous_activity.csv` and keep `Continuous_sleep.csv`, `Continuous_info.csv` and `Continuous_settings.csv` in the same folder. For behavioural measures, select `Individuals.csv`. Redrawing leaves the earlier results in place.

> DAM Auto’s console prompts, warnings and error messages were translated from Chinese into English and Japanese using AI.

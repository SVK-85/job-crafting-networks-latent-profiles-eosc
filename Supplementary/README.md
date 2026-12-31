# Supplementary material for the job crafting study

[Project README](../README.md) · [Reference results](../Results/README.md) · [Reproduction guide](../Reproducibility/README.md) · [Quarto guide](../quarto/README.md) · [Maintenance and Reproducibility Record](../Reproducibility/MAINTENANCE.md)

**[Open the supplementary material (PDF, 45 pages)](supplementary.pdf)** · [Read the preprint](https://www.psyarxiv.org/preprint/9xnh9/v1)

This supplement accompanies *Psychometric Networks and Latent Profiles of Job Crafting* by Andrea Svicher and Mirko Duradoni. It reports results from the [14 December 2026 run on the EOSC EU Node](../Results/provenance/run_summary.json).

## Find a table or figure

Use the bookmarks in your PDF reader to jump to any of the **25 tables** and **17 figures**. The 32 references appear on pages 43–45.

| Topic | Tables | Figures |
| --- | --- | --- |
| Measurement models, UWES-3 scalability and factor loadings | S1–S5 (pp. 1–5) | — |
| Latent network model comparisons, loadings and edge weights | S6–S8 (pp. 6–8) | — |
| Summed scores, reliability and correlations | S9–S10 (pp. 9–10) | — |
| Latent profile selection, classification and indicator means | S11–S13 (pp. 11–13) | S1–S5 (pp. 26–30) |
| Meaningful work and work engagement by profile | S14–S15 (pp. 14–15) | S6 (p. 31) |
| Demographic characteristics and comparisons by profile | S16–S17 (pp. 16–17) | — |
| Observed-score network, score distributions and centrality | S18–S19 (pp. 18–19) | S7–S9 (pp. 32–34) |
| Edge weights and expected influence, including bootstrap comparisons | S20–S22 (pp. 20–22) | S10–S13 (pp. 35–38) |
| Bridge nodes and normalized bridge expected influence | S23–S24 (pp. 23–24) | S14–S17 (pp. 39–42) |
| Bootstrap diagnostics and correlation stability | S25 (p. 25) | — |

## Reading the profile results

**Where is the five-profile solution?** Figure 3 in the manuscript shows the [retained five-profile solution](../Results/Step12_LPA_and_Auxiliary_Analyses/7.Step12_5_Profiles_Bars.pdf). Figures S1–S5 show the alternatives with 2, 3, 4, 6 and 7 profiles, respectively. Table S13 gives the profile sizes and standardized indicator means.

**Which table should I use to compare outcomes?** Table S14 reports pairwise differences in meaningful work and work engagement. The Bolck–Croon–Hagenaars (BCH) method accounts for classification error. The authors applied Holm’s correction separately to the ten comparisons for each outcome. For descriptive summaries based on each participant’s most likely profile, see Table S15 and Figure S6.

## Reading the network results

**Why does the sample size change?** The latent profile analysis included 814 participants. The observed-score network used the 723 participants with complete scores on all nine variables (Table S18).

**How do I read Table S21 and Figure S11?** On page 21, find the row with ISJR–ICJD under *Edge 1* and ICJD–UWES-3 under *Edge 2*. ISJR denotes increasing structural job resources, ICJD denotes increasing challenging job demands, and UWES-3 measures work engagement. The table reports Edge 2 minus Edge 1. The [estimated difference](../Results/Step14_Joint_GGM_Bootstrap_and_Stability/13.Step14_Edge_Difference_Tests.csv) rounds to −0.115, with a pointwise 95% bootstrap interval of [−0.231, −0.004]. In Figure S11 (p. 36), black off-diagonal cells indicate intervals that exclude zero and gray cells indicate intervals that include zero.

The 55 edge comparisons were exploratory, without adjustment for multiple testing. In the macOS rerun on 31 December 2026, the interval for this pair included zero. The other 54 comparisons agreed across runs on whether their intervals included zero. The [Step 14 Monte Carlo check](../Reproducibility/MAINTENANCE.md#monte-carlo-uncertainty-in-step-14) examines uncertainty in the upper endpoint. The PDF preserves the original EOSC results.

## Trace or rebuild the supplement

- [Find the source files](../quarto/inventory/components.json) for each table and figure or [compare the bootstrap tables with their plots](../Results/README.md#supplementary-results).
- [Rebuild the Word and PDF documents](../quarto/README.md#1-run-the-project) with [WriteR.R](../quarto/WriteR.R) using the archived results. The [Quarto guide](../quarto/README.md#23-follow-a-result-into-the-supplement) explains how the reporting code assembles the supplement.
- [Rerun the analyses](../README.md#run-the-analyses-from-one-file) with LauncheR.R and [compare the estimates](../Reproducibility/README.md#what-to-look-for) with the reference run.

<details>
<summary>Verify the archived PDF</summary>

The [PDF at commit `a275f7f`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/a275f7fd27b14a73c0533469b74a53883d81f3fe/Supplementary/supplementary.pdf) is 2,592,560 bytes. Its SHA-256 checksum is `9e697aa8a081bf03b9e5879c2c921e7ee9925483943958fd005b1a4c89d02277`.

Use this checksum to verify a downloaded copy of the archived PDF. A fresh build can have a different checksum. Check rebuilt files against [their own verification records](../quarto/README.md#31-inspect-the-deliverables-and-records).

</details>

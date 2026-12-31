# Maintenance and Reproducibility Record

[Back to the project README](../README.md) · [EOSC reproduction guide](README.md) · [Reference results](../Results/) · [Step 14 Monte Carlo check](#monte-carlo-uncertainty-in-step-14)

This record documents changes to the computational workflow for *Psychometric Networks and Latent Profiles of Job Crafting* since the [preprint](https://www.psyarxiv.org/preprint/9xnh9/v1). The reference for comparing estimates is the [EOSC EU Node run of 14 December 2026](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/provenance/run_summary.json).

## 30 December 2026 · Single-file startup

**Why we made the change.** Previously, downloading `LauncheR.R` alone was insufficient to run the analyses with the default settings. The [previous launcher](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/a130e05ddfd75252514d466fc3f7b744bcbdf4bb/LauncheR.R#L118-L180) expected local scripts unless the user explicitly requested a remote copy. Manually assembling the files also introduced a risk of mixing versions.

**What changed.** The [updated launcher](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/a275f7fd27b14a73c0533469b74a53883d81f3fe/LauncheR.R#L128-L285) checks for a complete local set of the 16 published scripts. With the default settings, it uses that set only if every SHA-256 checksum matches. Otherwise, it leaves local files untouched and downloads the scripts from the [original analysis commit](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef) into a new run directory. If verification fails, the analyses do not start. Separate directories keep new standalone results distinct from earlier runs.

**What stayed the same.** The [commit](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/commit/a275f7fd27b14a73c0533469b74a53883d81f3fe) changed `LauncheR.R`, `README.md` and `Reproducibility/README.md`. It left Steps 00–15, the data source, model specifications, reference outputs and historical checksums unchanged. Whether a new run recovers the estimates also depends on the input data and computing environment.

## Which version should I use?

| Task | Version and evidence |
| --- | --- |
| Rerun the analyses from one file | Use the [maintained launcher](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/a275f7fd27b14a73c0533469b74a53883d81f3fe/LauncheR.R) and the [startup instructions](../README.md#run-the-analyses-from-one-file). It retrieves the 16 scripts from [`1bbc58b`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef). |
| Verify the historical files | Use [`9ed9518`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1) and follow the [checksum instructions](README.md#verify-the-published-files). This snapshot includes the original launcher, 16 scripts and a manifest of 181 public outputs. |
| Rebuild the paper and supplement | [WriteR.R](../quarto/README.md#2-trace-the-data-and-code) uses 135 [versioned inputs](../quarto/inventory/results-lock.json) from [`5a1f520`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/5a1f520952c53a5db55552707085336528052fa7). These include four additional Step 12 reporting exports (CSVs 20–23). A standard analysis run does not write those four files directly. |

The [Zenodo archive](https://zenodo.org/records/23769396) documents an earlier run on 29 October 2026. Use the December snapshot for comparisons with the reference estimates.

### Why the launcher checksum differs

The [historical code manifest](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/provenance/CODE_SHA256SUMS.txt) covers 17 R files. Comparing the maintained launcher against that manifest produces one expected mismatch. All 16 analysis scripts should still match. Investigate any discrepancy in those scripts before interpreting the results.

| Launcher | SHA-256 |
| --- | --- |
| [Original](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/LauncheR.R) | `ffaa28432e50d76fed0d6b5cf44143838705525ace7fb803e5ddcc495d484695` |
| [30 December update](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/a275f7fd27b14a73c0533469b74a53883d81f3fe/LauncheR.R) | `372e58010ac98ea1db19c68a3d0f2bc160eb886cbfb848ee69615a703266fddb` |

## Verification as of 31 December 2026

**Reference run.** The [EOSC execution record](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/provenance/step_status.csv) documents completion of all 16 steps under Ubuntu 24.04.5 LTS and R 4.6.1 on 14 December. This run predates the launcher update.

**Rerun by the authors.** On 31 December, we downloaded the maintained launcher on macOS arm64 with R 4.6.2. A standalone `--check` retrieved and parsed all 16 scripts. A separate SHA-256 calculation confirmed that all 16 matched the historical manifest. We then ran the workflow once from the launcher alone, using a writable R library and `en_US.UTF-8` for the session. All required packages were already available, so this run did not test installation of missing packages. All 16 steps completed in 382.42 seconds. R reported 16 warnings without retaining the individual messages in the run log. Their causes remain unresolved.

### What the rerun reproduced

The source file matched the recorded checksum (814 participants, 59 variables). The rerun produced counterparts for all 181 files in the [reference manifest](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/OUTPUT_SHA256SUMS.txt). We compared the 115 CSVs by matching identifiers, numerical values, missingness and statistical decisions. The comparison used audit criteria set after the preprint and before examining differences. We subsequently corrected the classification of several fields without changing the thresholds.

- **Measurement models.** The bifactor model M6 again yielded a negative residual variance for JCQ-03. It remained inadmissible in both runs, consistent with Table 1. The pruned latent network retained the same seven positive edges.
- **Latent profiles.** Five profiles again minimized [BIC](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step12_LPA_and_Auxiliary_Analyses/18.Step12_LPA_Fit_Indices.csv) (28,572.38 for five profiles and 28,583.18 for six). The bootstrap likelihood ratio test continued to favor six over five profiles. All five group sizes and the decisions for the auxiliary outcome comparisons agreed.
- **Observed network.** Both runs retained the same 11 positive edges among 36 possible pairs in 723 complete cases. Cognitive crafting and meaningful work remained the two bridge nodes identified by the study procedure.

### One exploratory comparison changed

The [supplement](../Supplementary/supplementary.pdf) reports exploratory pairwise tests of differences between retained edges in **Table S21** (p. 21) and **Figure S11** (p. 36). Each run used 2,000 nonparametric bootstrap samples for these tests. The intervals were pointwise, without adjustment for multiple comparisons.

| Comparison | Intervals excluding zero on EOSC | Intervals excluding zero on macOS | Decisions in agreement |
| --- | --- | --- | --- |
| [Edge weights](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step14_Joint_GGM_Bootstrap_and_Stability/13.Step14_Edge_Difference_Tests.csv) | 32 of 55 | 31 of 55 | 54 of 55 |
| [Expected influence](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step14_Joint_GGM_Bootstrap_and_Stability/10.Step14_EI_Difference_Tests.csv) | 24 of 36 | 24 of 36 | 36 of 36 |
| [Normalized bridge expected influence](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step15_Joint_GGM_Bridge_Nodes/18.Step15_Bridge_EI_Difference_Tests.csv) | 18 of 36 | 18 of 36 | 36 of 36 |

The affected contrast subtracts the weight of the **ISJR–ICJD** edge from that of the **ICJD–UWES-3** edge. ISJR denotes increasing structural job resources, ICJD denotes increasing challenging job demands, and UWES-3 measures work engagement.

| Run | Estimated difference | 95% bootstrap interval | Excludes zero |
| --- | ---: | --- | --- |
| EOSC, 14 December | −0.114710 | [−0.230644, −0.004022] | Yes |
| macOS, 31 December | −0.114710 | [−0.231310, +0.001723] | No |

The two edges ranked fourth and sixth by weight. The decision changed for this pair alone. Across all three families of exploratory tests, **126 of 127 decisions agreed**.

All 19 comparisons involving at least one of the two strongest edges agreed across runs. The interval for their difference included zero. Each of the two edges was stronger than each of the nine remaining edges under the study’s exploratory criterion.

### Monte Carlo uncertainty in Step 14

The upper endpoint of the bootstrap interval moved by **0.005745**, from −0.004022 on EOSC to +0.001723 on macOS. To assess how precisely 2,000 replicates estimated this endpoint, we examined the 97.5th percentile of the macOS bootstrap distribution.

For each of 2,000 distinct replicate identifiers, we matched one weight for each edge and computed (ICJD–UWES-3) minus (ISJR–ICJD), as in Table S21. All pairs were complete. We retained zero weights and performed no new model fits or resampling. Of the 2,000 differences, 1,946 were negative (97.30%), 54 were positive (2.70%) and none was zero. These proportions describe the bootstrap draws.

Recomputing the sample difference and the two [type 6 sample quantiles in R](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/quantile.html) reproduced the macOS CSV values exactly. The two intervals below answer different questions.

| Question | Interval from the macOS run |
| --- | --- |
| What is the 95% bootstrap interval for the difference between edge weights? | [−0.231310, +0.001723] |
| How precisely was the upper endpoint estimated? | 95% Monte Carlo interval [−0.006119, +0.012366] |

The Monte Carlo interval includes both **zero** and the **EOSC upper endpoint of −0.004022**. The change in classification is consistent with the precision available from 2,000 replicates. This check cannot establish whether the two runs sampled the same bootstrap distribution or isolate the effects of the operating system, R version or parallel processing. We retained both results. **The estimated difference was negative in both runs. Whether its interval excluded zero was sensitive to Monte Carlo uncertainty.**

<details>
<summary>How to verify the Monte Carlo interval ranks in R</summary>

We used a binomial interval based on order statistics, conditional on the observed data and assuming independent, identically distributed bootstrap draws. The calculation targets the 97.5th percentile of the bootstrap distribution. The bounds are the **1,936th** and **1,964th** smallest paired differences. Their binomial coverage is 95.54% under continuity. Ties at the target quantile can make the interval conservative.

The following base R code reproduces the ranks and their coverage from the number of draws alone.

```r
B <- 2000L
p <- 0.975
L <- qbinom(0.025, size = B, prob = p)
U <- qbinom(0.975, size = B, prob = p) + 1L
coverage <- pbinom(U - 1L, B, p) - pbinom(L - 1L, B, p)
c(lower_rank = L, upper_rank = U, coverage = coverage)
```

To recover the numerical limits, sort the 2,000 paired differences in ascending order and select ranks `L` and `U`. The archived summary CSVs alone do not contain these draws. The limits above come from the saved macOS bootstrap object.

The [R documentation](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/Binomial.html) describes the binomial functions. [Hesterberg (2015)](https://doi.org/10.1080/00031305.2015.1089789) discusses Monte Carlo variation in bootstrap estimates.

</details>

### Numerical tolerances and graphical checks

Across 47,599 finite numeric cells, 313 exceeded their audit thresholds in nine CSVs. These are counts of table entries, including repeated statistics.

- **Step 09.** Of 282 flagged entries, 275 concerned M6 and seven repeated the same scaled baseline chi-square statistic. The model admissibility decisions were unchanged.
- **Step 14.** The 31 flagged entries were bootstrap summaries or interval endpoints. The shift of 0.005745 in the upper endpoint for the affected pair was smaller than the descriptive threshold of 0.02. We detected the change by checking whether each interval included zero, independently of the numerical threshold.

For fitted parameters, the audit threshold was 10⁻⁵ + 10⁻⁶ × |reference value|. For large-scale fit statistics, it was 10⁻³ + 10⁻⁷ × |reference value|. The bootstrap threshold is a screening rule. It does not establish statistical equivalence.

The graphical review flagged six plots in both PDF and PNG format. Two symmetric cells in the edge comparison matrix represent the same changed decision. The public archive lacks the original EOSC bootstrap objects needed to compare individual draws between runs.

### Automated checks

The [public Metacheck report for preprint v1](https://lakens.github.io/psyarxiv_metacheck/9xnh9_v1/) recorded a failure at the R library directory check. In a separate author-initiated test on 31 December, the server could not create the standalone run directory. The authors checked all 23 transcribed entries, including two duplicates, against the macOS results. Successful execution on the Metacheck server remains unverified.

## Documentation principles

We record exact software versions and preserve script history following [Sandve et al. (2013), rules 3–4](https://doi.org/10.1371/journal.pcbi.1003285). We describe dependencies and provide runnable examples following [Wilson et al. (2017), sections 2g and 3a](https://doi.org/10.1371/journal.pcbi.1005510).

[Return to workflow maintenance and version history](../README.md#workflow-maintenance-and-version-history)

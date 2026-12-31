# Reproducing the job crafting analyses on the EOSC EU Node

[Project README](../README.md) · [Results guide](../Results/README.md) · [Archived EOSC outputs (9ed9518)](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results) · [Maintenance and Reproducibility Record](MAINTENANCE.md) · [OSF preregistration](https://osf.io/b4hwr/)

Follow the **[step-by-step EOSC guide (TXT)](EOSC_Reproduction_Guide.txt)** to rerun the 16-step AxelF workflow and compare your results with the **14 December 2026** reference run. To save the guide, select **Download raw file**.

| Task | Start here |
| --- | --- |
| Run locally | [Single-file instructions](../README.md#run-the-analyses-from-one-file) with the maintained launcher |
| Check the archive without R | [Verify the published files](#verify-the-published-files) |
| Rerun on the EOSC EU Node | [Reproduce the analyses](#reproduce-the-analyses) using the original launcher |
| Compare results | [What to look for](#what-to-look-for) · [Step 14 Monte Carlo check](MAINTENANCE.md#monte-carlo-uncertainty-in-step-14) |

## Reference run

| Record | Reference value |
| --- | --- |
| Analysis code | [`1bbc58b`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef) · Original `LauncheR.R` and Steps 00–15 |
| Archived results | [`9ed9518`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1) · Code, execution records and 181 public outputs |
| Input | [Dataset and metadata (Figshare v1)](https://doi.org/10.6084/m9.figshare.25941610.v1) · [Download BaseDatos814.sav](https://ndownloader.figshare.com/files/46740349) · [814 participants and 59 variables](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step01_Data_Import_and_Provenance/5.%20Step01_Source_Provenance.csv) |
| Virtual machine | x86_64 · 16 vCPUs · 64 GB RAM · 100 GB boot volume |
| Software | Ubuntu 24.04.5 LTS · R 4.6.1 · BLAS and LAPACK 3.12.0 |
| Dependencies | [28 required R packages](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step00_Computational_Environment/3.Step00_Package_Versions.txt) · [22 selected Ubuntu packages](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/provenance/Step00_Linux_Dependencies.txt) |
| Execution | [16 of 16 steps completed](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/provenance/step_status.csv) · [17:27:39–17:38:21 UTC](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/provenance/run_summary.json) |

Step durations totaled **642.40 seconds**, excluding installation. Minimum hardware requirements remain unknown. Appendix A lists 242 installed R packages. Current CRAN versions may differ.

## Verify the published files

Download the [historical snapshot (ZIP)](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/archive/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1.zip) and extract it. The [code manifest](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/provenance/CODE_SHA256SUMS.txt) includes the original launcher. The [30 December 2026 update](MAINTENANCE.md#why-the-launcher-checksum-differs) changed the launcher’s checksum while preserving all 16 analysis scripts.

On Ubuntu, run these checks from the extracted folder containing `LauncheR.R` and `Results/`. They cover the execution records, 17 R files and [181 archived outputs](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/OUTPUT_SHA256SUMS.txt).

```bash
(
  set -e
  (cd Results && sha256sum --quiet -c provenance/SHA256SUMS)
  sha256sum --quiet -c Results/provenance/CODE_SHA256SUMS.txt
  (cd Results && sha256sum --quiet -c OUTPUT_SHA256SUMS.txt)
  echo "All reference checksums match."
)
```

If a checksum fails, verify the commit and inspect the named file. For a new run, compare estimates and decisions instead of file hashes.

## Reproduce the analyses

On a fresh Ubuntu VM, follow the [guide](EOSC_Reproduction_Guide.txt) in one Bash session.

1. **Prepare the environment (sections 1–4).** Keep the archive, setup and analysis directories separate. Run Step 00 to prepare the R library.
2. **Run Steps 00–15 (sections 5–6).** Restart at Step 00 in the analysis directory. It creates all output folders under `Results_Job_Crafting/` in advance.
3. **Confirm completion (section 7).** Check `logs/run_*/step_status.csv` for 16 completed steps and `run_outcome.csv` for `through = 15` and `outcome = COMPLETED`. Section 7 also verifies the input and checks for 181 nonempty files.
4. **Compare estimates (sections 8–9).** Set tolerances in advance. Section 8 reports absolute differences for selected estimates. Review model diagnostics and statistical decisions separately.

The public `Results/` folder omits Step 02 files even though the step completed.

### What to look for

| Step | Reference finding | What to compare |
| --- | --- | --- |
| 03 · Data cleaning | [177 responses](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step03_Data_Cleaning_and_Descriptives/1.Step03_Cleaning_and_Missing.csv) were recoded as missing. | Compare counts by item. |
| 08–09 · Measurement models | M6 converged but failed the [post-fit check](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step08_JCS_JCQ_CFA/36.Step08_JC21_M6_Checks.csv) because of a [negative residual variance](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step09_JCS_JCQ_LNM/4.Step09_JC21_Model_Checks.csv). | Check admissibility and match the [pruned latent network edges](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step09_JCS_JCQ_LNM/38.Step09_JC21_LNM_Pruned_Edges.csv) by variable pair. |
| 12 · Latent profiles | [BIC](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step12_LPA_and_Auxiliary_Analyses/18.Step12_LPA_Fit_Indices.csv) was lowest for five profiles (28,572.38). The bootstrap likelihood ratio test favored six over five. | Align profiles by score patterns and sizes before comparing [posterior probabilities](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step12_LPA_and_Auxiliary_Analyses/19.Step12_LPA_APP_By_Profile.csv) and auxiliary outcomes. |
| 13 · Observed network | [723 complete cases](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step13_Joint_GGM_on_JC_WAMI_UWES/1.Step13_Sample_Flow.csv) yielded [11 positive edges](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step13_Joint_GGM_on_JC_WAMI_UWES/20.Step13_EBICglasso_Edges.csv) among 36 pairs. | Check the sample, selected edges, signs and weights. |
| 14–15 · Bootstrap and bridge nodes | Both [Step 14 procedures](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step14_Joint_GGM_Bootstrap_and_Stability/9.Step14_Bootstrap_Diagnostics.csv) completed 2,000 replicates each. Step 15 identified [JCQ_CC and WAMI_total](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step15_Joint_GGM_Bridge_Nodes/2.Step15_Bridge_Nodes.csv) as bridge nodes. | Review warnings, interval endpoints, stability coefficients and bridge node selection. |

### Check the 55 edge comparisons separately

Section 8 checks Step 14 diagnostics and stability. For the exploratory tests, compare the [reference CSV](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step14_Joint_GGM_Bootstrap_and_Stability/13.Step14_Edge_Difference_Tests.csv) with `13.Step14_Edge_Difference_Tests.csv` in your run. Match `id1` and `id2` in order. Check the difference (second edge minus first), both interval endpoints and whether the 95% interval includes zero.

In the 31 December macOS rerun, **one of 55 decisions changed** even though the estimate agreed to six decimal places. The [Step 14 Monte Carlo check](MAINTENANCE.md#monte-carlo-uncertainty-in-step-14) examines uncertainty in the upper endpoint.

## Troubleshooting and sharing

See section 10 for failed downloads, installation and interrupted runs. Report both commits, the input checksum, software versions, worker counts, warnings, tolerances and discrepancies. Keep individual data, model objects and logs private.

[Back to the project README](../README.md) · [Review the verification results](MAINTENANCE.md#verification-as-of-31-december-2026)

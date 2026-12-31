# Job crafting analyses on the EOSC EU Node

[Project README](../README.md) · [Reproduction guide](../Reproducibility/README.md) · [Maintenance and Reproducibility Record](../Reproducibility/MAINTENANCE.md)

This directory contains the public results of the **14 December 2026** AxelF run for *Psychometric Networks and Latent Profiles of Job Crafting*. Use the index below to trace a result in the [preprint](https://www.psyarxiv.org/preprint/9xnh9/v1) or [supplement (PDF)](../Supplementary/supplementary.pdf) to the files behind it.

[Manuscript](#manuscript-tables-and-figures) · [Supplement](#supplementary-results) · [File layout](#file-layout) · [Execution record](#execution-record) · [Verification](#verification)

## Manuscript tables and figures

| In the paper | What to inspect | Key files |
| --- | --- | --- |
| Table 1 | Fit of the six measurement models | [Model comparison](Step08_JCS_JCQ_CFA/38.Step08_JC21_Model_Comparison.csv) · [M6 diagnostic](Step08_JCS_JCQ_CFA/36.Step08_JC21_M6_Checks.csv) |
| Table 2 | Scores, reliability and associations | [Descriptive statistics and reliability](Step10_Scores_and_Reliability/2.Step10_Score_Descriptives_and_Reliability.csv) · [Pearson correlations](Step11_Zero_Order_Pearson_Correlations/1.Step11_Zero_Order_Pearson_Correlations.csv) |
| Table 3 | Selection of the five-profile solution | [Fit indices](Step12_LPA_and_Auxiliary_Analyses/18.Step12_LPA_Fit_Indices.csv) · [Average posterior probabilities](Step12_LPA_and_Auxiliary_Analyses/19.Step12_LPA_APP_By_Profile.csv) |
| Table 4 | Meaningful work and work engagement by profile | [Means, standard errors and 95% intervals](Step12_LPA_and_Auxiliary_Analyses/23.Step12_BCH_Means_and_Pointwise_CI.csv) · [Holm-adjusted contrasts](Step12_LPA_and_Auxiliary_Analyses/21.Step12_BCH_Pairwise_Comparisons.csv) · [Omnibus tests](Step12_LPA_and_Auxiliary_Analyses/14.Step12_LCPA_BCH_Final_Table.csv) |
| Figure 1 | FlexyFlow study workflow | Author-supplied screenshot in the [preprint](https://www.psyarxiv.org/preprint/9xnh9/v1) |
| Figure 2 | Pruned latent network | [Path diagram (PNG)](Step09_JCS_JCQ_LNM/66.Step09_JC21_LNM_Pruned_Path_Diagram.png) · [Edge estimates](Step09_JCS_JCQ_LNM/38.Step09_JC21_LNM_Pruned_Edges.csv) |
| Figure 3 | Five job crafting profiles | [Profile plot (PDF)](Step12_LPA_and_Auxiliary_Analyses/7.Step12_5_Profiles_Bars.pdf) · [Standardized means](Step12_LPA_and_Auxiliary_Analyses/3.Step12_2_to_7_Profile_Means_Z.csv) |
| Figure 4 | Observed network and node predictability | [Network (PDF)](Step13_Joint_GGM_on_JC_WAMI_UWES/26.Step13_Network_MGM_Predictability.pdf) · [Edge weights](Step13_Joint_GGM_on_JC_WAMI_UWES/20.Step13_EBICglasso_Edges.csv) · [Predictability](Step13_Joint_GGM_on_JC_WAMI_UWES/23.Step13_MGM_Node_Predictability.csv) |
| Figure 5 | Expected influence and bridge expected influence | [Centrality plot (PDF)](Step15_Joint_GGM_Bridge_Nodes/4.Step15_EI_Bridge_EI_Centrality.pdf) · [Node estimates](Step15_Joint_GGM_Bridge_Nodes/3.Step15_EI_and_Bridge_EI.csv) |

The [Quarto guide](../quarto/README.md#22-follow-a-result-into-the-paper) explains how the document build checks these inputs. The Word manuscript retains the approved versions of Figures 3–5. The links above open the corresponding source plots.

## Supplementary results

[Find a table or figure by page](../Supplementary/README.md#find-a-table-or-figure). The [supplementary inventory](../quarto/inventory/components.json) maps all 25 tables and 17 figures to their inputs. For the exploratory bootstrap comparisons, use the following pairs of files.

| Measure | Numerical results | Corresponding plot |
| --- | --- | --- |
| Edge weights | [Table S21 · 55 comparisons](Step14_Joint_GGM_Bootstrap_and_Stability/13.Step14_Edge_Difference_Tests.csv) | [Figure S11 (PDF)](Step14_Joint_GGM_Bootstrap_and_Stability/14.Step14_Edge_Differences.pdf) |
| Expected influence | [Table S22 · 36 comparisons](Step14_Joint_GGM_Bootstrap_and_Stability/10.Step14_EI_Difference_Tests.csv) | [Figure S13 (PDF)](Step14_Joint_GGM_Bootstrap_and_Stability/11.Step14_EI_Differences.pdf) |
| Normalized bridge expected influence | [Table S24 · 36 comparisons](Step15_Joint_GGM_Bridge_Nodes/18.Step15_Bridge_EI_Difference_Tests.csv) | [Figure S17 (PDF)](Step15_Joint_GGM_Bridge_Nodes/19.Step15_Bridge_EI_Difference_Tests.pdf) |

**Reading Table S21.** Subtract the first edge weight from the second. For (ICJD–UWES-3) minus (ISJR–ICJD), the estimated difference was −0.114710 in both runs to six decimal places. Its 95% bootstrap interval excluded zero on EOSC and included zero in the 31 December macOS rerun. The [Step 14 Monte Carlo check](../Reproducibility/MAINTENANCE.md#monte-carlo-uncertainty-in-step-14) examines the precision of the upper endpoint.

## File layout

[LauncheR.R](../LauncheR.R) writes to `Results_Job_Crafting/`. The public `Results/` directory preserves the original filenames for the selected outputs. Step 02 completed, but its files are omitted from the public archive.

**Original outputs.** The [output manifest](OUTPUT_SHA256SUMS.txt) lists 181 files from the [reference snapshot](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results), comprising 115 CSVs, 44 PDFs, 21 PNGs and one package version file. Some plots appear in both formats.

**Additional Step 12 exports.** Four CSVs were exported separately from the saved model results for reporting. They fall outside the 181-file manifest. A standard rerun of Steps 00–15 does not create these four files directly.

| Step 12 export | Where it is used |
| --- | --- |
| [20 · Classification probabilities](Step12_LPA_and_Auxiliary_Analyses/20.Step12_LPA_CP_By_Profile.csv) | Supplementary Table S12 |
| [21 · Pairwise comparisons of work outcomes](Step12_LPA_and_Auxiliary_Analyses/21.Step12_BCH_Pairwise_Comparisons.csv) | Table 4 and Supplementary Table S14 |
| [22 · Pairwise demographic comparisons](Step12_LPA_and_Auxiliary_Analyses/22.Step12_Demographic_Pairwise_Comparisons.csv) | Supplementary Table S17 |
| [23 · BCH means and pointwise confidence intervals](Step12_LPA_and_Auxiliary_Analyses/23.Step12_BCH_Means_and_Pointwise_CI.csv) | Table 4 |

The [reporting revision](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/5a1f520952c53a5db55552707085336528052fa7/Results/Step12_LPA_and_Auxiliary_Analyses) contains these exports. The [Quarto input record](../quarto/inventory/results-lock.json) lists their SHA-256 checksums.

## Execution record

| Record | Reference value |
| --- | --- |
| Run | [`run_20261214_172739_57733`](provenance/run_summary.json) · EOSC EU Node · R 4.6.1 |
| Analysis code | [`1bbc58b`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef) · [Original launcher and script checksums](provenance/CODE_SHA256SUMS.txt) |
| Source data | [Dataset and metadata (Figshare v1)](https://doi.org/10.6084/m9.figshare.25941610.v1) · [Download BaseDatos814.sav](https://ndownloader.figshare.com/files/46740349) · [Import record](Step01_Data_Import_and_Provenance/5.%20Step01_Source_Provenance.csv) · [OSF preregistration](https://osf.io/b4hwr/) |
| Environment | [28 required R packages](Step00_Computational_Environment/3.Step00_Package_Versions.txt) · [22 selected Ubuntu packages](provenance/Step00_Linux_Dependencies.txt) |
| Completion | [16 of 16 steps](provenance/step_status.csv) · 17:27:39–17:38:21 UTC · 642.40 seconds across steps, excluding setup |

We reconstructed the step status and dependency records from execution transcripts and verified them against the SHA-256 digests recorded on the virtual machine. The run summary contains selected fields from the launcher records. The initial package setup ran separately.

## Verification

- **Verify the archive.** Follow the [historical checksum instructions](../Reproducibility/README.md#verify-the-published-files) using [`9ed9518`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1). The code manifest includes the original launcher. The [maintained launcher](../Reproducibility/MAINTENANCE.md#why-the-launcher-checksum-differs) has a different checksum.
- **Compare a new run.** Use the [comparison guide](../Reproducibility/README.md#what-to-look-for) to check sample sizes, model diagnostics, estimates and statistical decisions. The [execution records](provenance/) establish which steps completed.

<details>
<summary>Check the historical snapshot on macOS with shasum</summary>

Extract the [historical ZIP](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/archive/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1.zip). Open a terminal in the extracted folder containing `LauncheR.R` and `Results/`. The following commands check the provenance files, the 17 original R files and the 181 archived outputs. The four later Step 12 exports have separate checksums.

```bash
(
  set -e
  (cd Results && shasum -a 256 -c provenance/SHA256SUMS)
  shasum -a 256 -c Results/provenance/CODE_SHA256SUMS.txt
  (cd Results && shasum -a 256 -c OUTPUT_SHA256SUMS.txt)
  echo "All reference checksums match."
)
```

</details>

This directory excludes individual responses, participant scores, profile assignments, serialized model objects and operational logs. Share only reviewed aggregate results and sanitized records.

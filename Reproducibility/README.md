# Reproducing the job crafting analyses on the EOSC EU Node

**[Open the step-by-step guide (TXT)](EOSC_Reproduction_Guide.txt)** ·
[Browse the reference results](../Results/) ·
[View the preregistration](https://osf.io/b4hwr/)

On 14 December 2026, AxelF ran all 16 analysis steps on an EOSC EU Node
virtual machine. The guide explains how to prepare a fresh Ubuntu VM, run
`LauncheR.R` on the same Figshare input and compare the new estimates with
the published tables. You can also check the archived files without running R.
To save the guide locally, open it and choose **Download raw file**.

## Reference run

| Record | Value |
| --- | --- |
| Analysis code | [`1bbc58bfb360`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef) |
| Published outputs | [`9ed9518de9a7`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results) |
| Input | [Figshare file 46740349](https://ndownloader.figshare.com/files/46740349) · [814 participants, 59 variables](../Results/Step01_Data_Import_and_Provenance/5.%20Step01_Source_Provenance.csv) |
| Virtual machine | 16 vCPUs, 64 GB RAM, 100 GB boot volume |
| Software | Ubuntu 24.04.5 LTS, R 4.6.1, BLAS and LAPACK 3.12.0 |
| Dependencies | [28 required R packages](../Results/Step00_Computational_Environment/3.Step00_Package_Versions.txt) · [22 selected Ubuntu packages](../Results/provenance/Step00_Linux_Dependencies.txt) |
| Execution | [16 of 16 steps completed](../Results/provenance/step_status.csv) · [17:27:39–17:38:21 UTC](../Results/provenance/run_summary.json) |

The reported step durations sum to **642.40 seconds**. R and its packages
were installed before this run. The guide includes the initial inventory of
242 R packages for comparison. Future installations from CRAN may differ.

## Verify the published files

For a quick run with the current launcher, use the
[single-file instructions](../README.md#run-the-analyses-from-one-file).

For **historical checksum verification**, use a clean copy of the
[results commit](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1)
([download ZIP](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/archive/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1.zip)).
The code manifest includes the original `LauncheR.R`. The maintained launcher
on `main` adds automatic retrieval of the same 16 scripts and has a different
checksum. Run this block on Ubuntu from the root of the historical copy.
It checks the execution records, the 17 R files and all 181 files listed in
the [output manifest](../Results/OUTPUT_SHA256SUMS.txt). The last line appears
only if all checks pass.

```bash
(
  set -e
  (cd Results && sha256sum --quiet -c provenance/SHA256SUMS)
  sha256sum --quiet -c Results/provenance/CODE_SHA256SUMS.txt
  (cd Results && sha256sum --quiet -c OUTPUT_SHA256SUMS.txt)
  echo "All reference checksums match."
)
```

## Reproduce the analyses

1. **Prepare the environment.** Follow sections 1–4 of the [guide](EOSC_Reproduction_Guide.txt).
   Keep the archived outputs, package setup and analysis in separate directories.
2. **Run Steps 00–15.** Sections 5–6 cover the input, launcher and output of each
   step. The scripts write to `Results_Job_Crafting/`. The public `Results/`
   folder contains a selection of those files.
3. **Compare the results.** Sections 7–9 check completion, sample sizes,
   model diagnostics and numerical differences. File checksums establish
   archive integrity. A new run requires comparisons of the estimates.

### What to look for

- **Measurement models.** The joint bifactor model M6 converged but failed the
  [Step 08 post-fit check](../Results/Step08_JCS_JCQ_CFA/36.Step08_JC21_M6_Checks.csv).
  [Step 09](../Results/Step09_JCS_JCQ_LNM/4.Step09_JC21_Model_Checks.csv)
  reports a negative residual variance for M6. Retain the diagnostic when
  reviewing model comparisons.
- **Latent profiles.** Compare [fit for one to seven profiles](../Results/Step12_LPA_and_Auxiliary_Analyses/18.Step12_LPA_Fit_Indices.csv)
  and [classification probabilities](../Results/Step12_LPA_and_Auxiliary_Analyses/19.Step12_LPA_APP_By_Profile.csv).
  Match profiles by their score patterns before comparing auxiliary outcomes.
- **Observed network.** [Step 13](../Results/Step13_Joint_GGM_on_JC_WAMI_UWES/1.Step13_Sample_Flow.csv)
  retained 723 participants with complete scores on all nine variables.
  Review [bootstrap diagnostics](../Results/Step14_Joint_GGM_Bootstrap_and_Stability/9.Step14_Bootstrap_Diagnostics.csv)
  and [bridge nodes](../Results/Step15_Joint_GGM_Bridge_Nodes/2.Step15_Bridge_Nodes.csv).

**Keep local files private.** The workflow creates participant-level files,
model objects and logs with machine-specific details. Share only reviewed
aggregate outputs and sanitized records. The public archive omits Step 02
files even though the launcher completed that step.

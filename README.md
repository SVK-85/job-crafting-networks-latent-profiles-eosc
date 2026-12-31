# Psychometric Networks and Latent Profiles of Job Crafting

*A Reproducible Data-to-Publication Workflow Using the European Open Science Cloud EU Node*

**Andrea Svicher and Mirko Duradoni**

[Preprint](https://www.psyarxiv.org/preprint/9xnh9/v1) · [Supplement guide](Supplementary/README.md) · [Supplementary material (PDF)](Supplementary/supplementary.pdf) · [OSF preregistration](https://osf.io/b4hwr/) · [Source data (Figshare)](https://doi.org/10.6084/m9.figshare.25941610.v1)

We reanalyzed survey data from **814 workers in Spain** to examine how job crafting dimensions relate to one another and how meaningful work and work engagement vary across job crafting profiles.

The **AxelF** workflow lets you rerun the analyses from the source data or rebuild the manuscript and supplement from archived results.

| Task | Start here |
| --- | --- |
| Rerun the analyses in R | [LauncheR.R](LauncheR.R) · [Instructions](#run-the-analyses-from-one-file) |
| Inspect the reference results | [Tables, figures and execution records](Results/) |
| Recreate the computing environment | [EOSC EU Node guide](Reproducibility/) |
| Rebuild the manuscript and supplement | [WriteR.R](quarto/WriteR.R) · [Quarto instructions](#generate-the-manuscript-and-supplementary-material) |
| Review changes and verification results | [Maintenance and Reproducibility Record](Reproducibility/MAINTENANCE.md) |

## Run the analyses from one file

You need R, internet access and write access to your home directory and R package library. You can run the analyses without Git or a GitHub account.

The launcher verifies the scripts before Step 00. If your R installation does not provide `tools::sha256sum()`, install `digest` before starting. Step 00 needs permission to create or write to the directory specified by `R_LIBS_USER`.

1. Open [LauncheR.R](LauncheR.R), select **Download raw file** and save it in an empty folder.
2. Open the file in a fresh R session. Select **Source R File** in Positron or **Source** in RStudio.
3. Follow the console output. The launcher retrieves all 16 scripts from the [original analysis commit](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef) and verifies their SHA-256 checksums before running Steps 00–15.

Step 00 installs missing R packages and may require system libraries. Step 01 downloads the dataset from Figshare. Each standalone run creates a new folder under `~/Job_Crafting_EOSC/`. The console prints the path to `Results_Job_Crafting/`. Keep participant-level files and local logs private.

<details>
<summary>Terminal commands and optional checks</summary>

From the folder containing only the launcher, you can check the downloads and R syntax before running any analysis. This command stops before Step 00.

```bash
Rscript --vanilla LauncheR.R --check
```

To run all 16 steps from the terminal, use the following command.

```bash
Rscript --vanilla LauncheR.R
```

By default, the launcher uses the published study scripts. In a complete checkout, it uses matching local scripts. Use `--local` for intentional edits. The `--github` option selects `main` unless you specify a branch, tag or commit with `--ref`.

</details>

## Check your results

The [EOSC EU Node reference run](Results/provenance/run_summary.json) used Ubuntu 24.04.5 LTS and R 4.6.1 on 14 December 2026.

1. **Check execution.** In `logs/run_*/`, confirm that `step_status.csv` lists 16 completed steps and `run_outcome.csv` reports `COMPLETED`.
2. **Compare estimates.** Start with the [Step 12 fit table](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results/Step12_LPA_and_Auxiliary_Analyses/18.Step12_LPA_Fit_Indices.csv). Among seven solutions, the five-profile model had the lowest BIC (28,572.38). Use the [comparison guide](Reproducibility/README.md#what-to-look-for) to check model diagnostics, match profiles and compare networks.

## Generate the manuscript and supplementary material

[WriteR.R](quarto/WriteR.R) uses [versioned reporting inputs](quarto/inventory/results-lock.json). It runs independently of LauncheR.R and does not read your local analysis results.

Download the full repository and follow the [software setup guide](quarto/README.md#4-prepare-the-software). From the repository root, check the software and inputs.

```bash
cd quarto
Rscript --vanilla WriteR.R doctor
```

If the checks pass, run the following command in the same terminal.

```bash
Rscript --vanilla WriteR.R
```

After a successful build, run `Rscript --vanilla WriteR.R check` in the same terminal to verify all four files offline.

The [manuscript](quarto/manuscript.qmd) and [supplement](quarto/supplementary.qmd) are each saved in Word and PDF format in `quarto/_output/`.

## Workflow maintenance and version history

**30 December 2026.** We [updated the launcher](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/commit/a275f7fd27b14a73c0533469b74a53883d81f3fe) so readers could start a rerun with a single download. All 16 analysis scripts remained unchanged. Use the [historical snapshot](Reproducibility/README.md#verify-the-published-files) to verify the original launcher and scripts together.

**31 December 2026.** All 16 steps completed on macOS with R 4.6.2. The two runs retained the same 11 edges in the observed network. In one of 55 exploratory comparisons between edge weights, the 95% bootstrap interval excluded zero on EOSC and included zero on macOS. All 19 comparisons involving at least one of the two strongest edges led to the same conclusions across runs.

In a [follow-up Monte Carlo check](Reproducibility/MAINTENANCE.md#monte-carlo-uncertainty-in-step-14), the uncertainty interval for the macOS upper endpoint included both zero and the EOSC upper endpoint. We therefore interpret this single comparison with caution.

## Citation and license

Please cite the [preprint](https://www.psyarxiv.org/preprint/9xnh9/v1) for the study. If you reuse the code, credit Andrea Svicher and identify the commit you used. The code is available under the [MIT license](LICENSE).

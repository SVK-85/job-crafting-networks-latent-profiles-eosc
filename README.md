# job-crafting-networks-latent-profiles-eosc
R code for Psychometric Networks and Latent Profiles of Job Crafting: A Reproducible Data-to-Publication Workflow Using the European Open Science Cloud EU Node. OSF preregistration: https://osf.io/b4hwr/

## Run the analyses from one file

1. **[Open LauncheR.R](LauncheR.R)** and click **Download raw file**.
2. In a fresh R session, open the downloaded file and click **Source R File**
   in Positron or **Source** in RStudio. Run the entire file.
3. Follow the console output. A standalone run downloads all 16 scripts from
   the [published analysis commit](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef)
   and verifies their SHA-256 checksums before executing Steps 00–15.
   No Git installation, GitHub account or extra flag is needed.

The reference run used R 4.6.1. Use an internet connection and a writable R library.
Step 00 installs missing R packages and may require system libraries.
Step 01 downloads the study data from Figshare. Keep participant-level
outputs private. Each standalone run uses a new folder under
`~/Job_Crafting_EOSC/`. The console prints the path to `Results_Job_Crafting/`.

To check the scripts without running the analyses, open a terminal in the
folder containing the downloaded file and run

```bash
Rscript --vanilla LauncheR.R --check
```

In a complete checkout the launcher uses matching local scripts. To use
edited files, select `--local` or set `JC_EOSC_PROJECT_ROOT` explicitly.
For a verified snapshot of the current GitHub branch, use `--github`.

The [archived results](https://zenodo.org/records/23769396) and their
checksums refer to the original launcher and the same 16 analysis scripts.
The standalone download and syntax checks were tested with R 4.6.2.

[Reproduce the EOSC EU Node analyses](Reproducibility/) with the step-by-step guide and reference checksums.

## Generate the manuscript and supplementary material

Open [the Quarto project](quarto/) and follow the [setup guide](quarto/README.md).
From the repository root, run

```bash
cd quarto
Rscript --vanilla WriteR.R
```

[WriteR.R](quarto/WriteR.R) retrieves the verified results from a fixed Git
commit and produces the manuscript and supplementary material in Word and PDF.
The four files appear in `quarto/_output/`. The project includes the
[manuscript preprint source](quarto/manuscript.qmd) and the
[supplementary source](quarto/supplementary.qmd).

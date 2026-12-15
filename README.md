# job-crafting-networks-latent-profiles-eosc
R code for Psychometric Networks and Latent Profiles of Job Crafting: A Reproducible Data-to-Publication Workflow Using the European Open Science Cloud EU Node. OSF preregistration: https://osf.io/b4hwr/
Run the entire script in LauncheR.R to reproduce the results available at https://zenodo.org/records/23769396.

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

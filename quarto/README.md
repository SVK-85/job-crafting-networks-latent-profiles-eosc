# Rebuilding the job crafting manuscript and supplement

[Project README](../README.md) · [Reference results](../Results/README.md) · [Reproduction guide](../Reproducibility/README.md) · [Maintenance and Reproducibility Record](../Reproducibility/MAINTENANCE.md)

Use [WriteR.R](WriteR.R) v5 to generate the [manuscript](manuscript.qmd) and [supplement](supplementary.qmd) for *Psychometric Networks and Latent Profiles of Job Crafting* by Andrea Svicher and Mirko Duradoni. This part of the AxelF workflow uses Quarto to produce **four files**, an editable Word document and a PDF for each.

**Which results appear in the documents?** WriteR.R uses the archived results of the **14 December 2026** EOSC EU Node run. It does not read local analysis results, refit models or upload files. To rerun the analyses from the source data, follow the [LauncheR.R instructions](../README.md#run-the-analyses-from-one-file).

[Run the project](#1-run-the-project) · [Trace a result](#2-trace-the-data-and-code) · [Verify the documents](#3-verify-the-documents) · [Prepare the software](#4-prepare-the-software)

## 1. Run the project

### 1.1 Open the project in Positron

Download and extract the full repository. [Check the software requirements](#4-prepare-the-software), then open the `quarto/` folder in Positron. You should see `WriteR.R`, `manuscript.qmd`, `supplementary.qmd` and `_quarto.yml`. If your terminal starts at the repository root, run `cd quarto` first.

**Check the inputs online.** In the terminal, run the command below to check the software, download and verify the inputs, and prepare the tables and figures in temporary storage. The check stops before Quarto renders any documents.

```bash
Rscript --vanilla WriteR.R doctor
```

**Build all four files.** Keep edited copies outside `_output/`. After `doctor` reports `PASS`, run the following command in the same terminal. Use WriteR.R for each build because the Quarto **Render** button alone skips input preparation.

```bash
Rscript --vanilla WriteR.R
```

**Verify the saved files offline.** Once the build reports its final `PASS`, run this check. If it passes, open [the four documents](#31-inspect-the-deliverables-and-records) in `_output/`.

```bash
Rscript --vanilla WriteR.R check
```

### 1.2 Choose a command

| Task | Terminal command |
| --- | --- |
| Show help offline | `Rscript --vanilla WriteR.R --help` |
| Build both Word files | `Rscript --vanilla WriteR.R docx` |
| Build both PDFs | `Rscript --vanilla WriteR.R pdf` |
| Build all four files and run the offline check | `Rscript --vanilla tests/positron.R` |

**What gets replaced?** The driver stages documents in temporary storage and withholds them if a content or typesetting check fails. A successful build replaces the selected files and both verification records. After a single-format build, run the full build again before `check`, even if four files are visible.

### 1.3 Run the complete file from R

**Source R File** in Positron and **Source** in RStudio start a full build by default. To inspect inputs first, run this in the R console from `quarto/`.

```r
old <- options("job-crafting-eosc.writer.args" = "doctor")
tryCatch(source("WriteR.R", encoding = "UTF-8"), finally = options(old))
```

After a successful check, run `jc_eosc_writer_main("all")` to build the documents.

## 2. Trace the data and code

### 2.1 Identify the analysis run

The [EOSC run record](../Results/provenance/run_summary.json) identifies `run_20261214_172739_57733` (R 4.6.1). Three Git revisions document different stages of the workflow.

| Revision | What it identifies |
| --- | --- |
| [`1bbc58b`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef) | Analysis scripts for Steps 00–15 |
| [`9ed9518`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/9ed9518de9a75c1dd6152800b1d47fc0a4313bc1/Results) | Reference archive of 181 analysis outputs |
| [`5a1f520`](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/5a1f520952c53a5db55552707085336528052fa7) | The 135 public inputs that WriteR.R retrieves for this build |

The [input manifest](inventory/github.sha256) lists 127 files, including 123 outputs, the Step 15 script, the output manifest and two provenance records. The [results lock](inventory/results-lock.json) adds four Step 12 reporting exports (CSVs 20–23). The [figure manifest](inventory/paper-figures.sha256) adds four manuscript plots. See the [archive layout](../Results/README.md#file-layout) for how the reporting exports relate to the original run.

### 2.2 Follow a result into the paper

**Example · Table 4, meaningful work in Profile 1.** In [Step 12 CSV 23][csv23], select `WAMI_total` and `Profile_number = 1`. The [Table 4 code](R/paper-t4.R) checks the full-precision values before rounding for display.

| BCH estimate | Standard error | Pointwise 95% confidence interval |
| --- | --- | --- |
| 44.94 | 0.77 | [43.43, 46.46] |

The interval describes uncertainty in the Profile 1 mean. The letters beside the means summarize the Holm-adjusted pairwise tests in [CSV 21][csv21]. For WAMI, Profile 1 (coded `A` in CSV 21) differs significantly from each of the other four profiles after adjustment.

[csv23]: https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/5a1f520952c53a5db55552707085336528052fa7/Results/Step12_LPA_and_Auxiliary_Analyses/23.Step12_BCH_Means_and_Pointwise_CI.csv
[csv21]: https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/5a1f520952c53a5db55552707085336528052fa7/Results/Step12_LPA_and_Auxiliary_Analyses/21.Step12_BCH_Pairwise_Comparisons.csv

The [Word builder](R/paper-word.R) fills 227 cells in the [manuscript template](editorial/paper/template.docx) and checks all 334 cells, including labels and blanks. The authors supply the prose, statistics quoted in the text, references and styles. The [PDF source](manuscript.qmd) reads the verified Word manuscript and uses LuaLaTeX for typesetting. Even a PDF-only build prepares that Word file in temporary storage.

<details>
<summary>Checks for Tables 1–4 and Figures 1–5</summary>

[Table 1](R/paper-t1.R) checks six measurement models. [Table 2](R/paper-t2.R) combines Step 10 summaries with Step 11 correlations. [Table 3](R/paper-t3.R) checks model fit and profile classification. The [results index](../Results/README.md#manuscript-tables-and-figures) links each table and figure to its sources.

For Table 4, CSV 23 supplies 10 means, 10 standard errors and 10 pointwise intervals across five profiles and two outcomes (WAMI and UWES-3). The code checks the interval limits, uses Step 10 standard deviations to verify 20 standardized contrasts and reconstructs covariances to check both omnibus Wald statistics in [CSV 14](../Results/Step12_LPA_and_Auxiliary_Analyses/14.Step12_LCPA_BCH_Final_Table.csv). A missing or altered export stops the build.

Figure 1 is an author-supplied screenshot. Figure 2 uses the Step 09 PNG. Figures 3–5 retain their approved Word versions, and the driver verifies the corresponding public PDFs. It also checks the hashes of all 25 Word package parts. The [approval record](editorial/paper/approved.json) documents 12 corrected references to supplementary tables.

</details>

### 2.3 Follow a result into the supplement

The [component inventory](inventory/components.json) maps 25 tables and 17 figures to their inputs. [Locate the tables and figures in the PDF](../Supplementary/README.md#find-a-table-or-figure).
 [Table S21 and Figure S11](../Results/README.md#supplementary-results) report the 55 exploratory edge comparisons from Step 14. They retain the EOSC results. In the macOS rerun, one interval changed from excluding zero to including it. The [Step 14 Monte Carlo check](../Reproducibility/MAINTENANCE.md#monte-carlo-uncertainty-in-step-14) examines uncertainty in that interval’s upper endpoint.

<details>
<summary>How the supplementary tables and figures are assembled</summary>

- [Extraction functions](R/public-extract.R) supply Tables S1–S17. The code checks 27 profile probabilities in [S12](R/s12-extract.R), 20 BCH contrasts in [S14](R/s14-extract.R) and 30 demographic contrasts in [S17](R/s17-extract.R). It checks Holm adjustments within each family of ten comparisons.
- The [network module](R/network-source.R) prepares Tables S18–S25 and reads the Step 15 bootstrap default as text.
- The [figure module](R/figure-source.R) converts each verified plot to a 300 dpi PNG for both formats.
- The [shared renderer](R/frontiers.R) combines results with [table captions](editorial/frontiers/tables.yml), [figure captions](editorial/frontiers/figures.yml), notes and references. Separate functions format the [Word document](R/frontiers-word.R) and [PDF](R/preprint.R).

</details>

## 3. Verify the documents

### 3.1 Inspect the deliverables and records

| Location in `quarto/` | What to inspect |
| --- | --- |
| `_output/manuscript.docx` and `_output/manuscript.pdf` | Four tables and five figures |
| `_output/supplementary.docx` and `_output/supplementary.pdf` | 25 tables, 17 figures and 32 linked references |
| `_verification/build.json` | Software versions, run ID, source revision and file hashes |
| `_verification/SHA256SUMS.txt` | SHA-256 checksums for the saved documents |

The offline `check` compares the saved files with both records, checks the recorded inputs against the lock and inspects the documents. A pass establishes that the files match this build. File hashes can differ across builds. To compare estimates from a fresh analysis, use the [reproduction guide](../Reproducibility/README.md#what-to-look-for).

The supplement checks cover 3,555 cells and 121 paragraphs. In the 45-page PDF, tables occupy pages 1–25, figures 26–42 and references 43–45.

### 3.2 Check the Word package and optional page layout

<details>
<summary>Optional checks for Word and LibreOffice</summary>

After building the Word files, use `Rscript --vanilla tests/word-package.R` to test how the package checks handle missing components. To inspect pagination, choose the command for your installed application.

| Application | Terminal command |
| --- | --- |
| Microsoft Word on macOS | `Rscript --vanilla tests/word-pages.R word` |
| LibreOffice | `Rscript --vanilla tests/word-pages.R libreoffice` |

The test exports temporary copies and checks the last nine manuscript pages and all 45 supplement pages. On macOS with Word, `Rscript --vanilla tests/positron.R --word` combines a full build with the layout check. [Page comparisons](tests/compare.R) require an independent baseline, the same exporter and matching fonts.

</details>

## 4. Prepare the software

Use Git with HTTPS access to GitHub, R with UTF-8 support, the Quarto CLI with Pandoc, LuaLaTeX and Poppler with PNG rendering and `pdf_data` support. The public build requires no local analysis results, private credentials or RDS files. To install missing R packages, run this in the R console.

```r
needed <- c("digest", "jsonlite", "knitr", "processx", "rmarkdown",
            "xml2", "yaml", "zip", "pdftools")
missing <- setdiff(needed, rownames(installed.packages()))
if (length(missing)) {
  install.packages(missing, repos = "https://cloud.r-project.org")
}
```

On Ubuntu, you may need `libpoppler-cpp-dev`, `libxml2-dev`, `fontconfig` and `fonts-urw-base35`. The `doctor` command checks the required TeX files. [Return to the first check](#11-open-the-project-in-positron).

## 5. Generate a release on the EOSC EU Node

Run these commands from `quarto/` on the virtual machine.

```bash
(
  set -e
  Rscript --vanilla tests/positron.R
  Rscript --vanilla tests/word-package.R
  cd _output
  sha256sum --check ../_verification/SHA256SUMS.txt
)
```

Keep the four outputs with their verification records. Confirm that
`source_mode` is `public`, that both `github_files_checked` and
`verified_inputs` equal 135, and that `github_commit` matches the [results lock](inventory/results-lock.json).

## 6. Trace the Table 4 export on the original EOSC VM

The public build retrieves CSV 23 directly from GitHub. The optional
[export script](tools/Prepare_Table4_EOSC.R) documents how the custodian
of the original run obtained CSV 23 from the saved model summaries.
The script checks the completion record, source files and previous
contrasts. It refuses to overwrite an existing export directory.

The approved CSV has SHA-256
`43b4945f68b7224cc62761beab305f99bb1fcb233860ee74787d989226ec6942`.
The [results lock](inventory/results-lock.json) and each build receipt
record this value. The source object and its private receipt stay on
the original machine.

<details>
<summary>Maintainers only · Check an export or prepare a future release</summary>

A maintainer can check a prepared VM export with the optional argument
`--eosc=DIR`. Supply the root of either `AxelF_EOSC_Step12` (20–22) or
`AxelF_EOSC_Table4` (23), including its own public and private directories.
A preview uses only the local files named in that receipt, checks them
against the release lock and identifies them in the build record. Public
releases omit this argument. The separate `pin` command is only for a
project without a lock. It requires the common parent of both export
directories and the reviewed reporting commit in [results-source.yml](results-source.yml).

</details>

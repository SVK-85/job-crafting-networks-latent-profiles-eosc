# AxelF | WriteR.R v5

```text
################################################################################
################.██╗....██╗██████╗.██╗████████╗███████╗██████╗..################
################.██║....██║██╔══██╗██║╚══██╔══╝██╔════╝██╔══██╗.################
################.██║.█╗.██║██████╔╝██║...██║...█████╗..██████╔╝.################
################.██║███╗██║██╔══██╗██║...██║...██╔══╝..██╔══██╗.################
################.╚███╔███╔╝██║..██║██║...██║...███████╗██║..██║.################
################..╚══╝╚══╝.╚═╝..╚═╝╚═╝...╚═╝...╚══════╝╚═╝..╚═╝.################
################################################################################
```

**Psychometric Networks and Latent Profiles of Job Crafting:
A Reproducible Data-to-Publication Workflow Using the European Open Science
Cloud EU Node**

Andrea Svicher and Mirko Duradoni

[WriteR.R](WriteR.R) generates the manuscript first, then the supplementary
material. Each has an editable Word edition and a preprint PDF. All four
outputs use one verified Git revision. LauncheR.R fitted the models on the
EOSC EU Node. WriteR.R does not re-estimate them or upload files.

## 1. Run the project

### 1.1 Open the project in Positron

Open the extracted folder containing `WriteR.R`, `manuscript.qmd`,
`supplementary.qmd` and `_quarto.yml`. Run this in the terminal.

```bash
Rscript --vanilla WriteR.R
```

Open `_output/` after the final PASS. Quarto receives verified inputs
from the driver. Use the driver for every build. The Render button alone
does not prepare these inputs. The project produces no HTML edition.

The writer stages all requested files in a temporary directory. If a
content or typesetting check fails, the release is withheld. A successful
run replaces the selected outputs. Keep edited copies outside `_output/`.

### 1.2 Choose a command

| Command | Action |
| --- | --- |
| `Rscript WriteR.R --help` | Show usage offline. |
| `Rscript WriteR.R doctor` | Check software, inputs, tables and figures. |
| `Rscript WriteR.R` | Build and validate the four documents in order. |
| `Rscript WriteR.R docx` | Generate both Word files. |
| `Rscript WriteR.R pdf` | Generate both preprints. |
| `Rscript WriteR.R check` | Verify a complete build offline. |
| `Rscript tests/positron.R` | Build all four and run the offline check. |

Each build records only its own files. Generate both formats in one run
before distributing a release. A PDF-only run constructs the paper in
temporary storage to give both editions exactly the same source.

### 1.3 Run the complete file from R

Open `WriteR.R` and choose **Source R File** in Positron or **Source** in
RStudio. Section 8 runs the driver. To check inputs without generating
documents, run the following in the R console.

```r
old <- options("job-crafting-eosc.writer.args" = "doctor")
tryCatch(source("WriteR.R", encoding = "UTF-8"), finally = options(old))
```

After sourcing, `jc_eosc_writer_main("all")` runs the full build.
The driver restores the working directory, decimal mark and temporary
directory setting on return.

## 2. Trace the data and code

### 2.1 Identify the analysis run

The public record identifies EOSC EU Node run `run_20261214_172739_57733`.
The [analysis code][analysis] and [results][results] have distinct commit
identifiers. The [results lock](inventory/results-lock.json) selects the
exact revision from which WriteR.R fetches all 135 files.

[analysis]: https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef
[results]: https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/5a1f520952c53a5db55552707085336528052fa7

[The manifest](inventory/github.sha256) lists 127 files, including 123
outputs, the Step 15 script, the output manifest and two provenance records.
The lock adds four Step 12 checksums for CSVs 20 to 23. The
[plot manifest](inventory/paper-figures.sha256) identifies four additional
figure sources for the manuscript. The base commit in `results-source.yml`
identifies the historical 127-file reference.

WriteR.R uses a temporary directory for Git objects, extracted files,
plots and Quarto caches. The public build requires no local results,
private credentials or RDS files. The writer and tests do not publish
anything. The explicit maintainer options `--eosc` and `pin` prepare
future releases. Previews are recorded separately and an existing lock
cannot be replaced by a pin operation.

### 2.2 Follow a result into the paper

[The Word builder](R/paper-word.R) uses the supplied manuscript as an
[editable template](editorial/paper/template.docx). Numeric fields are
marked in the template. The driver fills 227 cells from the verified
results. It checks all 334 cells, including labels and blanks, then verifies
the hashes of all 25 parts in the resulting DOCX. The author-approved prose,
statistics in the narrative, references and styles are editorial content.
The manuscript retains the 12 corrected supplementary table citations
recorded in [the approval record](editorial/paper/approved.json).

- [Table 1](R/paper-t1.R) checks the six Step 08 CFA models.
- [Table 2](R/paper-t2.R) uses Step 10 summaries and Step 11 correlations.
- [Table 3](R/paper-t3.R) checks Step 12 fit and classification indices.
- [Table 4](R/paper-t4.R) reads 10 BCH means, 10 standard errors and
  10 pointwise 95% confidence intervals from [Step 12 CSV 23][csv23].
  The ten rows cover five profiles for each of WAMI and UWES-3.
  The original full-precision values enter the statistical checks.
  Rounding to two decimals takes place only for display. Statistical
  letters reflect the Holm-adjusted contrasts in CSV 21.

[csv23]: https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/blob/5a1f520952c53a5db55552707085336528052fa7/Results/Step12_LPA_and_Auxiliary_Analyses/23.Step12_BCH_Means_and_Pointwise_CI.csv

The Table 4 check verifies the 95% limits as the estimate plus or minus
the normal critical value times its standard error. It checks the raw
mean differences against the 20 standardized contrasts using the Step 10
standard deviations. The mean variances and contrast variances give the
covariances needed to check the two omnibus Wald statistics in CSV 14.
These checks do not replace the SHA-256 test of the original export.
A missing or altered export stops the build. The template supplies no
numeric substitutes for the BCH means, standard errors or intervals.

Figure 1 is the author-supplied workflow screenshot. Figure 2 is the
original Step 09 PNG. Figures 3–5 keep their approved Word renditions.
The driver checks the three corresponding public PDFs by SHA-256.
[The preprint source](manuscript.qmd) reads this same verified Word file,
keeps the original hyperlinks and uses LuaLaTeX to typeset the manuscript.
The four tables and five figures each occupy one page.

### 2.3 Follow a result into the supplement

- [The inventory](inventory/components.json) maps components to inputs.
- [The extraction functions](R/public-extract.R) read the data for S1–S17.
  For example, [S12](R/s12-extract.R) checks 27 profile probabilities.
  [S14](R/s14-extract.R) and [S17](R/s17-extract.R) verify 20 BCH and
  30 demographic contrasts, respectively. Holm corrections are checked
  within each family of ten comparisons.
- The files `editorial/table-s*.yml` supply labels and formatting rules
  for S1–S17. The published titles and notes come from
  [the table captions](editorial/frontiers/tables.yml) and
  [the figure captions](editorial/frontiers/figures.yml).
- [The network module](R/network-source.R) prepares S18–S25. It reads
  the Step 15 bootstrap default as text.
- [The figure module](R/figure-source.R) rasterizes the verified plots
  once at 300 dpi. Both formats use those same PNG images.
- [The shared renderer](R/frontiers.R) combines the cells, captions,
  notes and references. [Word](R/frontiers-word.R) and the
  [preprint](R/preprint.R) use separate formatting functions.

## 3. Verify the documents

### 3.1 Inspect the deliverables and records

| File | Contents |
| --- | --- |
| `_output/manuscript.docx` | Editable Frontiers manuscript |
| `_output/manuscript.pdf` | Manuscript in Latin Modern Roman |
| `_output/supplementary.docx` | Editable Word file in Times New Roman |
| `_output/supplementary.pdf` | Preprint in Latin Modern Roman |
| `_verification/build.json` | Versions, times, commit and digests |
| `_verification/SHA256SUMS.txt` | SHA-256 digests of the saved documents |

The supplement checks cover 25 tables, 3,555 cells, 121 paragraphs, 17 figures and
32 linked references. The 45-page PDF has tables on pages 1–25, figures
on pages 26–42 and references on pages 43–45. Latin Modern Roman and
Latin Modern Math are embedded. Rendering can vary with Poppler and the
available fonts. File hashes are specific to a build.

### 3.2 Check the Word package and optional page layout

The supplement template supplies the footer and note separators. Its package
relationships are checked before the final DOCX is saved. To test how the
checks handle missing parts, run this command after generating Word.

```bash
Rscript --vanilla tests/word-package.R
```

Use `Rscript --vanilla tests/positron.R --word` for a full build and a
native print-layout check on macOS with Microsoft Word. For existing
Word files, choose the command that matches the installed application.
The test exports temporary copies of both documents. It checks the
last nine manuscript pages and the full 45-page supplement.

```bash
Rscript --vanilla tests/word-pages.R word
Rscript --vanilla tests/word-pages.R libreoffice
```

Pagination depends on the layout engine and the installed fonts.
`tests/compare.R` compares the rendered pages with an independently
supplied Word baseline using the same exporter. Pixel comparisons require
matching fonts and rendering software.

## 4. Prepare the software

Use Git with HTTPS access to GitHub, R with UTF-8 support, Quarto CLI
with Pandoc, LuaLaTeX and Poppler with PNG rendering and pdf_data.
The EOSC analysis used R 4.6.1. Install missing R packages in the intended
library using the R console.

```r
needed <- c("digest", "jsonlite", "knitr", "processx", "rmarkdown",
            "xml2", "yaml", "zip", "pdftools")
missing <- setdiff(needed, rownames(installed.packages()))
if (length(missing)) {
  install.packages(missing, repos = "https://cloud.r-project.org")
}
```

Ubuntu installations may require libpoppler-cpp-dev, libxml2-dev,
fontconfig and fonts-urw-base35 for the Helvetica substitute. The
`doctor` command checks the required TeX files. Start with WriteR.R so
that the Quarto source receives the verified temporary inputs.

## 5. Generate a release on the EOSC EU Node

From the directory containing `WriteR.R`, run the following commands.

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
`verified_inputs` equal 135, and that the recorded results commit
matches the lock.


## 6. Trace the Table 4 export on the original EOSC VM

The public build retrieves all four Step 12 exports from GitHub.
No private reporting object or local CSV is required. The optional
[export script](tools/Prepare_Table4_EOSC.R) documents how the custodian
of the original run obtained CSV 23 from the saved model summaries.
The script checks the completion record, source files and previous
contrasts. It refuses to overwrite an existing export directory.

The approved CSV has SHA-256
`43b4945f68b7224cc62761beab305f99bb1fcb233860ee74787d989226ec6942`.
The [results lock](inventory/results-lock.json) and each build receipt
record this value. The source object and its private receipt stay on
the original machine.

A maintainer can check a prepared VM export with the optional argument
`--eosc=DIR`. Supply the root of either `AxelF_EOSC_Step12` (20–22) or
`AxelF_EOSC_Table4` (23), including its own public and private directories.
A preview uses only the local files named in that receipt, checks them
against the release lock and identifies them in the build record. Public
releases omit this argument. The separate `pin` command is only for a
project without a lock. It requires the common parent of both export
directories and the reviewed reporting commit in `results-source.yml`.

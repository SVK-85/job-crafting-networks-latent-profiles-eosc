# Job crafting analyses on the EOSC EU Node

This directory documents the AxelF run `run_20261214_172739_57733` for
*Psychometric Networks and Latent Profiles of Job Crafting*.

[Analysis source at the recorded commit](https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc/tree/1bbc58bfb360a3cdb815aabeb029365cab4ff2ef) · [Preregistration](https://osf.io/b4hwr/)

## Execution record

LauncheR.R ran Steps 00–15 under R 4.6.1 on an EOSC EU Node virtual machine.
The launcher recorded all 16 steps as completed. Step 00 began at 17:27:39 UTC
and Step 15 finished at 17:38:21 UTC. The reported step durations sum to
642.40 seconds. This excludes the earlier installation of R and its packages.
Completion records document execution. Model diagnostics and numerical
reproducibility require separate evaluation.

- [Step status and timings](provenance/step_status.csv)
- [Run summary](provenance/run_summary.json)
- [28 required R packages](Step00_Computational_Environment/3.Step00_Package_Versions.txt)
- [22 selected Ubuntu dependencies recorded during setup](provenance/Step00_Linux_Dependencies.txt)
- [Checksums of the launcher and 16 analysis scripts](provenance/CODE_SHA256SUMS.txt)

The step status and dependency records were reconstructed from the execution
transcripts and matched to the SHA-256 digests reported on the VM. The JSON
summary retains selected fields from the launcher records. The code checksums
refer to the files at the linked source commit. The step status is separate
from the initial environment setup run.

## File layout

The analysis scripts write to `Results_Job_Crafting/` on the virtual machine.
The public directory is named `Results/`. Step folders preserve the output
names used by the scripts. The [execution summary](provenance/run_summary.json)
identifies the run and the source commit separately from the archive commit.

## Verification

From this directory, check the execution records with
`shasum -a 256 -c provenance/SHA256SUMS`. To verify the analysis scripts,
run the following from the root of a checkout containing those scripts.

```sh
shasum -a 256 -c Results/provenance/CODE_SHA256SUMS.txt
```

The public record excludes individual responses, scores, profile assignments,
serialized model objects and operational logs. The original data source is
[Figshare file 46740349](https://ndownloader.figshare.com/files/46740349).

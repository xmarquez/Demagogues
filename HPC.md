# HPC Runbook: Running Work on Rāpoi

Work reaches VUW's Rāpoi cluster from this Windows machine by one of two routes. Both use the same Apptainer
container, built from `renv.lock`.

| Route | Used for | Submit with | Where it runs |
|---|---|---|---|
| **Pipeline** | the `targets` pipeline (`_targets.R`) | `slurm/deploy.ps1` | the scratch clone, `/nfs/scratch/marquexa/Demagogues` |
| **Standalone study** | `v*/`, `penalty/` and the other study folders | that folder's own scripts | its own dated scratch folder |

Searches of the [corpus index](corpus/README.md#searching-it) need neither. `corpus/search.R` sends each one from R as a short
job: 4 CPUs and 10 GB, or 16 CPUs and 24 GB for `find_pages()`. The indexes are on scratch, in the `corpus-*` folders.

All recent work has used the second route: see [Running a standalone study](#running-a-standalone-study) and
[What the runs have used](#what-the-runs-have-used). Most of the rest of this file is about the pipeline.

> **Pipeline status.** The full loop from `deploy.ps1` to local `tar_read()` was verified on 7 July 2026, and a full
> democracy run followed. The container runtime, worker counts and partitions were changed in December 2026 and have
> **not been tested end to end**.
>
> **The pipeline and its smoke test can't run on HathiTrust books for now** (checked 26 December 2026). The code for finding
> books has changed since July, so `targets` would rebuild the stored worksets, including all 32 decades of *democracy*. Both
> sources have failed: HTRC's search returns error 503 and Bookworm error 500. The run now stops there and keeps the stored
> worksets. **Versions of `R/workset_functions.R` from before 26 December replace them with empty ones, so don't deploy those.**
> To run it again, get worksets from the saved lists (`method = "snapshot"`, see [worksets/](worksets/README.md)) or the
> [corpus index](corpus/README.md). Then run the [smoke test](#smoke-test) before the next full build.

The July image is still the one in use. Keep a copy under its own name before pulling a replacement, because the
December studies depend on it.

For the [English worksets and EF 2.0 sync](worksets/README.md), use `./slurm/worksets-status.ps1` from the project
root. Add `-Fetch` for a local checkpoint of the tables. That job is independent of the targets store and shares the
Rāpoi EF cache.

## Pipeline architecture

```
WINDOWS (Dropbox project)                GITHUB                       GHCR
  edit -> commit -> git push  ───────►  Actions: container.yml  ───► ghcr.io/xmarquez/demagogues
        │                                (on renv.lock / docker/ change)      │
        │ .\slurm\deploy.ps1                                                  │ apptainer pull
        ▼                                                                     ▼
RĀPOI login node (ssh, VPN off-campus)                    /nfs/scratch/marquexa/containers/demagogues.sif
  git checkout <sha> in /nfs/scratch/marquexa/Demagogues
  sbatch slurm/launch.sh
        │
        ▼
  COORDINATOR job (partition parallel, 4 CPU/96G)
    apptainer exec demagogues.sif Rscript -e 'targets::tar_make()'
    TARGETS_BACKEND=slurm -> crew controller group (std / bigmem)
        │  sbatch via slurm/shims/* (ssh back to login node)
        ▼
  WORKER jobs (containers; std: parallel 2cpu×6G, bigmem: parallel 2cpu×20G)
    each worker re-execs itself inside demagogues.sif, then runs crew_worker
        │
        ▼
  _targets/ store on scratch ──► make_results_bundle() ──► exports/results_<run>_<ts>.tar.gz
        │
        ▼
WINDOWS: .\slurm\fetch_results.ps1  (scp + tar -x into local _targets/)
```

Key design points:

- **One container everywhere.** The image (rocker/r-ver:4.5.1 + system libs +
  Quarto + full `renv::restore()` into the site library) is built by GitHub
  Actions and pulled onto scratch. Coordinator and workers all run inside it,
  so cluster R-module churn is irrelevant. `RENV_CONFIG_AUTOLOADER_ENABLED=FALSE`
  is baked in so the project `.Rprofile` cannot re-activate renv inside the
  container. **`renv.lock` must be committed** — the Docker build copies it.
- **Worker container re-exec.** `crew.cluster` generates a worker script of
  `#SBATCH` directives + `script_lines` + `Rscript -e '<crew_worker call>'`
  (bare `Rscript`, PATH-resolved). Our `script_lines` (in
  `cluster_resources.R`) define an `Rscript` shell function that switches to the
  project directory and runs `apptainer exec ... /usr/local/bin/Rscript "$@"`.
  The node-local Slurm spool script is unavailable inside the container.
- **Slurm-from-inside-the-container.** The coordinator has no Slurm client;
  `APPTAINERENV_PREPEND_PATH` points at `slurm/shims/`, whose
  `sbatch`/`squeue`/`scancel`/`sacct` are two-line ssh proxies to the login
  node (`openssh-client` is installed in the image; `$HOME/.ssh` is visible
  because Apptainer binds `$HOME`). Requires the intra-cluster key created
  by `setup_raapoi.sh`.
- **Store stays on scratch.** The cluster clone uses the default `_targets/`
  store: `custom.yaml` (which points at the Windows Dropbox path) is gitignored
  and never reaches the cluster, and `launch.sh` does not set `TAR_CONFIG`.
  Only the small headline objects + `meta` come back, as a tar.gz bundle.

## One-time setup (both routes)

1. **VPN** (off-campus only): connect to the VUW VPN.
2. **SSH key to Rāpoi** — run this in **PowerShell**, not bash/WSL
   (`deploy.ps1` uses the *Windows* OpenSSH client, so the Windows key in
   `C:\Users\<you>\.ssh\` is the one that must be authorized on the cluster):
   ```powershell
   ssh-keygen -t ed25519        # if you have no key yet
   type $env:USERPROFILE\.ssh\id_ed25519.pub | ssh marquexa@raapoi.vuw.ac.nz "mkdir -p ~/.ssh && chmod 700 ~/.ssh && cat >> ~/.ssh/authorized_keys && chmod 600 ~/.ssh/authorized_keys"
   ssh -o BatchMode=yes marquexa@raapoi.vuw.ac.nz true    # should return silently
   ```
   The `chmod`s matter: sshd's `StrictModes` silently ignores an
   `authorized_keys` file with loose permissions, leaving you stuck at password
   prompts with no explanation. If you prefer WSL, pipe the **Windows** key
   (WSL has its own separate `~/.ssh`):
   `cat /mnt/c/Users/<you>/.ssh/id_ed25519.pub | ssh marquexa@raapoi.vuw.ac.nz "mkdir -p ~/.ssh && chmod 700 ~/.ssh && cat >> ~/.ssh/authorized_keys && chmod 600 ~/.ssh/authorized_keys"`
   (`deploy.ps1` prints this guidance automatically if its SSH check fails.)
3. **First container build**: push any commit touching `renv.lock`, `docker/**`
   or the workflow to `master` (or run the *Build container image* workflow
   manually from the Actions tab). **Then make the GHCR package public once**:
   github.com → your profile → *Packages* → *demagogues* → *Package settings* →
   *Change visibility* → Public. Until you do, `apptainer pull` on the
   cluster fails with 403/unauthorized.
4. **Cluster-side setup** (on Rāpoi):
   ```bash
   ssh marquexa@raapoi.vuw.ac.nz
   git clone https://github.com/xmarquez/Demagogues.git /nfs/scratch/marquexa/Demagogues  # first time only
   bash /nfs/scratch/marquexa/Demagogues/slurm/setup_raapoi.sh
   ```
   Idempotent: creates scratch dirs, pulls/updates the repo, generates and
   authorizes the intra-cluster ssh key (for the shims), pulls the SIF, and
   chmods the scripts.
5. **Data staging.** If the data already lives on scratch from earlier runs
   (e.g. `/nfs/scratch/marquexa/hathi-ef` and `/nfs/scratch/marquexa/raw-hathifiles`
   from the 2023 campaign), do NOT re-transfer — symlink it into the expected
   layout instead (on Rāpoi):
   ```bash
   rmdir /nfs/scratch/marquexa/corpora/hathi/hathi-ef 2>/dev/null
   rmdir /nfs/scratch/marquexa/corpora/hathi/raw-hathifiles 2>/dev/null
   ln -sfn /nfs/scratch/marquexa/hathi-ef       /nfs/scratch/marquexa/corpora/hathi/hathi-ef
   ln -sfn /nfs/scratch/marquexa/raw-hathifiles /nfs/scratch/marquexa/corpora/hathi/raw-hathifiles
   ls -lh /nfs/scratch/marquexa/corpora/hathi/raw-hathifiles/hathi_full_20230101.txt.gz  # must exist
   ```
   (Symlinks resolve inside the container because `--bind /nfs/scratch` mounts
   the whole tree.) Otherwise rsync from Windows (Git Bash paths shown):
   ```bash
   # Hathi catalog snapshot (one-time)
   rsync -avP "/d/ResearchData/corpora/hathi/raw-hathifiles/" \
     marquexa@raapoi.vuw.ac.nz:/nfs/scratch/marquexa/corpora/hathi/raw-hathifiles/
   # EF cache (incremental; re-run to top up)
   rsync -avP "/d/ResearchData/corpora/hathi/hathi-ef/" \
     marquexa@raapoi.vuw.ac.nz:/nfs/scratch/marquexa/corpora/hathi/hathi-ef/
   ```
   `RESEARCH_DATA_ROOT=/nfs/scratch/marquexa/corpora` is set by `launch.sh`;
   the pipeline resolves the catalog and EF cache under it exactly as it does
   under `D:/ResearchData/corpora` locally. `cache_ef_files()` downloads any
   missing EF volumes itself — compute nodes (incl. the `parallel` partition)
   have outbound network (verified 2026-07-07 on node spj01). The container
   image includes `rsync` (added 2026-07-07 — pull a fresh image), and
   `cache_ef_files()` works around a hathiTools 0.2.0 path-encoding bug for
   htids with dots in the local id (miun/miua Michigan ids): see
   `ef_remote_path()` in `R/fast_dfm_functions.R`.

## Everyday pipeline workflow

```powershell
# 1. edit -> commit -> push
git push origin master

# 2. deploy + submit (from the project root)
.\slurm\deploy.ps1 -Run legitimacy_glmnet_100            # full run
.\slurm\deploy.ps1 -Run full_democracy -Walltime 3-00:00:00

# 3. monitor
ssh marquexa@raapoi.vuw.ac.nz "squeue -u marquexa"
ssh marquexa@raapoi.vuw.ac.nz "tail -f /nfs/scratch/marquexa/Demagogues/logs/coordinator-<jobid>.log"
# crew worker jobs appear as crew-worker-std-* / crew-worker-bigmem-* array jobs

# 4. fetch results when the coordinator finishes
.\slurm\fetch_results.ps1
```

`deploy.ps1` refuses to run with a dirty tree or unpushed commits, checks out
the exact local HEAD sha (detached) in the scratch clone, and submits with
`--export=ALL,TARGET_RUN=...,TARGET_PROFILE=...`.

`fetch_results.ps1` downloads the newest `exports/results_*.tar.gz` and
extracts it into the local project — **this replaces the local
`_targets/meta/meta` with the cluster's metadata** (intended: the cluster run
becomes the source of truth for the bundled targets).

## Smoke test

```powershell
.\slurm\deploy.ps1 -Smoke     # submits slurm/smoke.sh
```

**Not usable at the moment:** this run gets its books from Bookworm (see the pipeline status at the top).

Runs `TARGET_RUN=auth_glmnet_40 TARGET_PROFILE=explore` on the `quicktest`
partition (4 h cap) with a small worker fan-out (4 std / 1 bigmem). Use this
to validate the whole chain (image, shims, worker re-exec, data paths, bundle)
before any multi-day run. Expect workers in `squeue` within a couple of
minutes of the coordinator starting.

## Running a standalone study

Each study's README has its exact steps. The newest, [`penalty/`](penalty/README.md), is the simplest to copy. They share
this pattern:

1. **Define the resources** in a function in `cluster_resources.R` and write them to the study's `resources.tsv`.
   (`penalty/resources.tsv` was written by hand.)
2. **Use a new, dated scratch folder.** Link to earlier studies' folders and only read from them. Shell scripts need LF
   line endings.
3. **Submit one or two tasks as a probe.** Pick the largest decade, and cover every kind of task. Check the log, the
   result and the memory before submitting the rest.
4. **Submit the array** with a concurrency limit (`--array=0-79%40`). Make tasks skip results that already exist, so
   that a failed array can be resubmitted once the earlier job has ended.
5. **Fetch the results** into `exports/`, check the SHA-256 checksum, and publish only aggregate tables to `data/`.
6. **Check efficiency** on the probe and again at the end, with `seff JOB_ID` (or `seff JOB_ID_TASK` for one array task).
   `/home/software/vuwrc/utils/vuw-job-report JOB_ID` gives the same with virtual memory.
   Aim for at least 80% of CPU, and a memory request not far above the peak plus a margin.
7. **Save the accounting** before the job records expire, then summarise it in the study's `accounting.csv`:

   ```bash
   sacct -nP -j JOB_IDS -o JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS,MaxVMSize,Start,End,NodeList
   ```

**Don't change a script on scratch while jobs are using it.** R reads its script as it runs. In the penalty check,
`run.R` was replaced a few seconds after the probes started, and four of them finished their fits and then died with
`unexpected ')'`. Copy the scripts first, then submit.

**Check what `mclapply()` returns.** A worker that fails gives only a warning, and the real error is easy to miss. The
study scripts stop the task if either result is an error.

## What the runs have used

Rāpoi's support team now checks how much of each request is used. In September 2026 they flagged the July jobs for
reserving far more CPU and memory than they needed. The December runs fixed most of the CPU problem. **Memory was still
over-requested**, so three of the largest requests have since been lowered (see below).

| Average per job | July 2026 | December 2026 |
|---|---:|---:|
| CPU time used, of time reserved | 10% | 76% |
| Peak memory, of memory requested | 17% | 9% |
| Peak memory, jobs of two minutes or more | 18% | 14% |

These averages count every job equally, as the support team's do. They come from `sacct`, and won't match the team's
figures exactly because the jobs and definitions differ.

The next table is by run, and weights jobs by the CPU time they reserved. Failed tasks are included. Each study's
`accounting.csv` in `data/` has the breakdown by stage.

| Run | CPU-hours reserved | Efficiency |
|---|---:|---:|
| Pipeline, July 2026: standard workers | 384 | 13% |
| Pipeline, July 2026: large-memory workers | 78 | 43% |
| Pilot | 3.1 | 65% |
| Confirmation | 4.0 | 77% |
| Stability | 3.4 | 79% |
| v2 | 22.7 | 73% |
| v3 | 19.2 | 56% |
| v4 | 28.0 | 85% |
| v5 | 97.6 | 77% |
| v6 | 11.0 | 87% |
| Penalty check | 20.2 | 79% |
| v6 refit | 25.0 | 94% |
| Diversity trial, 1860s | 1.0 | 91% |

**What made the difference**

- **Two single-threaded processes per two-CPU task.** Asking for one CPU still reserves two. Full XGBoost fits rose from
  about 48% in v3, with one process per task, to 88% in v4 with two. Set `OMP_NUM_THREADS`, `OPENBLAS_NUM_THREADS` and
  `MKL_NUM_THREADS` to 1, with the `APPTAINERENV_` versions too.
- **Idle workers were the pipeline's main waste.** In July there were up to 25 standard workers, each waiting five
  minutes for more work before stopping. Of 782 worker jobs, 466 lasted under seven minutes. The limits are now 8 workers
  and one minute, but the effect hasn't been measured.
- **Some nodes are much slower at reading files.** In v5, extraction ran at 27% on `amd07n01`, against about 80% or more
  on most nodes. `amd03n04` managed 22% in v3. Compare nodes in the probe, and use `--exclude` for that run only. Slow
  nodes may be fine later.
- **Preparing matrices is the least efficient stage** (46% in v5, 53% in v4), but it is a small share of the total.
- **Many tasks last under a minute.** Putting several fits in one task would waste less time on starting up.

**Memory requested in these runs, and the largest peak recorded**

| Task | Requested | Peak |
|---|---:|---:|
| Page extraction (v2–v6) | 4–6 GB | 2.5 GB |
| Matrix preparation (v5) | 32 GB | 9.9 GB |
| Two elastic-net or linear fits (v2, v5, v6) | 16–24 GB | 10.1 GB |
| Two XGBoost fits (v4, v5) | 7–12 GB | 5.4 GB |
| Pipeline standard worker | 12 GB | 10.8 GB |
| Pipeline large-memory worker | 80 GB | 24.0 GB |
| Pipeline coordinator | 96 GB | 95.0 GB |

**Lowered on 22 December 2026, not yet tried on the cluster**

| Task | Was | Now | Peak so far |
|---|---:|---:|---:|
| Page extraction (v3–v6 settings) | 5–6 GB | 3 GB | under 1 GB |
| Matrix preparation (v5 settings) | 32 GB | 16 GB | 9.9 GB |
| Pipeline large-memory worker | 80 GB | 40 GB | 24.0 GB |

- **Studies:** test one task from the largest decade first. The `resources.tsv` files already in the study folders still
  hold the December values, as a record of those runs. Running a study's `schedule.R` replaces them with the new ones.
- **Pipeline:** the smoke test is too small to test the 40 GB limit. Follow it with a tuning run
  (`tuning_democracy_1940`) before a full build. If a worker runs out of memory (`OUT_OF_MEMORY` in `sacct`), go back to
  40 GB per CPU for `bigmem` in `cluster_resources.R`.

Slurm samples memory once a minute, so short tasks can peak higher than this, and very short ones record almost
nothing. Leave a margin, and run a probe before lowering a request. The standard worker and the coordinator have no room
to spare.

## Changing resources

All Slurm tuning lives in `cluster_resources.R`:

| Knob | Where | Default |
|---|---|---|
| Worker fan-out (std / bigmem) | env `TARGET_WORKERS_STD` / `TARGET_WORKERS_BIGMEM` | 8 / 4 |
| Partitions, mem/cpu, walltime per controller | `build_slurm_controller_group()` | std: parallel, 2 cpu × 6 GB, 600 min; bigmem: parallel, 2 cpu × 20 GB, 600 min |
| Extra controller (e.g. 10-cpu model fits) | commented `cpu10` block | — |
| Container image path | env `DEMAGOGUES_SIF` | `/nfs/scratch/marquexa/containers/demagogues.sif` |
| Scratch clone | env `DEMAGOGUES_SCRATCH` | `/nfs/scratch/marquexa/Demagogues` |
| Coordinator walltime | `deploy.ps1 -Walltime` (sbatch `--time`) | 2-00:00:00 |

Both controllers now stop idle workers after 60 seconds. The `bigmem` controller asks for 40 GB and runs on `parallel`,
because the `bigmem` partition is meant for jobs of 125 GB or more.

**Keep the coordinator at 96 GB.** In July, Quarto failed with less, because Slurm limited address space to the memory
request and Quarto's V8 engine reserves about 66 GB. That limit seems to be gone: on 22 December 2026 Slurm reported
`VSizeFactor = 0`, and December's extraction jobs ran with more address space than they had
requested. But one July coordinator also reached 95 GB of real memory. Test Quarto and a full run before lowering it. For future failures log `ulimit -a`, `VmPeak`, `VmHWM`, Slurm state and elapsed CPU
alongside the R traceback.

Per-target routing lives in `_targets.R`:
`resources = tar_resources(crew = tar_resources_crew(controller = "bigmem"))`
on the DFM builds; everything else defaults to `"std"`. Targets with
`deployment = "main"` run in the coordinator, so a log showing idle workers can mean the coordinator is busy, not stuck.

**Rāpoi limits, checked 22 December 2026** (`sinfo`, `sacctmgr`, `scontrol show config`):

| Partition | Longest job | Nodes | Per node | Limit per user |
|---|---|---:|---|---|
| `quicktest` (default) | 5 hours | 4 | 256 CPUs, 503 GB | 616 CPUs, 1,232 GB |
| `parallel` | 10 days | 25 | 128+ CPUs, 251+ GB | account limit only |
| `bigmem` | 10 days | 4 | 128 CPUs, 1,007 GB | 308 CPUs, 2,414 GB |
| `longrun` | 30 days | 2 | 256 CPUs, 503 GB | 256 CPUs, 512 GB |
| `gpu` | 1 day | 3 | 256 CPUs, 503 GB | |

The account can hold 1,024 CPUs and 2 TB of memory at once, and submit 2,000 jobs, counting each array task. The studies
have peaked at about 200 CPUs. Jobs that don't ask for memory get 1,000 MB per CPU.

## Troubleshooting

| Symptom | Likely cause | Fix |
|---|---|---|
| `apptainer pull` → 403 / unauthorized | GHCR package still private (first publish defaults to private) | Make the package public in GitHub package settings (one-time) |
| Workers stuck `PD` in squeue | Partition busy or per-user CPU limits | Lower `TARGET_WORKERS_STD`; check `squeue -u marquexa --start`; try off-peak |
| Coordinator log: `sbatch: command not found` or shim auth failure | Intra-cluster ssh key missing / not authorized, or shims not executable | Re-run `slurm/setup_raapoi.sh`; test on a compute node: `ssh raapoi.vuw.ac.nz sbatch --version` |
| R inside container can't find packages / renv activation messages | renv autoloader hijacked `.libPaths()` | Image sets `RENV_CONFIG_AUTOLOADER_ENABLED=FALSE`; make sure you're not overriding it, and the image is current (`slurm/pull_image.sh`) |
| Workers launch then die instantly, `logs/worker-*.err` empty | Worker script not readable from compute node | Worker scripts must be on scratch: check `logs/crew/` exists under `DEMAGOGUES_SCRATCH` (created by launch.sh) |
| `Rscript: command not found` in worker logs | Re-exec into container didn't happen | Check the Apptainer binary path (`DEMAGOGUES_SINGULARITY`; default is `/usr/bin/apptainer`) and `DEMAGOGUES_SIF` in `logs/worker-*.out` |
| `Oilpan: CagedHeap reservation` / `QUARTO_DENO` error | Quarto's V8 engine couldn't reserve about 66 GB of address space, which July's Slurm limits capped at the memory request | Keep the coordinator at `--mem=96G`. See [Changing resources](#changing-resources) |
| `unexpected ')'` or similar at the end of a job that had been working | The script on scratch was replaced while the job was running | Resubmit. Copy scripts before submitting, never during a run |
| `scheduled core N encountered error in user code` | An `mclapply()` worker failed | Look further up the log for the real error, or run that one task alone |
| Job is running but its CPU use is very low | A slow node, or waiting on files or downloads | Compare nodes with `sacct`; use `--exclude` for that run |
| `module: command not found` in any job | Lmod init is unreliable in batch shells | Scripts call Apptainer by absolute path and need no modules |
| EF download failures on workers | hathiTools encoding bug (dotted miun/miua ids) or stale container without `rsync` | `cache_ef_files()` retries with corrected paths (`ef_remote_path()`); ensure the image is current (`slurm/pull_image.sh`). Compute nodes DO have outbound network (verified 2026-07-07) |
| `deploy.ps1` SSH check fails | VPN down / no key | Follow the printed key-setup guidance |
| Container build fails on GitHub rate limits (GitHub-remote pkgs) | Unauthenticated API limit | Workflow already passes `GITHUB_TOKEN` as `GITHUB_PAT` build-arg; re-run the job |

## Still untested

1. The December 2026 pipeline settings: `/usr/bin/apptainer` with `crew` workers, 8 standard and 4 large-memory workers,
   and large-memory jobs on `parallel` with 40 GB. Also the lower memory requests for extraction and preparation.
2. Whether Quarto and the coordinator can run with less than 96 GB.
3. Rendering the paper and appendices inside a pipeline run. They start before their inputs exist, so
   `full_democracy.yml` leaves them out. Render them locally after fetching.
4. LiblineaR 2.50-2 in the shared image. The studies use a separate copy.

The July list of untested items (image pull, worker containers, ssh shims, outbound network, full-size run, round trip)
was settled by the July runs. See the progress log in `IMPROVEMENT_PLAN.md`.

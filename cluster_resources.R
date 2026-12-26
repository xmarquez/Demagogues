# cluster_resources.R
#
# Defines the {crew} controller group used by the targets pipeline. All Slurm
# tuning for VUW's Raapoi cluster lives here so _targets.R stays backend-neutral.
#
# Two backends, selected by the TARGETS_BACKEND environment variable:
#   * "slurm" : crew.cluster::crew_controller_slurm controllers that submit
#               worker jobs to Raapoi. Each worker re-execs itself inside the
#               Singularity container before reaching the R invocation line.
#   * "local" (default, incl. Windows dev): crew_controller_local controllers.
#
# Both backends expose a controller group with controllers named "std" and
# "bigmem", so per-target routing (tar_resources_crew(controller = ...)) and the
# default resource in _targets.R resolve identically in either mode.
#
# See HPC.md for the full architecture and the container re-exec rationale.

# Memory requests for page extraction, v5 matrix preparation and the "bigmem"
# workers were lowered on 22 December 2026 after comparing them with measured
# peaks (see "What the runs have used" in HPC.md). The December studies ran with
# the earlier, higher values. Memory does not affect results.

# --- Environment-driven configuration ---------------------------------------

#' Slurm resources for the six-decade shared-workset pilot.
#' @return Tasks, array concurrency and per-task resource requests.
shared_pilot_resources <- function() {
  data.frame(stage=c("design","extract","pack","fit","cluster","pool","bundle","sensitivity"),
             cpus=2L,limit=c(1,40,6,16,3,1,1,9),gib=c(7,3,10,24,14,16,3,24),
             minutes=c(150,45,75,100,60,60,20,45),partition="parallel")
}

#' Resources for refitting the v6 models with a longer penalty search.
#' @return One row of settings, written to v6/refit_resources.tsv by v6/refit_schedule.R.
shared_refit_resources <- function() {
  data.frame(stage = "refit", partition = "parallel", cpus = 2L, tasks = 45L, limit = 23L, gib = 12L, minutes = 90L)
}

#' Resource settings for the independent shared-books extension.
#' @return Per-stage Slurm limits, exported by shared20/schedule.R.
shared20_resources <- function() {
  data.frame(stage = c("pilot", "design", "extract", "pack", "fit"),
             cpus = 2L, limit = c(20L, 1L, 36L, 7L, 32L),
             gib = c(12L, 7L, 3L, 10L, 14L), minutes = c(60L, 180L, 50L, 75L, 110L),
             partition = "parallel")
}

#' Resources for the diversity and clustering study. One evidence job covers a decade.
#' @return Settings per stage, written to diversity/resources.tsv by diversity/schedule.R.
diversity_resources <- function() {
  data.frame(stage = c("evidence", "background"), partition = "parallel", cpus = c(4L, 2L), gib = c(20L, 10L),
             minutes = c(120L, 20L))
}

#' Resources for the breadth study (breadth/). Each stage is one job for all decades.
#' @return Settings per stage, copied to breadth/resources.tsv.
breadth_resources <- function() {
  data.frame(stage = c("select", "extract", "run"), partition = "parallel", cpus = c(8L, 32L, 20L), gib = c(20L, 40L, 60L), minutes = c(15L, 60L, 90L))
}

#' Resources for fitting authority, authoritarian and authoritarianism.
#' @return Settings per stage, copied to authority/fit_resources.tsv. `limit` is paired tasks at once.
authority_reader_resources <- function() {
  data.frame(stage = c("extract", "pack", "prepare", "linear", "tree", "linear-family", "tree-family"), cpus = 2L,
             limit = c(48, 24, 10, 16, 24, 16, 24), gib = c(5, 4, 20, 12, 9, 12, 9), minutes = c(60, 60, 60, 60, 90, 60, 90))
}

#' Resources for refitting democracy, liberty and freedom with their related words hidden.
#' @return Settings per stage, copied to families/resources.tsv. `limit` is paired tasks at once.
family_reader_resources <- function() {
  data.frame(stage = c("linear", "tree"), cpus = 2L, limit = c(20, 48), gib = c(12, 8), minutes = c(60, 90))
}

#' Resources for one search of the corpus index (corpus/search.R).
#' @return Settings for each kind of search.
corpus_search_resources <- function() {
  data.frame(stage = c("books", "history", "pages"), partition = "parallel", cpus = c(4L, 4L, 16L), gib = c(10L, 10L, 24L),
             minutes = c(10L, 10L, 30L))
}

#' Resource requests for the independent liberty and freedom worksets.
#' @return Stage-specific paired task limits, memory and wall time.
concept_reader_resources <- function() {
  data.frame(stage=c("collect","design","extract","pack","prepare","linear","tree","archive"),
             partition="parallel", cpus=2L, limit=c(1,1,44,24,12,20,56,1),
             gib=c(5,6,3,6,16,16,12,2), minutes=c(240,180,35,45,50,50,75,15),
             # Optional for a measured slow node on this run, never a global exclusion.
             exclude=Sys.getenv("CONCEPT_EXCLUDE","none"))
}

#' Resources for four readers and the paired context comparisons on Rāpoi.
#'
#' @return Per-stage settings consumed by v4/schedule.R.
democracy_v4_resources <- function() {
  data.frame(stage = c("prepare", "linear", "tree", "extract", "pack", "conditional", "masked"),
             partition = "parallel", cpus = 2L,
             tasks = c(32, 80, 80, 96, 33, 30, 30),
             limit = c(16, 15, 48, 32, 18, 12, 12),
             gib = c(20, 10, 7, 3, 6, 23, 21),
             minutes = c(40, 40, 40, 45, 40, 40, 40))
}

#' Resource envelope for the isolated democracy_v2 Slurm arrays.
#'
#' @param concurrent Number of simultaneous paired extraction tasks.
#' @return Named resource settings used by v2/schedule.R.
democracy_v2_resources <- function(concurrent = as.integer(Sys.getenv("V2_CONCURRENT", "28"))) {
  stopifnot(length(concurrent) == 1L, is.finite(concurrent), concurrent >= 1L)
  list(partition = "parallel", cpus = 2L, concurrent = concurrent,
       extract_gib = 4L, matrix_gib = 4L, fit_gib = 16L, benchmark_gib = 24L,
       minutes = 35L)
}

#' Resources for the standalone classifier and context feasibility studies.
#'
#' @return Per-stage array sizes, allocation limits and concurrency caps.
democracy_v3_resources <- function() {
  data.frame(stage = c("fresh", "matrix", "prepare", "census", "screenX", "screenS", "linear", "trees"),
             partition = "parallel", cpus = 2L,
             tasks = c(6, 3, 6, 72, 30, 30, 30, 6),
             limit = c(6, 3, 6, 24, 16, 16, 16, 6),
             gib = c(5, 4, 22, 3, 5, 5, 12, 8),
             minutes = c(15, 10, 15, 30, 45, 45, 45, 120))
}

#' Resources for the longer penalty search and its repeat of the confirmation study.
#'
#' @return Per-stage settings written to penalty/ by penalty/schedule.R.
penalty_resources <- function() {
  data.frame(stage = c("democracy", "tuning", "concepts", "control", "context", "masked", "fit", "transfer"),
             partition = "parallel", cpus = 2L,
             tasks = c(80, 15, 160, 17, 30, 30, 13, 13),
             limit = c(40, 15, 40, 17, 30, 30, 13, 13),
             gib = c(10, 10, 10, 20, 16, 16, 16, 8),
             minutes = c(30, 30, 20, 40, 30, 30, 30, 30))
}

# Absolute path to the Singularity image on the cluster (pulled from GHCR by
# slurm/setup_raapoi.sh). Resolved once here, at coordinator startup, and baked
# literally into the worker script (see slurm_script_lines): the sbatch call is
# proxied over ssh by slurm/shims/sbatch, so we cannot rely on Slurm propagating
# the coordinator's environment to the worker jobs.
demagogues_sif <- Sys.getenv(
  "DEMAGOGUES_SIF",
  "/nfs/scratch/marquexa/containers/demagogues.sif"
)

# Scratch clone of the repo on the cluster; also holds crew worker scripts/logs.
demagogues_scratch <- Sys.getenv(
  "DEMAGOGUES_SCRATCH",
  "/nfs/scratch/marquexa/Demagogues"
)

# Worker fan-out per controller (override via env for smoke tests).
workers_std <- suppressWarnings(as.integer(Sys.getenv("TARGET_WORKERS_STD", "8")))
workers_bigmem <- suppressWarnings(as.integer(Sys.getenv("TARGET_WORKERS_BIGMEM", "4")))
if (is.na(workers_std) || workers_std < 1L) workers_std <- 8L
if (is.na(workers_bigmem) || workers_bigmem < 1L) workers_bigmem <- 4L

# crew worker .sh scripts and Slurm logs MUST live on shared storage: the
# coordinator (inside the container) writes the script, and the compute node
# running the worker job must be able to read it. tempdir() inside the container
# is node-local and invisible to compute nodes, so we point at scratch.
demagogues_crew_dir <- file.path(demagogues_scratch, "logs", "crew")

# --- Worker-side container re-exec ------------------------------------------
#
# crew.cluster's generated worker script is:
#
#     #!/bin/sh
#     #SBATCH --job-name=...
#     ... #SBATCH directives ...
#     <script_lines>              <-- injected here
#     Rscript -e '<crew_worker call>'
#
# Use the system Apptainer binary directly in non-interactive batch shells.
demagogues_singularity <- Sys.getenv(
  "DEMAGOGUES_SINGULARITY",
  "/usr/bin/apptainer"
)

# A shell function named Rscript shadows PATH lookup in crew's generated
# worker script, so its final `Rscript -e '<crew_worker call>'` line execs
# straight into the container. Do NOT re-exec "$0" instead: under sbatch, $0
# is Slurm's spooled script copy on node-local /var/lib/slurm, which does not
# exist inside the container (observed failure on the first shakedown).
# The `cd` matters: the sbatch shim submits over ssh from $HOME, so Slurm
# starts the worker there, but targets' store paths (_targets/objects/...)
# are relative to the project root.
slurm_script_lines <- c(
  "export OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 OMP_NUM_THREADS=1 XGBOOST_NTHREAD=2",
  # Workers do not inherit the coordinator's environment (submission goes
  # through the ssh shims), so pipeline env vars are baked in literally here.
  paste0(
    "export RESEARCH_DATA_ROOT=",
    shQuote(Sys.getenv("RESEARCH_DATA_ROOT", "/nfs/scratch/marquexa/corpora"))
  ),
  paste0(
    "Rscript() { cd ",
    shQuote(demagogues_scratch),
    " && exec ",
    shQuote(demagogues_singularity),
    " exec --bind /nfs/scratch ",
    shQuote(demagogues_sif),
    ' /usr/local/bin/Rscript "$@"; }'
  )
)

# --- Slurm controller group -------------------------------------------------

build_slurm_controller_group <- function() {
  if (!requireNamespace("crew.cluster", quietly = TRUE)) {
    stop("TARGETS_BACKEND=slurm requires the crew.cluster package.", call. = FALSE)
  }

  slurm_options <- function(partition, memory_gb_per_cpu, cpus, minutes) {
    crew.cluster::crew_options_slurm(
      partition = partition,
      memory_gigabytes_per_cpu = memory_gb_per_cpu,
      cpus_per_task = cpus,
      time_minutes = minutes,
      script_lines = slurm_script_lines,
      script_directory = demagogues_crew_dir,
      log_output = file.path(demagogues_scratch, "logs", "worker-%A_%a.out"),
      log_error = file.path(demagogues_scratch, "logs", "worker-%A_%a.err")
    )
  }

  crew::crew_controller_group(
    crew.cluster::crew_controller_slurm(
      name = "std",
      workers = workers_std,
      seconds_idle = 60,
      # Declare a launch lost (and relaunch) after 30 min without the worker
      # dialing in; the default grace is so long that a failed sbatch (e.g.
      # the exec-bit incident) stalls the pipeline for hours.
      seconds_launch = 1800,
      options_cluster = slurm_options(
        partition = "parallel",
        memory_gb_per_cpu = 6,
        cpus = 2,
        minutes = 600
      )
    ),
    crew.cluster::crew_controller_slurm(
      name = "bigmem",
      workers = workers_bigmem,
      seconds_idle = 60,
      # Declare a launch lost (and relaunch) after 30 min without the worker
      # dialing in; the default grace is so long that a failed sbatch (e.g.
      # the exec-bit incident) stalls the pipeline for hours.
      seconds_launch = 1800,
      options_cluster = slurm_options(
        # 40 GB in total. The July peak was 24 GB. If workers run out of memory,
        # go back to 40 per CPU. Rāpoi reserves the bigmem partition for >=125 GiB.
        partition = "parallel",
        memory_gb_per_cpu = 20,
        cpus = 2,
        minutes = 600
      )
    )
    # Example third controller for CPU-parallel model fits (blas/xgboost). Add
    # `controller = "cpu10"` to the relevant targets to use it.
    # ,
    # crew.cluster::crew_controller_slurm(
    #   name = "cpu10",
    #   workers = 10,
    #   seconds_idle = 300,
    #   options_cluster = slurm_options(
    #     partition = "parallel",
    #     memory_gb_per_cpu = 1,
    #     cpus = 10,
    #     minutes = 540
    #   )
    # )
  )
}

# --- Local controller group (default / Windows dev) -------------------------

build_local_controller_group <- function() {
  local_workers <- suppressWarnings(as.integer(Sys.getenv("TARGET_WORKERS", "6")))
  if (is.na(local_workers) || local_workers < 1L) local_workers <- 6L

  crew::crew_controller_group(
    crew::crew_controller_local(
      name = "std",
      workers = local_workers,
      seconds_idle = 120,
      crashes_max = 10
    ),
    crew::crew_controller_local(
      name = "bigmem",
      workers = max(1L, min(2L, local_workers)),
      seconds_idle = 120,
      crashes_max = 10
    )
  )
}

#' Build the pipeline's crew controller group.
#'
#' Returns a `crew_controller_group` with controllers named "std" and "bigmem".
#' The Slurm backend is used when `TARGETS_BACKEND=slurm`; otherwise a local
#' group is returned. Constructing the Slurm controllers only happens on the
#' slurm branch, so validation on Windows (backend unset) never touches
#' crew.cluster.
#'
#' @return A `crew_controller_group` object.
#' @keywords internal
build_demagogues_controller <- function() {
  if (identical(Sys.getenv("TARGETS_BACKEND", "local"), "slurm")) {
    build_slurm_controller_group()
  } else {
    build_local_controller_group()
  }
}

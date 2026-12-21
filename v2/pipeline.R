library(targets)
suppressPackageStartupMessages({
  library(Matrix)
  library(quanteda)
  library(glmnet)
})
source("R/pilot_validation.R",local=TRUE)
source("R/dfm_functions.R",local=TRUE)
source("R/coefficient_stability.R",local=TRUE)
source("pilot/read.R",local=TRUE)
source("v2/model.R",local=TRUE)
source("v2/fit.R",local=TRUE)
source("v2/control.R",local=TRUE)
run_path <- "config/runs/democracy_v2.yml"
boundaries <- yaml::read_yaml(run_path)$v2$years
decades <- seq(boundaries[1],boundaries[2],10L)
v2_nodes <- lapply(decades,function(y){
  input <- paste0("v2_files_",y)
  list(tar_target_raw(input,bquote(v2_files(.(y),v2_cfg)),format="file"),
       tar_target_raw(paste0("v2_period_",y),
                      bquote(v2_period(.(y),.(as.name(input)),v2_cfg,
                              as.integer(Sys.getenv("SLURM_CPUS_PER_TASK","1")))),
                      format="file",garbage_collection=TRUE),
       if (y>=1850 && !y %in% yaml::read_yaml(run_path)$v2$anchors)
         tar_target_raw(paste0("v2_control_",y),
                        bquote(v2_control(.(y),.(as.name(input)),v2_cfg,
                               as.integer(Sys.getenv("SLURM_CPUS_PER_TASK","1")))),
                        format="file",garbage_collection=TRUE))
})
list(
  tar_target(v2_settings,run_path,format="file"),
  tar_target(v2_cfg,yaml::read_yaml(v2_settings)$v2),
  v2_nodes
)

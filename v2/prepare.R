# Freeze the design under a separate targets store before any extraction.
library(targets)
source("v2/design.R")
source("R/pilot_validation.R")
base <- "exports/v2-20261220"
list(
  tar_target(v2_settings_file,"config/runs/democracy_v2.yml",format="file"),
  tar_target(v2_archive,{
    p <- list.files("exports/confirm-20261220/archive","^workset_meta_",full.names=TRUE)
    stopifnot(length(p)==1)
    c(p,file.path("exports/stability-20261220",c("draw.tsv","members.tsv")))
  },format="file"),
  tar_target(v2_frozen_design,{
    cfg <- yaml::read_yaml(v2_settings_file)$v2
    d <- v2_design(readRDS(v2_archive[1]),
                   read.delim(v2_archive[2],colClasses="character"),
                   read.delim(v2_archive[3],colClasses="character"),cfg)
    v2_write(d,file.path(base,"design"))
  },format="file")
)

# Each array element owns exactly one targets store. No concurrent writers.
library(targets)
tar_config_set(store=here::here("_targets"),config="custom.yaml")
args <- commandArgs(TRUE)
stopifnot(Sys.getenv("TARGET_RUN")=="democracy_v2",args[1] %in% c("run","control"))
name <- paste0(if(args[1]=="run") "v2_period_" else "v2_control_",as.integer(args[2]))
manifest <- tar_manifest(fields=name,callr_function=NULL)
stopifnot(name %in% manifest$name)
tar_make(names=tidyselect::all_of(name),store=file.path("stores",name),callr_function=NULL)

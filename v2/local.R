# Rscript v2/local.R prepare | publish
library(targets)
tar_config_set(store=here::here("_targets"),config="custom.yaml")
stage <- match.arg(commandArgs(TRUE)[1],c("prepare","publish"))
script <- paste0("v2/",stage,".R")
store <- file.path("exports/v2-20261220",if(stage=="prepare") "store-design" else "store-report")
manifest <- tar_manifest(script=script,fields=name,callr_function=NULL)
print(manifest)
tar_make(script=script,store=store,callr_function=NULL)

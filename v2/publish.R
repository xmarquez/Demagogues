# Local reporting store. All required files must be present.
library(targets)
source("R/coefficient_stability.R")
source("v2/analysis.R")
source("v2/view.R")
source("v2/plot.R")
base <- "exports/v2-20261220"
archive <- "data/stability_20261220"
out <- "data/v2_20261220"
list(
  tar_target(v2_config,"config/runs/democracy_v2.yml",format="file"),
  tar_target(v2_tables,{
    settings <- yaml::read_yaml(v2_config)$v2
    years <- seq(settings$years[1],settings$years[2],10)
    file.path(base,"design",c("plan.csv",sprintf("members-%d.tsv",years),sprintf("draw-%d.tsv",years)))
  },format="file"),
  tar_target(v2_runs,file.path(base,"results",sprintf("period-%d.rds",seq(1700,2010,10))),format="file"),
  tar_target(v2_controls,{
    anchors <- yaml::read_yaml(v2_config)$v2$anchors
    file.path(base,"results",sprintf("control-%d.rds",setdiff(seq(1850,2010,10),anchors)))
  },format="file"),
  tar_target(v2_validation,file.path(archive,c("fits.csv","pairs.csv")),format="file"),
  tar_target(v2_summaries,v2_analyse(v2_runs,v2_controls,dirname(v2_tables[1]),
                                     dirname(v2_validation[1]),out),format="file"),
  tar_target(v2_template,"v2/explorer.html",format="file"),
  tar_target(v2_figure,v2_plot(dirname(v2_summaries[1])),format="file"),
  tar_target(v2_explorer,v2_view(dirname(v2_summaries[1]),v2_template),format="file")
)

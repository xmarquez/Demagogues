# Usage: Rscript pilot/accounting.R exports/pilot-20261220
# sacct -nP -j JOB_IDS -o JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS,MaxVMSize,ReqMem
suppressPackageStartupMessages(library(dplyr))
root <- commandArgs(TRUE)[1]
paths <- list.files(file.path(root,"results"), "^accounting(-followup)?[.]txt$", full.names = TRUE)
stopifnot(length(paths) > 0)
account <- bind_rows(lapply(paths, read.delim, sep = "|", header = FALSE,
                      col.names = c("id","name","state","seconds","cpus","cpu","rss","vm","request"),
                      colClasses = "character"))
duration <- function(x) {
  parts <- strsplit(x, "-", fixed = TRUE)[[1]]
  days <- if (length(parts) == 2) as.numeric(parts[1]) else 0
  hms <- rev(as.numeric(strsplit(tail(parts, 1), ":", fixed = TRUE)[[1]]))
  days * 86400 + sum(hms * 60^(seq_along(hms) - 1))
}
gib <- function(s) {
  units <- c(K = 2^-20, M = 2^-10, G = 1, T = 1024)
  as.numeric(sub("[KMGT]$", "", s)) * unname(units[substring(s, nchar(s))])
}
jobs <- account |> filter(!grepl("[.]", id)) |>
  mutate(allocated = as.numeric(seconds) * as.numeric(cpus),
         used = vapply(cpu, duration, numeric(1)),
         batch = match(paste0(id,".batch"), account$id),
         rss_gib = gib(account$rss[batch]), vm_gib = gib(account$vm[batch]))
stopifnot(all(jobs$state %in% c("COMPLETED","FAILED")), !anyDuplicated(jobs$id))
by_stage <- jobs |> group_by(name,state) |>
  summarise(jobs = n(), allocated_h = sum(allocated)/3600, used_h = sum(used)/3600,
            efficiency = used_h / na_if(allocated_h, 0), max_rss_gib = max(rss_gib, na.rm = TRUE),
            max_vm_gib = max(vm_gib, na.rm = TRUE), .groups = "drop")
print(by_stage)
print(summarise(jobs, all = sum(used)/sum(allocated), allocated_h = sum(allocated)/3600))
dir.create(file.path(root, "summary"), showWarnings = FALSE)
write.csv(by_stage, file.path(root, "summary", "accounting.csv"), row.names = FALSE)

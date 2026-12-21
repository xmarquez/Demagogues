# Run from the repository root. Only the aggregate table is required.
folder <- commandArgs(TRUE)[1]
if (is.na(folder)) folder <- "data/pilot_20261220"
x <- read.csv(file.path(folder, "transfer.csv"))
periods <- sort(unique(x$to))
stopifnot(length(periods) == 5, nrow(x) == 25, !anyDuplicated(x[c("from","to")]))
own <- subset(x, from == to)
x$relative <- x$ap / own$ap[match(x$to, own$to)]
# Compare down columns. Use the same scale for every test period.
dark <- "#122D38"
ink <- "#425E69"
ramp <- colorRampPalette(c("#F4F5EB", "#AADAD0", "#449992", "#064954"))(101)
fill <- function(r) ramp[1 + round(pmin(r, 1) * 100)]
png(file.path(folder, "transfer.png"), width = 1500, height = 1130, res = 160, pointsize = 11)
par(mar = rep(0,4), bg = "white", col = dark, family = "sans")
plot.new()
plot.window(xlim = c(0, 100), ylim = c(0, 100), xaxs = "i", yaxs = "i")
label <- function(x, y, txt, ...) text(x, y, txt, adj = c(0,.5), ...)
label(5,94,"How far does the vocabulary of democracy travel?", font = 2, cex = 1.62)
label(5,88,"Read down each column to compare models on the same 100 unseen volumes.", col = ink, cex = 1.06)
label(5,81,"TRAINED IN", font = 2, cex = .88, col = ink)
label(21,81,"TESTED IN", font = 2, cex = .88, col = ink)
cx <- 28.3 + 14.8 * (0:4)
cy <- 68 - 9.4 * (0:4)
text(cx, 75.7, paste0(periods,"s"), font = 2)
text(5, cy, paste0(periods,"s"), font = 2, adj = c(0,.5))
u <- cx[match(x$to, periods)]
v <- cy[match(x$from, periods)]
rect(u-7.25, v-4.51, u+7.25, v+4.51, col = fill(x$relative), border = NA)
text(u, v, sprintf("%.3f", x$ap), col = ifelse(x$relative > .71, "white", dark),
     font = ifelse(x$from == x$to, 2, 1), cex = 1.15)
label(5,21.5,"Average precision", font = 2)
label(29,21.5,"Darker shading means more of the same-decade score retained.", col = ink, cex = .94)
label(5,15.5,"Same-decade scores are bold. Shading stops at 100%. Higher scores are better.", col = ink, cex = .95)
segments(5,11.8,95,11.8, col = "#C4D5D7")
label(5,8,"HathiTrust Extracted Features 2.0    /    Democracy workset    /    December 2026 pilot", col = ink, cex = .92)
label(5,4,"PPMI elastic net, first draw of 1,000 training volumes per decade. The word democracy was removed.", col = ink, cex = .88)
invisible(dev.off())

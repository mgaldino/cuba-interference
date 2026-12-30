# Reruns the whole project: Rscript run_all.R
t0 <- Sys.time(); run <- function(f) { cat(format(Sys.time(), "%H:%M:%S"), f, "\n"); log <- file.path("output/diagnostics", sub("\\.R$", ".log", basename(f)))
  s <- system2("Rscript", shQuote(f), stdout = log, stderr = log); if (s != 0) stop(f, " failed; see ", log) }
dir.create("output/diagnostics", recursive = TRUE, showWarnings = FALSE)
par <- function(fs, g = run) { r <- parallel::mclapply(fs, function(f) { g(f); TRUE }, mc.cores = min(3, length(fs))); bad <- !vapply(r, isTRUE, TRUE); if (any(bad)) stop("Failed: ", paste(fs[bad], collapse = ", ")) }
for (f in c("R/01_download.R", "R/02_replication.R", "R/03_exposure.R", "R/04_spillover_estimation.R")) run(f)
par(c("R/05_sharp_bounds.R", "R/08_alternative_scm.R", "R/09_trade_analysis.R"))
par(c("R/06_breakdown_analysis.R", "R/07_historical_calibration.R"))
run("R/10_figures.R")
testthat::test_dir("tests", reporter = "summary", stop_on_failure = TRUE)
rmarkdown::render("paper/report.Rmd", output_format = "bookdown::pdf_document2", quiet = TRUE)
rmarkdown::render("paper/report.Rmd", output_format = "bookdown::html_document2", quiet = TRUE)
par(Filter(file.exists, file.path("paper", c("memo_executivo.Rmd", "comment.Rmd"))), function(d) rmarkdown::render(d, quiet = TRUE))
writeLines(capture.output(sessionInfo()), "output/diagnostics/sessionInfo.txt")
cat("Done in", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "seconds\n")

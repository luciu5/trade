# Run from the trade repository root with Rscript --vanilla doc/benchmark.R.
# The checkout and installed packages are left untouched.
revisions <- c(before = "dcddcb7d4b740049338e72f264f27306c07851d2",
               after  = "03eae0e3ef66b27daebb61e0de09bc15e76e8901")
Sys.setenv(OPENBLAS_NUM_THREADS = 1, OMP_NUM_THREADS = 1)
work <- tempfile("trade-benchmark-")
library_dir <- file.path(work, "lib")
dir.create(library_dir, recursive = TRUE)

# Read committed sources, including when a sibling checkout has local changes.
snapshot <- function(repo, sha) {
  dest <- file.path(work, sha)
  archive <- paste0(dest, ".tar")
  status <- system2("git", c("-C", shQuote(repo), "archive", "--format=tar",
                             shQuote(paste0("--output=", archive)), sha))
  if (status != 0L) stop("Cannot archive ", sha, " from ", repo)
  dir.create(dest)
  utils::untar(archive, exdir = dest)
  if (!file.exists(file.path(dest, "DESCRIPTION"))) stop("Incomplete snapshot ", sha)
  dest
}

sources <- vapply(revisions, function(sha) snapshot(".", sha), character(1))
pins <- jsonlite::read_json(file.path(sources[["after"]], "ci", "release-dependencies.json"))
for (pkg in c("antitrust", "coordination")) {
  sha <- pins[[pkg]]
  stopifnot(grepl("^[0-9a-f]{40}$", sha))
  src <- snapshot(file.path("..", pkg), sha)
  status <- system2(file.path(R.home("bin"), "R"),
                    c("CMD", "INSTALL", "-l", shQuote(library_dir), shQuote(src)))
  if (status != 0L) stop("Installation failed for ", pkg, " at ", sha)
  cat(pkg, as.character(packageVersion(pkg, lib.loc = library_dir)), sha, "\n")
}
cat(R.version.string, R.version$platform, "\n")
cat("pkgload", as.character(packageVersion("pkgload")), "\n")
print(revisions)

# Each revision runs in a fresh R session to isolate S4 registrations.
worker <- function(source, library_dir, measure) {
  for (pkg in c("antitrust", "coordination")) {
    stopifnot(normalizePath(dirname(find.package(pkg))) == normalizePath(library_dir))
  }
  pkgload::load_all(source, quiet = TRUE)
  b <- antitrust::beer
  logit <- function() with(b, calibrate("logit", "bertrand", prices = prices,
    quantities = 100 * shares, margins = margins, owner = ownerPre))
  moncom <- function() with(b, calibrate("ces", "moncom", prices = prices,
    quantities = 100 * shares, margins = margins))
  fit <- logit()
  scenario <- function() simulate(fit, tariffPost = c(0, 0, 0, 0, .2, .2))

  # P = 10 - .25 Q and MC_i = q_i / k_i give a known untaxed equilibrium.
  k <- seq(.42, .58, length.out = 20)
  weights <- 1 / (.25 + 1 / k)
  q <- 10 * weights / (1 + .25 * sum(weights))
  p <- 10 - .25 * sum(q)
  model <- cournot_tariff(p, as.matrix(q), as.matrix(1 - q / k / p),
                          owner = diag(length(q)),
                          tariffPost = as.matrix(rep(c(.1, 0), 10)))
  solve_cournot <- function() calcQuantities(model, FALSE)
  if (!measure) {
    post <- scenario()
    ces <- moncom()@model
    return(list(logit_alpha = fit@model@slopes$alpha, baseline = calcPrices(fit),
                scenario_prices = post@pricePost, scenario_output = calcQuantities(post, FALSE),
                ces_gamma = ces@slopes$gamma, ces_prices = ces@pricePre,
                cournot_prices = model@pricePost, cournot_output = solve_cournot()))
  }

  jobs <- list(logit = logit, read = function() calcPrices(fit), scenario = scenario,
               moncom = moncom, cournot = solve_cournot)
  time_job <- function(fn) {
    for (i in seq_len(3)) invisible(fn())
    times <- replicate(7, system.time(for (i in seq_len(15)) invisible(fn()))[
      c("user.self", "sys.self", "elapsed")])
    c(elapsed_ms = median(times["elapsed", ]),
      cpu_ms = median(times["user.self", ] + times["sys.self", ])) * 1000 / 15
  }
  t(vapply(jobs, time_job, numeric(2)))
}

run <- function(path, measure) {
  callr::r(worker, list(path, library_dir, measure), libpath = c(library_dir, .libPaths()),
           show = TRUE)
}
values <- lapply(sources, run, measure = FALSE)
for (field in names(values$before)) {
  a <- values$before[[field]]
  b <- values$after[[field]]
  # Allow for rounded legacy cost coefficients and numerical CES calibration.
  tolerance <- if (field %in% c("cournot_output", "cournot_prices", "ces_gamma")) 5e-6 else 1e-8
  if (!is.numeric(a) || !is.numeric(b) || !length(a) || length(a) != length(b) ||
      !identical(dim(a), dim(b)) || any(!is.finite(c(a, b))) ||
      max(abs(a - b)) > tolerance) {
    stop("Benchmark results disagree for ", field)
  }
  cat(field, "maximum absolute difference", max(abs(a - b)), "\n")
}
timings <- lapply(sources, run, measure = TRUE)
print(timings, digits = 4)

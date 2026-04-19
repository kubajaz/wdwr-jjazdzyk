
proj_root <- function() {
  wd <- getwd()
  bn <- basename(wd)
  if (bn == "skrypty") {
    return(normalizePath(file.path(wd, ".."), winslash = "/", mustWork = TRUE))
  }
  if (bn %in% c("zad1", "zad2")) {
    return(normalizePath(file.path(wd, ".."), winslash = "/", mustWork = TRUE))
  }
  if (dir.exists(file.path(wd, "dane"))) {
    return(normalizePath(wd, winslash = "/", mustWork = TRUE))
  }
  normalizePath(wd, winslash = "/", mustWork = TRUE)
}

ROOT <- proj_root()
dane_dir <- file.path(ROOT, "dane")
dir.create(dane_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(ROOT, "zad1", "wyniki"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(ROOT, "zad2", "wyniki"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(ROOT, "wizualizacje"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(ROOT, "dokumenty"), recursive = TRUE, showWarnings = FALSE)

if (!requireNamespace("mvtnorm", quietly = TRUE)) {
  user_lib <- Sys.getenv("R_LIBS_USER")
  if (!nzchar(user_lib)) {
    user_lib <- file.path(Sys.getenv("HOME"), "R", "library")
  }
  dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
  install.packages(
    "mvtnorm",
    lib = user_lib,
    repos = "https://cloud.r-project.org",
    quiet = TRUE
  )
  .libPaths(c(user_lib, .libPaths()))
}
library(mvtnorm)

mu <- c(55, 40, 50, 35, 45, 30)

Sigma <- matrix(
  c(
    1, 1, 0, 2, -1, -1,
    1, 16, -6, -6, -2, 12,
    0, -6, 4, 2, -2, -5,
    2, -6, 2, 25, 0, -17,
    -1, -2, -2, 0, 9, -5,
    -1, 12, -5, -17, -5, 36
  ),
  nrow = 6,
  ncol = 6,
  byrow = TRUE
)

nu <- 4L
lower <- 20
upper <- 60
n_scen <- 100L
d <- 6L

draw_batch <- function(n) {
  rmvt(n, sigma = Sigma, df = nu, delta = mu, type = "shifted")
}

in_box <- function(mat) {
  ok <- mat >= lower & mat <= upper
  if (!is.matrix(mat)) {
    return(all(ok))
  }
  rowSums(ok) == ncol(mat)
}

set.seed(123)

scenarios <- matrix(numeric(0), nrow = 0, ncol = d)
batch_mult <- 50L

while (nrow(scenarios) < n_scen) {
  n_draw <- max((n_scen - nrow(scenarios)) * batch_mult, 200L)
  batch <- draw_batch(n_draw)
  if (!is.matrix(batch)) {
    batch <- matrix(batch, nrow = 1)
  }
  good <- batch[in_box(batch), , drop = FALSE]
  if (nrow(good) > 0) {
    scenarios <- rbind(scenarios, good)
  }
}

scenarios <- scenarios[seq_len(n_scen), , drop = FALSE]

E_costs <- colMeans(scenarios)
names(E_costs) <- c("A1", "A2", "A3", "B1", "B2", "B3")

writeLines(
  format(unname(E_costs), digits = 12, scientific = FALSE),
  file.path(dane_dir, "E_costs.txt")
)

con <- file(file.path(dane_dir, "scenarios.dat"), "w")
cat("param S_cost :", paste(1:d, collapse = " "), ":=\n", file = con, sep = "")
for (i in seq_len(n_scen)) {
  cat(" ", i, paste(sprintf(" %.10g", scenarios[i, ]), collapse = ""), "\n", sep = "", file = con)
}
cat(";\n", file = con)
close(con)

writeLines(
  format(as.vector(t(scenarios)), digits = 12, scientific = FALSE),
  file.path(dane_dir, "S_cost_flat.txt")
)

cat("Katalog projektu:", ROOT, "\n")
cat("\nŚrednie empiryczne koszty (E_costs), zł/szt. — A1, A2, A3, B1, B2, B3:\n")
print(E_costs, digits = 10)
cat("\nZapisano w dane/: E_costs.txt, scenarios.dat, S_cost_flat.txt\n")

#!/usr/bin/env Rscript
# Wizualizacja marginałów rozkładu t-Studenta użytego w projekcie WDWR.
# Uruchom z katalogu głównego: Rscript skrypty/plot_t_student.R

proj_root <- function() {
  wd <- getwd()
  bn <- basename(wd)
  if (bn %in% c("skrypty", "zad1", "zad2")) {
    return(normalizePath(file.path(wd, ".."), winslash = "/", mustWork = TRUE))
  }
  if (dir.exists(file.path(wd, "dane"))) {
    return(normalizePath(wd, winslash = "/", mustWork = TRUE))
  }
  normalizePath(wd, winslash = "/", mustWork = TRUE)
}

ROOT <- proj_root()
dane_dir <- file.path(ROOT, "dane")
viz_dir <- file.path(ROOT, "wizualizacje")
dir.create(viz_dir, recursive = TRUE, showWarnings = FALSE)

if (!requireNamespace("mvtnorm", quietly = TRUE)) {
  stop("Brak pakietu mvtnorm. Uruchom najpierw: Rscript skrypty/data_prep.R")
}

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
  nrow = 6, byrow = TRUE
)
nu <- 4
lower <- 20
upper <- 60
labels <- c("A1", "A2", "A3", "B1", "B2", "B3")

scen_path <- file.path(dane_dir, "S_cost_flat.txt")
vals <- scan(scen_path, quiet = TRUE)
if (length(vals) %% 6 != 0) {
  stop("S_cost_flat.txt ma niepoprawny format.")
}
X <- matrix(vals, ncol = 6, byrow = TRUE)

out_path <- file.path(viz_dir, "t_student_marginals.png")
png(out_path, width = 1200, height = 800, res = 120)
par(mfrow = c(2, 3), mar = c(4, 4, 2.2, 1), oma = c(0.5, 0.5, 4.5, 0.5))

for (j in 1:6) {
  xj <- X[, j]
  h <- hist(
    xj,
    breaks = 12,
    freq = FALSE,
    col = "#cfe8ff",
    border = "white",
    main = paste0(labels[j], " (n=", length(xj), ")"),
    xlab = "Koszt [zł/szt.]",
    xlim = c(min(lower, min(xj) - 1), max(upper, max(xj) + 1))
  )

  # Marginał niezawężonego t-Studenta: mu_j + s_j * t_nu
  s_j <- sqrt(Sigma[j, j])
  xx <- seq(h$breaks[1], h$breaks[length(h$breaks)], length.out = 300)
  yy <- dt((xx - mu[j]) / s_j, df = nu) / s_j
  lines(xx, yy, col = "#d62728", lwd = 2)
  abline(v = c(lower, upper), lty = 2, col = "gray40")
}

mtext(
  "Marginały scenariuszy vs teoretyczny t-Student (czerwona linia: rozkład niezawężony)",
  side = 3, outer = TRUE, line = 1.8, cex = 1.1
)
mtext(
  "Uwaga: histogramy pochodzą z próby uciętej do [20, 60], więc krańce są „obcięte”.",
  side = 1, outer = TRUE, line = -0.2, cex = 0.9
)
dev.off()

cat("Zapisano wykres:", out_path, "\n")

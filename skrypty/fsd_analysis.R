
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
z2_dir <- file.path(ROOT, "zad2", "wyniki")
viz_dir <- file.path(ROOT, "wizualizacje")
dir.create(viz_dir, recursive = TRUE, showWarnings = FALSE)

demand <- c(A = 1100L, B = 1200L)
warehouse_fee <- 2500
excess_unit <- 10
excess_threshold <- 300L

read_plan <- function(path) {
  d <- read.csv(path, stringsAsFactors = FALSE, strip.white = TRUE)
  if (!all(c("p", "t", "x") %in% names(d))) {
    stop("Oczekiwane kolumny p, t, x w pliku: ", path)
  }
  x <- matrix(0, nrow = 2, ncol = 3,
              dimnames = list(c("A", "B"), c("1", "2", "3")))
  for (i in seq_len(nrow(d))) {
    pr <- as.character(d$p[i])
    ti <- as.character(d$t[i])
    if (!pr %in% rownames(x) || !ti %in% colnames(x)) {
      stop("Nieznany produkt lub miesiąc w ", path, ": ", pr, ", ", ti)
    }
    x[pr, ti] <- as.numeric(d$x[i])
  }
  x
}

inventory_path <- function(x) {
  s <- matrix(0, nrow = 2, ncol = 4,
              dimnames = list(c("A", "B"), c("0", "1", "2", "3")))
  for (pi in 1:2) {
    p <- rownames(s)[pi]
    for (t in 1:3) {
      ship <- if (t == 3L) demand[p] else 0L
      s[pi, t + 1] <- s[pi, t] + x[pi, t] - ship
    }
  }
  s
}

warehouse_cost <- function(x) {
  s <- inventory_path(x)
  tot <- 0
  for (pi in 1:2) {
    for (col in 2:3) {
      st <- s[pi, col]
      if (st > 0) {
        exc <- max(0, st - excess_threshold)
        tot <- tot + warehouse_fee + excess_unit * exc
      }
    }
  }
  tot
}

production_cost_scenario <- function(x, scen_row) {
  sum(x[1, ] * scen_row[1:3]) + sum(x[2, ] * scen_row[4:6])
}

total_costs_by_scenarios <- function(x, scen_mat) {
  wh <- warehouse_cost(x)
  n <- nrow(scen_mat)
  v <- numeric(n)
  for (i in seq_len(n)) {
    v[i] <- production_cost_scenario(x, scen_mat[i, ]) + wh
  }
  v
}

read_scenarios_flat <- function(path) {
  txt <- readLines(path, warn = FALSE)
  txt <- trimws(txt)
  txt <- txt[nzchar(txt)]
  vals <- as.numeric(txt)
  if (length(vals) %% 6L != 0L) {
    stop("S_cost_flat.txt: liczba liczb musi być podzielna przez 6")
  }
  matrix(vals, ncol = 6, byrow = TRUE)
}

cdf_at_grid <- function(costs, grid) {
  vapply(grid, function(c) mean(costs <= c), numeric(1))
}

fsd_A_dominates_B <- function(costs_a, costs_b, tol = 1e-9) {
  grid <- sort(unique(c(
    0,
    costs_a, costs_b,
    max(c(costs_a, costs_b), na.rm = TRUE) * 1.0001
  )))
  Fa <- cdf_at_grid(costs_a, grid)
  Fb <- cdf_at_grid(costs_b, grid)
  min(Fa - Fb) >= -tol
}

ecdf_crosses <- function(costs_a, costs_b, tol = 1e-9) {
  grid <- sort(unique(c(costs_a, costs_b)))
  if (length(grid) < 2L) {
    return(FALSE)
  }
  d <- cdf_at_grid(costs_a, grid) - cdf_at_grid(costs_b, grid)
  (max(d) > tol) && (min(d) < -tol)
}

scen <- read_scenarios_flat(file.path(dane_dir, "S_cost_flat.txt"))
if (nrow(scen) != 100L) {
  warning("Oczekiwano 100 scenariuszy; nrow = ", nrow(scen))
}

x1 <- read_plan(file.path(z2_dir, "prod_S1.txt"))
x2 <- read_plan(file.path(z2_dir, "prod_S2.txt"))
x3 <- read_plan(file.path(z2_dir, "prod_S3.txt"))
x4 <- read_plan(file.path(z2_dir, "prod_S4.txt"))

c1 <- total_costs_by_scenarios(x1, scen)
c2 <- total_costs_by_scenarios(x2, scen)
c3 <- total_costs_by_scenarios(x3, scen)
c4 <- total_costs_by_scenarios(x4, scen)

plot_path <- file.path(viz_dir, "fsd_ecdf_4.png")
png(plot_path, width = 900, height = 600, res = 120)
on.exit(grDevices::dev.off(), add = TRUE)
xr <- range(c(c1, c2, c3, c4))
plot(stats::ecdf(c1), col = "#d62728", lwd = 2, main = "Dystrybuanty empiryczne kosztu całkowitego (FSD)",
     xlab = "Koszt całkowity c (zł)", ylab = expression(F(c)),
     xlim = xr, ylim = c(0, 1))
lines(stats::ecdf(c4), col = "#9467bd", lwd = 2)
lines(stats::ecdf(c2), col = "#2ca02c", lwd = 2)
lines(stats::ecdf(c3), col = "#1f77b4", lwd = 2)
legend("bottomright",
       legend = c("S1 — iter. 1", "S4 — iter. 2", "S2 — iter. 10", "S3 — iter. 20"),
       col = c("#d62728", "#9467bd", "#2ca02c", "#1f77b4"), lwd = 2, bty = "n")
grid(col = "gray90", lty = 1)

cat("\n========== FSD (F_A(c) >= F_B(c) dla wszystkich c => A dominuje B) ==========\n")
pairs <- list(
  list(a = "S1", b = "S4", ca = c1, cb = c4),
  list(a = "S1", b = "S2", ca = c1, cb = c2),
  list(a = "S1", b = "S3", ca = c1, cb = c3),
  list(a = "S4", b = "S2", ca = c4, cb = c2),
  list(a = "S4", b = "S3", ca = c4, cb = c3),
  list(a = "S2", b = "S3", ca = c2, cb = c3)
)
for (k in seq_along(pairs)) {
  namea <- pairs[[k]]$a
  nameb <- pairs[[k]]$b
  ca <- pairs[[k]]$ca
  cb <- pairs[[k]]$cb
  d_ab <- fsd_A_dominates_B(ca, cb)
  d_ba <- fsd_A_dominates_B(cb, ca)
  cat(sprintf(
    "Para %s vs %s:\n  %s dominuje %s: %s\n  %s dominuje %s: %s\n",
    namea, nameb,
    namea, nameb, ifelse(d_ab, "TAK", "NIE"),
    nameb, namea, ifelse(d_ba, "TAK", "NIE")
  ))
}

cross_12 <- ecdf_crosses(c1, c2)
cross_13 <- ecdf_crosses(c1, c3)
cross_14 <- ecdf_crosses(c1, c4)
cross_42 <- ecdf_crosses(c4, c2)
cross_43 <- ecdf_crosses(c4, c3)
cross_23 <- ecdf_crosses(c2, c3)

cat("\n========== Przecięcia dystrybuant (F_A(c) - F_B(c) zmienia znak na siatce próbek) ==========\n")
cat(sprintf("S1 vs S4 — przecięcie: %s\n", ifelse(cross_14, "TAK", "NIE")))
cat(sprintf("S1 vs S2 — przecięcie: %s\n", ifelse(cross_12, "TAK", "NIE")))
cat(sprintf("S1 vs S3 — przecięcie: %s\n", ifelse(cross_13, "TAK", "NIE")))
cat(sprintf("S4 vs S2 — przecięcie: %s\n", ifelse(cross_42, "TAK", "NIE")))
cat(sprintf("S4 vs S3 — przecięcie: %s\n", ifelse(cross_43, "TAK", "NIE")))
cat(sprintf("S2 vs S3 — przecięcie: %s\n", ifelse(cross_23, "TAK", "NIE")))

cat("\n========== Komentarz (do raportu) ==========\n")
cat("Interpretacja F(c): im wyżej dystrybuanta przy danym c, tym większe P(koszt <= c),
czyli więcej masy prawdopodobieństwa przy niższych kosztach (dla kosztu 'lepsze = niżej').\n\n")

any_cross <- cross_14 || cross_12 || cross_13 || cross_42 || cross_43 || cross_23
if (!any_cross) {
  cat("Dla wybranych trzech punktów (iter. 1, 10, 20) krzywe ECDF nie przecinają się
parami: zachodzi łańcuch dominacji FSD (S1 nad S2 nad S3). Oznacza to, że koszt
S1 jest w każdym scenariuszu nie większy niż S2 i S3 (ten sam składnik magazynowy +
tańsza lub równa produkcja scenariuszowa), więc dystrybuanta S1 leży powyżej pozostałych
w całym zakresie c.\n\n")
  cat("Uwaga ogólna: na całym froncie Pareto inne pary punktów mogą dawać przecięcia ECDF
i brak relacji FSD — wtedy nie ma jednej strategii stochastycznie lepszej dla wszystkich
decydentów; wielokryterialność (koszt vs ryzyko) pozostaje uzasadniona.\n\n")
} else {
  cat("Przynajmniej jedna para ma przecięcie dystrybuant: żadna strategia nie dominuje
drugiej w sensie FSD we wszystkich parach (lub dominacja jest jednostronna). To typowa
sytuacja dla rozwiązań efektywnych — poprawa rozkładu kosztu w jednym przedziale c
idzie w parze z gorszym w innym, więc nie ma jednoznacznej dominacji stochastycznej 1. rzędu.\n\n")
}

cat("Zapisano wykres:", plot_path, "\n")

# Aufruf aus dem Repo-Verzeichnis: Rscript tests/test_sonderschaeden.R   (nur base R; mit sicr zusätzlich die Beispieldaten)
source("R/sonderschaeden.R")
same <- function(a, b, tol = 1e-8) stopifnot(isTRUE(all.equal(a, b, tolerance = tol, check.attributes = FALSE)))

# Satz 1: Randfälle und direkte Minimierung
same(limit_factor(0.3), 1 / 0.7)
same(limit_factor(0.3, gamma = 0.5), (1 / 0.7)^2)
stopifnot(limit_factor(0.3, gamma = 0) == Inf, limit_factor(0.3, eta = 0.4) == 1)
for (rho in c(.1, .3, .6)) for (eta in c(0, .5, .95) * max_eta(rho)) {
   x <- limit_factor(rho, eta); same((x - 1)^2 + eta^2, rho^2 * x^2)       # beide Fehler gleich groß
}

# Satz 2: bei Pareto mit alpha = 2 ist die Grenze L * (1 + rho) / (1 - rho); sie minimiert den Gesamtfehler
r <- (1 - (seq_len(2e5) - .5) / 2e5)^(-1 / 2)
for (rho in c(.2, .3, .5)) same(fixpoint_limit(r, rho), (1 + rho) / (1 - rho), 1e-3)
loss <- function(u, rho) { i <- r <= u; sum((r[i] - mean(r[i]))^2) + rho^2 * sum(r[!i]^2) }
u <- seq(1.1, 4, .01)
same(u[which.min(sapply(u, loss, rho = .3))], 1.3 / .7, 0.01)
stopifnot(fixpoint_limit(c(1, 1.1, 1.2), .3) == Inf)

# p-Werte: Pareto-Test hält sein Niveau auch bei kleinem Pool, Rangtest kommt nicht unter 1 / (n + 1)
set.seed(1)
p <- replicate(20000, special_p_values(exp(rexp(1, 2)), exp(rexp(8, 2)), 1))
stopifnot(abs(mean(p["pareto", ] < .05) - .05) < .006, min(p["rank", ]) >= 1 / 9)

# Markov-Kette von Hand: Klassen 0 und 1, Tail ab Jahr 3 bis 4 (Faktoren 1 und 1/2)
rows <- data.frame(Dev_year_since_large = c(2, 2, 3), Entry_reserve_class = 1, Exit_reserve_class = c(1, 0, 1),
                   Ind_cl_payment_cal = c(10, 30, 8))
same(top_class_value(rows, rep(1, 3), 2, 3, 4)[2:4, 1], c(20 + .5 * 12, 12, 4))
same(top_class_value(rows, cbind(1, c(1, 0, 1)), 2, 3, 4)[2, ], c(26, 22))

if (requireNamespace("sicr", quietly = TRUE)) {
   source("analyse/daten.R")
   rows <- .pool_rows(ecd, years, eot)
   v <- top_class_value(rows, rep(1, nrow(rows)), 6, sot, eot, 0.03)
   # Best Estimates aus aktuar3, sicr(exact = TRUE): Claim#3258 (Jahr 8) und Claim#1474 (Jahr 27)
   same(v[c(8, 27), 1] * indices_xmpl$Transition_factor[indices_xmpl$Calendar_year == last], c(1192201.7, 527871.2), 1e-6)
   set.seed(5); a <- runif(1); set.seed(5)
   f <- find_special_claims(ecd, first, last, years, sot, eot, n_boot = 100)
   stopifnot(runif(1) == a)                                              # Zufallszustand bleibt erhalten
   stopifnot(all(vignette_ids %in% f$Claim_id[f$Reason == "size"]), nrow(f) == 19,
             all(f$Weight >= 0 & f$Weight <= 1))
} else cat("sicr fehlt: Beispieldaten nicht geprüft\n")
cat("Alle Tests bestanden\n")

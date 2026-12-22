# Vergleich der Verfahren bei bekannter Wahrheit (Abschnitt 6 des Papers). Aufruf: Rscript analyse/simulation.R
# Reserven: Pareto(alpha) ab L = 1, bei 20 gekappt. Best Estimate g(R) = R^gamma.
# Pool: n Schäden mit Zahlung g(R) * Lognormal(Mittel 1, CV 0,8). Einzeleinschätzung: g(R) * bias * Lognormal(1, CV rho).
source("R/sonderschaeden.R")
rlnorm1 <- function(n, cv) { s <- sqrt(log(1 + cv^2)); exp(rnorm(n, -s^2 / 2, s)) }
rpar <- function(n, a, cap = 20) (1 - runif(n) * (1 - cap^-a))^(-1 / a)
N <- 20                                   # aktuelle Schäden je Portfolio

one <- function(n, alpha, gamma, rho, bias, rho_used) {
   rp <- rpar(n, alpha); y <- rp^gamma * rlnorm1(n, 0.8)
   r <- rpar(N, alpha); g <- r^gamma; s <- g * bias * rlnorm1(N, rho)
   v <- mean(y); m <- mean(rp)
   eta <- sd(y) / sqrt(n) / v
   q <- quantile(log(rp), c(.25, .75), names = FALSE)
   p <- (1 + log(r) / sum(log(rp)))^(-n)
   u2 <- fixpoint_limit(rp, rho_used)
   err_pool <- (r / m - 1)^2 + eta^2; z <- err_pool / (err_pool + (rho_used * r / m)^2)
   pick <- list(kein = rep(FALSE, N), alle = rep(TRUE, N),
                maximum = r > max(rp),
                tukey = log(r) > q[2] + 1.5 * (q[2] - q[1]),
                pareto = p < 0.05,
                satz1 = r > m * limit_factor(rho_used, eta),
                orakel = abs(g - v) > abs(s - g))
   est <- lapply(pick, function(i) ifelse(i, s, v))
   est$satz2 <- ifelse(r >= u2, s, mean(y[rp < u2]))
   pick$satz2 <- r >= u2
   est$satz3 <- z * s + (1 - z) * v
   pick$satz3 <- rep(NA, N)                  # mischt alle N Schäden, braucht also N Einzeleinschätzungen
   # Varianten von Satz 1 bei unverändertem Pool
   est$satz1_mischung <- ifelse(pick$satz1, z * s + (1 - z) * v, v)   # nur die Schäden über der Grenze mischen
   est$satz1_abzug <- ifelse(pick$satz1, s, v * r / m)                # übrige proportional zur Reserve (Abzug, Abschnitt 7)
   est$beidseitig <- ifelse(z > .5, s, v)                             # auch kleine Schäden einzeln, wenn der Pool schlechter ist
   pick$satz1_mischung <- pick$satz1_abzug <- pick$satz1; pick$beidseitig <- z > .5
   # Abzug mit der wahren Elastizität gamma (in der Praxis nur geschätzt) und alle Schäden proportional, ganz ohne Sonderschäden
   est$satz1_abzug_gamma <- ifelse(pick$satz1, s, v * r^gamma / mean(rp^gamma)); pick$satz1_abzug_gamma <- pick$satz1
   est$alle_proportional <- v * r / m; pick$alle_proportional <- rep(FALSE, N)
   k <- names(est)
   c(sapply(k, function(i) mean((est[[i]] - g)^2)),          # Fehler je Schaden
     sapply(k, function(i) sum(est[[i]] - g)^2),             # Fehler des Portfolios
     sapply(k, function(i) sum(est[[i]] - g)),               # Verzerrung
     sapply(k, function(i) mean(pick[[i]])), sum(g), v)
}
scen <- data.frame(
   name  = c("Basis", "kleiner Pool", "großer Pool", "schwerer Tail", "leichter Tail", "gamma 0,5", "gamma 0",
             "Einschätzung unsicher", "Einschätzung +30 %", "rho falsch (0,3 statt 0,6)"),
   n     = c(40, 10, 200, 40, 40, 40, 40, 40, 40, 40),
   alpha = c(2, 2, 2, 1.3, 3, 2, 2, 2, 2, 2),
   gamma = c(1, 1, 1, 1, 1, .5, 0, 1, 1, 1),
   rho   = c(.3, .3, .3, .3, .3, .3, .3, .6, .3, .6),
   bias  = c(1, 1, 1, 1, 1, 1, 1, 1, 1.3, 1),
   used  = c(.3, .3, .3, .3, .3, .3, .3, .6, .3, .3))
sims <- 4000
res <- parallel::mclapply(seq_len(nrow(scen)), function(i) {
   set.seed(100 + i); a <- scen[i, ]
   x <- replicate(sims, one(a$n, a$alpha, a$gamma, a$rho, a$bias, a$used))
   k <- (nrow(x) - 2) / 4; nm <- rownames(x)[1:k]; mu <- rowMeans(x)
   g <- mu[4 * k + 1]
   # Fehler in Prozent des mittleren Best Estimates je Schaden bzw. des Portfolios
   data.frame(scenario = a$name, method = nm,
              claim = 100 * sqrt(mu[1:k]) / (g / N), portfolio = 100 * sqrt(mu[k + 1:k]) / g,
              bias = 100 * mu[2 * k + 1:k] / g, special = 100 * mu[3 * k + 1:k],
              se_claim = 100 * apply(x[1:k, ], 1, sd) / sqrt(sims) / (2 * sqrt(mu[1:k])) / (g / N))
}, mc.cores = max(1, min(4, parallel::detectCores())))
res <- do.call(rbind, res); rownames(res) <- NULL
num <- sapply(res, is.numeric); res[num] <- round(res[num], 2)
write.csv(res, "analyse/ergebnisse/simulation.csv", row.names = FALSE)
for (what in c("claim", "portfolio", "bias", "special")) {
   cat("\n", what, "\n")
   print(round(tapply(res[[what]], list(factor(res$scenario, scen$name), factor(res$method, unique(res$method))), sum), 1))
}
cat("max se_claim", max(res$se_claim), "\n")

# Satz 2 für Pareto-Reserven: Grenze als Vielfaches der Klassenuntergrenze L
mean_below <- function(u, a) if (a == 1) log(u) / (1 - 1 / u) else a / (a - 1) * (1 - u^(1 - a)) / (1 - u^-a)
star <- function(a, rho) uniroot(function(u) u * (1 - rho) - mean_below(u, a), c(1 + 1e-6, 1e4), tol = 1e-10)$root
cat("\nGrenze / L nach Satz 2\n")
print(round(sapply(c("0,2" = .2, "0,3" = .3, "0,4" = .4, "0,5" = .5), function(r) sapply(c("1,5" = 1.5, "2" = 2, "3" = 3), star, rho = r)), 2))
for (a in seq(.5, 5, .5)) { u <- exp(seq(.001, 6, length.out = 5000)); stopifnot(diff(u / mean_below(u, a)) > 0) }  # Eindeutigkeit

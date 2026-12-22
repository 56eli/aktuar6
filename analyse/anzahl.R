# Wie viele Schäden einzeln schätzen, wenn der Rest mit Quote mal Reserve bewertet wird? (Abschnitt 7) Aufruf: Rscript analyse/anzahl.R
# Modell wie analyse/simulation.R: 20 aktuelle Schäden, Pareto(2) bis 20, die k größten einzeln, der Rest V * R / m.
rlnorm1 <- function(n, cv) { s <- sqrt(log(1 + cv^2)); exp(rnorm(n, -s^2 / 2, s)) }
rpar <- function(n, a, cap = 20) (1 - runif(n) * (1 - cap^-a))^(-1 / a)
N <- 20; k <- c(0, 1, 2, 3, 5, 8, 12, 20); sims <- 6000

portfolio_error <- function(n, gamma, rho, bias) {
   x <- replicate(sims, {
      rp <- rpar(n, 2); y <- rp^gamma * rlnorm1(n, 0.8)
      r <- sort(rpar(N, 2), decreasing = TRUE); g <- r^gamma
      s <- g * bias * rlnorm1(N, rho); q <- mean(y) / mean(rp) * r
      c(vapply(k, function(j) sum(ifelse(seq_len(N) <= j, s, q) - g), 0), sum(g))
   })
   100 * sqrt(rowMeans(x[seq_along(k), ]^2)) / mean(x[length(k) + 1, ])
}
scen <- data.frame(name = c("Basis", "kleiner Pool", "großer Pool", "Einschätzung unsicher", "Einschätzung +30 %", "gamma 0,8", "gamma 0,5"),
                   n = c(40, 10, 200, 40, 40, 40, 40), gamma = c(1, 1, 1, 1, 1, .8, .5),
                   rho = c(.3, .3, .3, .6, .3, .3, .3), bias = c(1, 1, 1, 1, 1.3, 1, 1))
res <- do.call(rbind, parallel::mclapply(seq_len(nrow(scen)), function(i) {
   set.seed(200 + i); a <- scen[i, ]
   data.frame(scenario = a$name, k = k, portfolio = round(portfolio_error(a$n, a$gamma, a$rho, a$bias), 1))
}, mc.cores = max(1, min(4, parallel::detectCores()))))
print(tapply(res$portfolio, list(factor(res$scenario, scen$name), res$k), sum))
write.csv(res, "analyse/ergebnisse/anzahl.csv", row.names = FALSE)

# Kontrolle der Formel g < 2 A eta^2 / (eta^2 + rho^2): Vorzeichen des Gewinns für jeden Schaden eines Portfolios
for (eta in c(.05, .16, .4)) for (rho in c(.2, .3, .6)) {
   g <- (1 - (seq_len(N) - .5) / N)^(-1 / 2); A <- sum(g)
   gain <- eta^2 * A^2 - (eta^2 * (A - g)^2 + rho^2 * g^2)
   stopifnot(identical(gain > 0, g < 2 * A * eta^2 / (eta^2 + rho^2)))
}

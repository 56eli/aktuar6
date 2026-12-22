# Beispieldaten von sicr: Kandidaten, Empfindlichkeit, Rückvergleich (Abschnitte 2, 4 und 6). Braucht sicr 1.1.1 oder aktuar3.
source("analyse/daten.R")
options(width = 200)
out <- "analyse/ergebnisse/"

cat("== Implizite Toleranz der Klassen\n"); print(implied_tolerance(ecd, years))
f <- find_special_claims(ecd, first, last, years, sot, eot, inflation = 0.03)
write.csv(f, paste0(out, "kandidaten.csv"), row.names = FALSE)
cat("\n== Kandidaten\n"); print(data.frame(f[1], lapply(f[-1], function(x) if (is.numeric(x)) signif(x, 3) else x)))

top <- .pool_rows(ecd, years, eot); top <- top[top$Entry_reserve_class == 5, ]
cat("\n== Poolzeilen oberste Klasse:", nrow(top), "aus", length(unique(top$Claim_id)), "Schäden; davon Sonderschäden der Vignette:",
    sum(top$Claim_id %in% vignette_ids), "; größte Zeilen in Folge von ihnen:",
    which(!(top$Claim_id[order(-top$Ind_entry_cl_reserve)] %in% vignette_ids))[1] - 1, "\n")
cat("Pareto-alpha (Zeilen):", 1 / mean(log(top$Ind_entry_cl_reserve / 1400001)), "\n")
cat("Eigene Zeilen genau im verglichenen Jahr (Plot):", {
   cur <- f[c("Claim_id", "Dev_year")]
   n <- mapply(function(i, d) sum(top$Claim_id == i & pmin(top$Dev_year_since_large, sot) == min(d, sot)), cur$Claim_id, cur$Dev_year)
   paste(names(n)[n > 0], n[n > 0]) }, "\n")
cat("Pareto-p, wenn alle fünf Sonderschäden der Vignette aus dem Vergleich fallen:\n")
print(round(sapply(vignette_ids, function(i) {
   d <- min(f$Dev_year[f$Claim_id == i], sot); x <- top[!top$Claim_id %in% vignette_ids, ]
   dist <- abs(pmin(x$Dev_year_since_large, sot) - d); x <- x[order(dist), ][seq_len(sum(dist <= 2)), ]
   special_p_values(f$Reserve[f$Claim_id == i], x$Ind_entry_cl_reserve[!duplicated(x$Claim_id)], 1400001)[["pareto"]] }), 3))
cat("Grenze nach Satz 2 für rho = 0,2 / 0,3 / 0,4 / 0,5:",
    floor(sapply(c(.2, .3, .4, .5), function(r) fixpoint_limit(top$Ind_entry_cl_reserve, r))), "\n")

cat("\n== Empfindlichkeit: Zahl der Schäden über der Grenze\n")
ids <- function(...) { x <- find_special_claims(ecd, first, last, years, sot, eot, inflation = 0.03, n_boot = 1000, ...); x$Claim_id[x$Reason == "size"] }
grid <- rbind(expand.grid(rho = c(.2, .3, .4, .5), gamma = c(1, .8, .5), window = 2),
              expand.grid(rho = .3, gamma = 1, window = c(1, 3)))
sens <- do.call(rbind, parallel::mclapply(seq_len(nrow(grid)), function(i) {
   s <- ids(rho = grid$rho[i], gamma = grid$gamma[i], window = grid$window[i])
   data.frame(grid[i, ], n = length(s), of_vignette = sum(vignette_ids %in% s), ids = paste(sub("Claim", "", s), collapse = " "))
}, mc.cores = max(1, min(4, parallel::detectCores()))))
print(sens, row.names = FALSE); write.csv(sens, paste0(out, "empfindlichkeit.csv"), row.names = FALSE)

cat("\n== Elastizität gamma der Jahreszahlung zur Eingangsreserve (Bootstrap über Schäden)\n")
elasticity <- function(x) unname(coef(glm(pmax(Ind_cl_payment_cal, 0) ~ log(Ind_entry_cl_reserve) +
                                             pmin(Dev_year_since_large, sot), quasipoisson, x))[2])
set.seed(1); by_claim <- split(top, top$Claim_id)
boot <- replicate(400, elasticity(do.call(rbind, by_claim[sample(length(by_claim), replace = TRUE)])))
cat(elasticity(top), " 95%:", quantile(boot, c(.025, .975)), "\n")

# Rückvergleich: Stand Ende Jahr t, Ziel = Zahlungen der nächsten h Jahre + Reserve danach (indexiert).
# Vergleichsschäden nur mit Ergebnis, das Ende t schon bekannt war (Stand s mit s + h <= t).
# Pool = Mittel des Ziels anderer Schäden (Entwicklungsjahr +-2), Reserve = Reserve * Quote anderer Schäden.
history <- split(ecd, ecd$Claim_id)
backtest <- function(h) {
   o <- do.call(rbind, lapply(history, function(z) {
      a <- z[z$Calendar_year %in% 1995:(last - h) & z$Exit_reserve_class == 5 & z$Dev_year_since_large >= 1, ]
      if (nrow(a) == 0) return(NULL)
      data.frame(id = a$Claim_id, t = a$Calendar_year, d = pmin(a$Dev_year_since_large + 1, sot), r = a$Ind_cl_reserve,
                 y = vapply(a$Calendar_year, function(t) sum(z$Ind_cl_payment_cal[z$Calendar_year > t & z$Calendar_year <= t + h]) +
                               z$Ind_cl_reserve[z$Calendar_year == t + h], 0))
   }))
   est <- t(vapply(seq_len(nrow(o)), function(i) {
      q <- o$id != o$id[i] & abs(o$d - o$d[i]) <= 2 & o$t + h <= o$t[i]
      if (sum(q) < 5) rep(NA_real_, 3) else c(mean(o$r[q]), mean(o$y[q]), sum(o$y[q]) / sum(o$r[q]))
   }, numeric(3)))
   o$x <- o$r / est[, 1]; o$pool <- est[, 2]; o$res <- est[, 3] * o$r
   o <- o[!is.na(o$x), ]
   cat("h =", h, ": (Zahlungen + Restreserve) / Reserve =", round(sum(o$y) / sum(o$r), 2),
       ", Streuung um die Quote der anderen Schäden (CV) =", round(sd(o$y / o$res), 2), "\n")
   band <- cut(o$x, c(0, .8, 1.25, 1.5, Inf), c("< 0,8", "0,8-1,25", "1,25-1,5", "> 1,5"))
   rmse <- function(e) round(sqrt(tapply(e^2, band, mean)) / 1e6, 2)
   data.frame(h = h, band = levels(band), n = as.vector(table(band)),
              claims = as.vector(tapply(o$id, band, function(i) length(unique(i)))),
              pool = as.vector(rmse(o$pool - o$y)), reserve = as.vector(rmse(o$res - o$y)),
              bias_pool = as.vector(round(tapply(o$pool - o$y, band, mean) / 1e6, 2)),
              bias_reserve = as.vector(round(tapply(o$res - o$y, band, mean) / 1e6, 2)))
}
cat("\n== Ablauf der Reserven\n")
bt <- do.call(rbind, lapply(c(3, 5, 8), backtest))
cat("\n== Rückvergleich (Mio.)\n"); print(bt, row.names = FALSE)
write.csv(bt, paste0(out, "rueckvergleich.csv"), row.names = FALSE)

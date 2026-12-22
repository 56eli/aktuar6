# Wirkung der Grenze auf den Best Estimate der Beispieldaten (Abschnitt 7). Braucht aktuar3 (exact = TRUE): Brutto ohne
# Zufallsfehler, XL-Anteil simuliert. Beträge nominal in Mio.
source("analyse/daten.R")
stopifnot("aktuar3 (sicr >= 1.1.1.3001) nötig" = packageVersion("sicr") > "1.1.1")
inflation <- 0.03
cand <- find_special_claims(ecd, first, last, years, sot, eot, inflation = inflation)
top <- .pool_rows(ecd, years, eot); u <- fixpoint_limit(top$Ind_entry_cl_reserve[top$Entry_reserve_class == 5], 0.3)
quota <- setNames(cand$Reserve2BE_scaled, cand$Claim_id)
satz1 <- cand$Claim_id[cand$Reason == "size"]; satz2 <- cand$Claim_id[cand$Reserve >= u]
cat("Grenze Satz 2:", format(u, nsmall = 2), " Satz 1:", satz1, "\n Satz 2:", satz2, "\n")

run <- function(ids, share, min_rows = 1, pool = c("keep", "drop claims", "class", "filled")) {
   pool <- match.arg(pool); classes <- rc; e <- ecd
   if (pool %in% c("class", "filled")) {
      classes <- c(rc, u)   # u ist selbst eine Poolzeile und gehört zur oberen Klasse
      e <- prepare_data(claims_data_xmpl, indices_xmpl, 400000, first, last, 3, classes, pool_of_annuities_xmpl)
   }
   large <- e[!e$Claim_id %in% ids, ]
   for_pools <- switch(pool, "drop claims" = large, filled = fill_thin_pools(e, 6, years, sot, eot, min_rows), e)
   p <- generate_pools(for_pools, classes, years, sot, eot, -Inf, Inf, pool_of_annuities_xmpl)
   list_now <- generate_claims_list(large, first, last)
   h <- generate_history_per_claim(large, "Cl_payment_cal", first, last) + generate_history_per_claim(large, "An_payment_cal", first, last)
   r <- sicr(n = 1000, large_claims_list = list_now, first_orig_year = first, last_orig_year = last, pools = p,
             indices = indices_xmpl, history = h, exposure = exposure_xmpl, years_for_ibnr_pools = years,
             active_annuities = active_annuities_xmpl, age_shift = age_shift_xmpl, mortality = mortality_xmpl,
             reinsurance = reinsurance_xmpl, progress = FALSE, summary = FALSE, exact = TRUE)
   gross <- rowSums(r[, , "Gross_sum"]); ceded <- rowSums(r[, , "Reinsurance_sum"])
   known <- seq_len(nrow(list_now)); is_top <- list_now$Ind_cl_reserve >= 1400001
   special <- c(0, 0)
   if (length(ids) > 0) {
      s <- compute_special_claims(data.frame(Claim_id = ids, Reserve2BE_percentage = unname(share[ids]), Rollout_type = "linear"),
                                  e, first, last, eot, NULL, active_annuities_xmpl, age_shift_xmpl, mortality_xmpl,
                                  reinsurance_xmpl, indices_xmpl)
      future <- function(m) sum(m[, as.integer(colnames(m)) > last])
      special <- c(future(s$special_claims_payments) + future(s$special_annuities_payments),
                   future(s$special_ceded_xl_payments) + future(s$special_ceded_quota_payments))
   }
   c(Anzahl = length(ids), Sonder = special[1], Rest_oberste = sum(gross[known][is_top]),
     Uebrige = sum(gross[known][!is_top]), IBNR = sum(gross[-known]), Brutto = sum(gross) + special[1],
     Abgegeben = sum(ceded) + special[2], Netto = sum(gross) - sum(ceded) + special[1] - special[2])
}
q80 <- setNames(rep(0.8, nrow(cand)), cand$Claim_id)
jobs <- list(ohne = list(character(0), q80, "keep"),
             vignette = list(vignette_ids, q80, "keep"),
             vignette_quote = list(vignette_ids, quota, "keep"),
             satz1_quote = list(satz1, quota, "keep"),
             satz2_pool_unveraendert = list(satz2, quota, "keep"),
             satz2_schaeden_geloescht = list(satz2, quota, "drop claims"),
             satz2_klasse = list(satz2, quota, "class"),
             satz2_klasse_gefuellt = list(satz2, quota, "filled"),
             satz2_klasse_80 = list(satz2, q80, "filled"))
res <- parallel::mclapply(jobs, function(j) run(j[[1]], j[[2]], pool = j[[3]]), mc.cores = max(1, min(4, parallel::detectCores())))
res <- as.data.frame(do.call(rbind, res)); res[-1] <- round(res[-1] / 1e6, 1)
print(res); write.csv(cbind(Variante = rownames(res), res), "analyse/ergebnisse/varianten.csv", row.names = FALSE)

fill <- c(1, 3, 4, 5, 6, 8, 10, 20)
byfill <- parallel::mclapply(fill, function(k) run(satz2, quota, k, "filled"), mc.cores = max(1, min(4, parallel::detectCores())))
byfill <- data.frame(min_rows = fill, round(do.call(rbind, byfill)[, c("Rest_oberste", "Brutto", "Abgegeben", "Netto")] / 1e6, 1))
print(byfill); write.csv(byfill, "analyse/ergebnisse/auffuellen.csv", row.names = FALSE)

e6 <- prepare_data(claims_data_xmpl, indices_xmpl, 400000, first, last, 3, c(rc, u), pool_of_annuities_xmpl)
d6 <- .pool_rows(e6, years, eot); d6 <- d6[d6$Entry_reserve_class == 6, ]
cat("Zeilen der Klasse 6 je Entwicklungsjahr:\n"); print(table(factor(pmin(d6$Dev_year_since_large, sot), 2:sot)))
# Vergleich für Abb. 1: sicr-Best-Estimate je Schaden
cat("max. Abweichung top_class_value zu sicr(exact):", {
   l <- generate_claims_list(ecd, first, last); h <- generate_history_per_claim(ecd, "Cl_payment_cal", first, last)
   x <- rowSums(sicr(n = 1, large_claims_list = l, first_orig_year = first, last_orig_year = last, pools = pools, indices = indices_xmpl,
                     history = h, progress = FALSE, summary = FALSE, exact = TRUE)[seq_len(nrow(l)), , "Claim_payments"])
   k <- l$Exit_reserve_class == 5
   rows <- .pool_rows(ecd, years, eot)
   v <- top_class_value(rows, rep(1, nrow(rows)), 6, sot, eot, inflation) * indices_xmpl$Transition_factor[indices_xmpl$Calendar_year == last]
   write.csv(data.frame(Claim_id = l$Claim_id[k], Dev_year = l$Dev_year_since_large[k] + 1, Reserve = l$Cl_reserve[k], BE = x[k]),
             "analyse/ergebnisse/be_je_schaden.csv", row.names = FALSE)
   max(abs(v[l$Dev_year_since_large[k] + 1, 1] / x[k] - 1)) }, "\n")

# Doppelzählung bei unverändertem Pool: übrige Schäden der obersten Klasse mit dem Pool und mit V * (R / m)^gamma
# (gamma = 1: proportional zur Reserve). Die Auswahl der Sonderschäden bleibt die von gamma = 1.
b <- read.csv("analyse/ergebnisse/be_je_schaden.csv")
gammas <- c("1" = 1, "0,8" = 0.8, "0,5" = 0.5)
by_reserve <- sapply(gammas, function(g) {
   x <- find_special_claims(ecd, first, last, years, sot, eot, inflation = inflation, gamma = g)
   b$Reserve * x$Reserve2BE_scaled[match(b$Claim_id, x$Claim_id)]
})
cat("Alle Schäden der obersten Klasse (Mio.): Pool", round(sum(b$BE) / 1e6, 1), ", V * (R / m)^gamma:", round(colSums(by_reserve) / 1e6, 1), "\n")
deduct <- do.call(rbind, lapply(list(vignette = vignette_ids, satz1 = satz1, satz2 = satz2), function(ids) {
   i <- !b$Claim_id %in% ids
   k <- colSums(by_reserve[i, ])[["1"]]; d <- sum(b$BE[i]) - colSums(by_reserve[i, ])
   data.frame(uebrige = sum(i), Pool = sum(b$BE[i]) / 1e6, proportional = k / 1e6,
              Abzug = d[["1"]] / 1e6, Abzug_gamma_0.8 = d[["0,8"]] / 1e6, Abzug_gamma_0.5 = d[["0,5"]] / 1e6)
}))
deduct <- cbind(Auswahl = rownames(deduct), round(deduct, 1))
print(deduct, row.names = FALSE); write.csv(deduct, "analyse/ergebnisse/abzug.csv", row.names = FALSE)

# Künftige Renten kennt compute_special_claims() nicht: Was der Pool dafür ansetzt, entfällt bei Sonderschäden
l <- generate_claims_list(ecd, first, last)
h <- generate_history_per_claim(ecd, "Cl_payment_cal", first, last) + generate_history_per_claim(ecd, "An_payment_cal", first, last)
r <- sicr(n = 1, large_claims_list = l, first_orig_year = first, last_orig_year = last, pools = pools, indices = indices_xmpl, history = h,
          active_annuities = active_annuities_xmpl, age_shift = age_shift_xmpl, mortality = mortality_xmpl,
          progress = FALSE, summary = FALSE, exact = TRUE)
cat("Künftige Renten im Pool-Best-Estimate (Mio.), Auswahl Vignette / Satz 1 / Satz 2:",
    sapply(list(vignette_ids, satz1, satz2), function(ids) round(sum(r[which(l$Claim_id %in% ids), , "Future_annuities_payments"]) / 1e6, 2)), "\n")

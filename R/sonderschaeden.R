# Sonderschäden bestimmen: Zusatzfunktionen zu sicr 1.1.1 (nur base R).
# Herleitung aller Formeln: paper/sonderschaeden.pdf. Die Nummern (z. B. "Satz 1") verweisen dorthin.


#' Optimale Grenze als Vielfaches der mittleren Poolreserve (Satz 1)
#'
#' Ein Schaden ist Sonderschaden, sobald seine Reserve größer ist als Faktor * mittlere Poolreserve.
#'
#' @param rho relativer Fehler (RMSE) der Einzeleinschätzung, 0 < rho < 1.
#' @param eta relativer Schätzfehler des Pool-Best-Estimates (0 = Pool beliebig groß).
#' @param gamma Elastizität des Best Estimates zur Reserve (1 = proportional).
#' @returns Faktor. 1, wenn der Pool so unsicher ist, dass die Einzeleinschätzung immer besser ist;
#'   Inf bei gamma = 0 (Reservehöhe ohne Einfluss).
limit_factor <- function(rho, eta = 0, gamma = 1) {
   stopifnot(all(rho > 0 & rho < 1), all(eta >= 0), all(gamma >= 0))
   disc <- rho^2 - (1 - rho^2) * eta^2
   x <- ifelse(disc < 0, 1, (1 + sqrt(pmax(disc, 0))) / (1 - rho^2))
   ifelse(disc < 0, 1, ifelse(gamma == 0, Inf, x^(1 / gamma)))
}


#' Größter Schätzfehler, bei dem der Pool noch gebraucht werden kann (Satz 1b)
max_eta <- function(rho) rho / sqrt(1 - rho^2)


#' Optimale Grenze, wenn auch der Pool an ihr abgeschnitten wird (Satz 2)
#'
#' Kleinste beobachtete Reserve u, ab der u * (1 - rho) mindestens so groß ist wie das Mittel aller Reserven bis u.
#' @param reserves Reserven der obersten Klasse (Pool).
#' @returns Grenze; Inf, wenn keine Beobachtung sie erreicht.
fixpoint_limit <- function(reserves, rho) {
   if (anyNA(reserves)) stop("reserves must not contain NA")
   r <- sort(reserves)
   hit <- which(r * (1 - rho) >= cumsum(r) / seq_along(r))
   if (length(hit) == 0) Inf else r[hit[1]]
}


#' Fehlertoleranz, die die gewählten Reserveklassen bereits enthalten
#'
#' Am oberen Rand b einer Klasse mit mittlerer Reserve m unterschätzt der Pool um den Anteil 1 - m / b.
#' @returns data.frame je geschlossener Klasse.
implied_tolerance <- function(extended_claims_data, years_for_pools) {
   b <- attr(extended_claims_data, "reserve_classes")
   e <- extended_claims_data[extended_claims_data$Calendar_year %in% years_for_pools &
                                extended_claims_data$Dev_year_since_large >= 2, ]
   k <- seq_len(length(b) - 1)
   m <- vapply(k, function(i) mean(e$Ind_entry_cl_reserve[e$Entry_reserve_class == i]), 0)
   data.frame(class = k, mean = m, upper = b[k + 1], tolerance = 1 - m / b[k + 1])
}


#' p-Werte: Wie ungewöhnlich ist eine Reserve gegenüber den Vergleichsschäden? (Abschnitt 5)
#'
#' @param r Reserve des Schadens, `pool` eine Reserve je Vergleichsschaden, `lower` Untergrenze der Klasse.
#' @returns `rank`: verteilungsfrei, nie kleiner als 1 / (n + 1); `pareto`: exakt bei Pareto-verteilten Reserven.
special_p_values <- function(r, pool, lower) {
   n <- length(pool)
   if (n == 0) return(c(rank = 1, pareto = 1))
   # Liegen alle Vergleichswerte auf der Untergrenze, ist die Summe 0
   ratio <- if (r <= lower) 0 else log(r / lower) / sum(log(pool / lower))
   c(rank = (1 + sum(pool >= r)) / (n + 1), pareto = (1 + ratio)^(-n))
}


#' Dünne Pools einer Reserveklasse mit Zeilen benachbarter Entwicklungsjahre auffüllen
#'
#' Ein leerer Pool bedeutet in sicr "Zahlung 0". Hat die Klasse in einem Jahr weniger als `min_rows` Zeilen, werden die
#' Zeilen der nächstgelegenen Jahre dazukopiert. Bei gleichem Abstand kommen alle Zeilen dazu, es können also mehr als
#' `min_rows` werden. Tail-Zeilen zählen als Jahr `start_of_tail`.
#'
#' Ein Behelf: Kopierte Zeilen früherer Jahre haben oft höhere Zahlungen und heben das Niveau. Voreingestellt werden deshalb
#' nur leere Pools gefüllt. Das Ergebnis hängt deutlich von `min_rows` ab (paper, Abschnitt 7).
#' @returns extended_claims_data mit zusätzlichen Zeilen, nur für generate_pools() gedacht.
fill_thin_pools <- function(extended_claims_data, class, years_for_pools, start_of_tail, end_of_tail, min_rows = 1) {
   rows <- .pool_rows(extended_claims_data, years_for_pools, end_of_tail)
   rows <- rows[rows$Entry_reserve_class == class, ]
   if (nrow(rows) == 0) return(extended_claims_data)
   # Zahlungen im Tail auf das Niveau von start_of_tail bringen, wie generate_pools()
   d <- pmin(rows$Dev_year_since_large, start_of_tail)
   tail <- pmin(1, (end_of_tail - rows$Dev_year_since_large + 1) / (end_of_tail - start_of_tail + 1))
   rows$Ind_cl_payment_cal <- rows$Ind_cl_payment_cal / tail
   extra <- lapply(2:start_of_tail, function(year) {
      distance <- abs(d - year)
      if (sum(distance == 0) >= min_rows) return(NULL)
      radius <- sort(distance)[min(min_rows, length(distance))]
      new <- rows[distance > 0 & distance <= radius, ]
      if (nrow(new) > 0) new$Dev_year_since_large <- year
      new
   })
   result <- rbind(extended_claims_data, do.call(rbind, extra))
   for (a in c("threshold", "index_year", "reserve_classes")) attr(result, a) <- attr(extended_claims_data, a)
   result
}


# Zeilen, aus denen generate_pools() die Pools baut
.pool_rows <- function(e, years_for_pools, end_of_tail) {
   e[e$Calendar_year %in% years_for_pools & e$Dev_year_since_large >= 2 & e$Dev_year_since_large <= end_of_tail, ]
}


#' Erwartete künftige Schadenzahlungen je Entwicklungsjahr für einen Schaden der obersten Klasse
#'
#' Rechnet die Markov-Kette von sicr() aus, statt sie zu simulieren, für viele Gewichtungen der Poolzeilen zugleich
#' (Bootstrap, Weglassen einzelner Schäden). Ohne Renten und ohne die Outlier-Limits von generate_pools().
#'
#' @param rows Poolzeilen, `w` Matrix der Zeilengewichte (eine Spalte je Gewichtung).
#' @param inflation konstanter künftiger Index (Index_gross).
#' @returns Matrix [Entwicklungsjahr, Gewichtung] im Geldwert des Indexjahrs, Zeile 1 ist leer.
top_class_value <- function(rows, w, n_classes, start_of_tail, end_of_tail, inflation = 0) {
   w <- as.matrix(w)
   B <- ncol(w)
   tail <- function(d) ifelse(d < start_of_tail, 1, (end_of_tail - d + 1) / (end_of_tail - start_of_tail + 1))
   d <- pmin(rows$Dev_year_since_large, start_of_tail)
   n_cells <- (start_of_tail - 1) * n_classes
   cell <- factor((d - 2) * n_classes + rows$Entry_reserve_class + 1, levels = seq_len(n_cells))
   sums <- function(x) {
      out <- matrix(0, n_cells, B)
      s <- rowsum(x, as.integer(cell))
      out[as.integer(rownames(s)), ] <- s
      out
   }
   size <- sums(w)
   empty <- size == 0
   size[empty] <- 1
   payment <- sums(w * (rows$Ind_cl_payment_cal / tail(rows$Dev_year_since_large))) / size
   # Leere Pools behandelt sicr als "Zahlung 0, Klasse bleibt"
   own_class <- (seq_len(n_cells) - 1) %% n_classes
   move <- lapply(seq_len(n_classes) - 1, function(k) {
      p <- sums(w * (rows$Exit_reserve_class == k)) / size
      p[empty] <- rep(own_class == k, B)[empty]
      p
   })
   value <- matrix(0, n_classes, B)
   result <- matrix(NA_real_, end_of_tail, B)
   for (dev in end_of_tail:2) {
      cells <- (min(dev, start_of_tail) - 2) * n_classes + seq_len(n_classes)
      following <- 0
      for (k in seq_len(n_classes)) {
         following <- following + move[[k]][cells, , drop = FALSE] * rep(value[k, ], each = n_classes)
      }
      value <- (payment[cells, , drop = FALSE] * tail(dev) + following) * (1 + inflation)
      result[dev, ] <- value[n_classes, ]
   }
   result
}


#' Sonderschäden in der obersten Reserveklasse bestimmen
#'
#' @param extended_claims_data Ergebnis von sicr::prepare_data().
#' @param first_orig_year,last_orig_year,years_for_pools,start_of_tail,end_of_tail wie in sicr.
#' @param rho relativer Fehler der Einzeleinschätzung. Ohne Erfahrungswerte: siehe implied_tolerance().
#' @param gamma Elastizität des Best Estimates zur Reserve.
#' @param window Vergleichsschäden stammen aus den Entwicklungsjahren d - window bis d + window.
#' @param inflation konstanter künftiger Index (index_gross_future). Wirkt auf die Reserve2BE-Spalten und auf Eta, damit
#'   auch auf Limit, Reason und Weight.
#' @param expert_quota benannter Vektor (Claim_id) mit der Quote Best Estimate / Reserve aus der Einzeleinschätzung,
#'   nur für Reserve2BE_blend.
#' @param n_boot Zahl der Bootstrap-Ziehungen (ganze Schäden) für eta, mindestens 2. Liegt Eta nahe an max_eta(rho), hängt
#'   Thin von der Ziehung ab; dann mehrere seed vergleichen.
#' @param keep_own TRUE lässt die eigenen früheren Zeilen im Vergleich, nur zur Kontrolle.
#'
#' Verglichen wird jeder Schaden nur mit *anderen* Schäden, weil seine eigene Vergangenheit sonst selbst im Pool liegt.
#'
#' @returns data.frame, eine Zeile je Schaden der obersten Klasse, größte Überschreitung zuerst:
#'   Dev_year (erstes zu simulierendes Jahr), Reserve, Pool_mean, Pool_claims, Own_rows (eigene Zeilen in den Vergleichsjahren; nur mit
#'   keep_own = TRUE im Vergleich enthalten),
#'   Eta, Limit, Ratio (Reserve / Limit), Thin (Pool trägt nicht, Satz 1b; Limit ist dann m / (1 - rho), also höher als bei
#'   einem knapp ausreichenden Pool),
#'   Individual_better (Einzeleinschätzung nach Satz 1 besser als der Pool, gleichbedeutend mit Weight > 1/2; gilt auch für
#'   kleine Schäden, die der Pool überschätzt, deshalb oft TRUE ohne Reason),
#'   Reason ("size", "thin pool" oder ""), P_rank, P_pareto,
#'   Weight (Glaubwürdigkeit Z der Einzeleinschätzung, Satz 3),
#'   Reserve2BE_pool (Pool-Best-Estimate ohne die eigenen Zeilen / Reserve), Reserve2BE_scaled (Quote der Vergleichsschäden, bei gamma < 1
#'   an die Reservehöhe angepasst; Grundlage des Abzugs, Abschnitt 7;
#'   ein Vergleichswert aus demselben Pool, keine unabhängige Einschätzung),
#'   Reserve2BE_blend (Z * expert_quota + (1 - Z) * Reserve2BE_pool; NA ohne expert_quota).
find_special_claims <- function(extended_claims_data, first_orig_year, last_orig_year, years_for_pools,
                                start_of_tail, end_of_tail, rho = 0.3, gamma = 1, window = 2,
                                inflation = 0, expert_quota = NULL, n_boot = 200, seed = 1, keep_own = FALSE) {
   if (n_boot < 2) stop("n_boot must be at least 2")
   classes <- attr(extended_claims_data, "reserve_classes")
   if (is.null(classes)) stop("extended_claims_data must come from prepare_data()")
   top <- length(classes)
   rows <- .pool_rows(extended_claims_data, years_for_pools, end_of_tail)
   now <- extended_claims_data[extended_claims_data$Calendar_year == last_orig_year &
                                  extended_claims_data$Origin_year >= first_orig_year &
                                  extended_claims_data$Exit_reserve_class == top &
                                  extended_claims_data$Dev_year_since_large < end_of_tail, ]
   if (nrow(now) == 0) return(data.frame())

   # Bootstrap über ganze Schäden, weil die Zeilen eines Schadens abhängig sind. Spalte 1: ungewichtet.
   # Der Zufallszustand der Sitzung bleibt unverändert.
   if (exists(".Random.seed", globalenv())) {
      old <- get(".Random.seed", globalenv())
      on.exit(assign(".Random.seed", old, globalenv()))
   } else {
      on.exit(suppressWarnings(rm(".Random.seed", envir = globalenv())))
   }
   set.seed(seed)
   ids <- unique(rows$Claim_id)
   draws <- cbind(1, replicate(n_boot, tabulate(sample.int(length(ids), replace = TRUE), length(ids))))
   w <- draws[match(rows$Claim_id, ids), , drop = FALSE]

   in_top <- rows[rows$Entry_reserve_class == top, ]
   in_top$d <- pmin(in_top$Dev_year_since_large, start_of_tail)

   result <- lapply(seq_len(nrow(now)), function(i) {
      id <- now$Claim_id[i]
      r <- now$Ind_cl_reserve[i]
      dev <- now$Dev_year_since_large[i] + 1
      near <- in_top[abs(in_top$d - min(dev, start_of_tail)) <= window, ]
      others <- near[keep_own | near$Claim_id != id, ]
      others <- others[order(abs(others$d - min(dev, start_of_tail))), ]
      per_claim <- others$Ind_entry_cl_reserve[!duplicated(others$Claim_id)]

      value <- top_class_value(rows, w * (keep_own | rows$Claim_id != id), top + 1, start_of_tail, end_of_tail, inflation)[dev, ]
      v <- value[1]
      eta <- if (v > 0) stats::sd(value[-1]) / v else Inf
      m <- if (nrow(others) > 0) mean(others$Ind_entry_cl_reserve^max(gamma, 1e-6))^(1 / max(gamma, 1e-6)) else NA
      thin <- nrow(others) == 0 || eta > max_eta(rho)
      # Bei zu dünnem Pool zeigt Limit die Grenze eines genügend großen Pools, damit Reason die Gründe trennt
      limit <- m * limit_factor(rho, if (thin) 0 else eta, gamma)
      x <- (r / m)^gamma                       # g(R) / V
      pool_error <- (x - 1)^2 + eta^2
      z <- if (is.finite(pool_error)) pool_error / (pool_error + (rho * x)^2) else 1
      p <- special_p_values(r, per_claim, classes[top])
      data.frame(Claim_id = id, Dev_year = dev, Reserve = r, Pool_mean = m, Pool_claims = length(per_claim),
                 Own_rows = sum(near$Claim_id == id), Eta = eta, Limit = limit, Ratio = r / limit, Thin = thin,
                 Individual_better = z > 0.5,
                 Reason = if (!is.na(limit) && r > limit) "size" else if (thin) "thin pool" else "",
                 P_rank = p[["rank"]], P_pareto = p[["pareto"]], Weight = z,
                 Reserve2BE_pool = v / r, Reserve2BE_scaled = v * x / r,
                 Reserve2BE_blend = z * (if (id %in% names(expert_quota)) expert_quota[[id]] else NA) + (1 - z) * v / r)
   })
   result <- do.call(rbind, result)
   result <- result[order(-result$Ratio), ]
   rownames(result) <- NULL
   result
}

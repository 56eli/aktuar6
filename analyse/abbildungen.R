# Abbildungen des Papers. Braucht sicr 1.1.1 oder aktuar3 und die CSV-Dateien der anderen Skripte.
source("analyse/daten.R"); library(ggplot2)
blue <- "#257de0"; orange <- "#f47230"; aqua <- "#00b894"; grey <- "#9a9a9a"
th <- theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#ececec"),
   legend.position = "top", legend.title = element_blank(), text = element_text(colour = "#191919"))
save <- function(p, name, w = 6.3, h = 3.1) ggsave(paste0("paper/abb/", name, ".pdf"), p, width = w, height = h, device = cairo_pdf)
de <- function(x) sub(".", ",", format(x, trim = TRUE), fixed = TRUE)
cand <- read.csv("analyse/ergebnisse/kandidaten.csv")

# 1: Best Estimate gegen Reserve
be <- merge(read.csv("analyse/ergebnisse/be_je_schaden.csv"), cand[c("Claim_id", "Reserve2BE_scaled")])
d1 <- rbind(data.frame(x = be$Reserve, y = be$BE, w = "sicr (Pool)"),
            data.frame(x = be$Reserve, y = be$Reserve * be$Reserve2BE_scaled, w = "proportional zur Reserve"))
d1$w <- factor(d1$w, unique(d1$w))
save(ggplot(d1, aes(x / 1e6, y / 1e6, colour = w, shape = w)) + geom_point(size = 2.6) +
        scale_colour_manual(values = c(blue, orange)) + scale_x_continuous(labels = de) + scale_y_continuous(labels = de, limits = c(0, NA)) +
        labs(x = "Aktuelle Schadenreserve (Mio.)", y = "Best Estimate (Mio.)") + th, "abb1")

# 2: Herleitung der Grenze
x <- seq(1, 3, .01); rho <- .3
d2 <- data.frame(x = x, y = 1 - 1 / x)
star <- 1 / (1 - rho)
save(ggplot(d2, aes(x, y)) + geom_line(colour = blue, linewidth = .9) + geom_hline(yintercept = rho, colour = orange, linewidth = .9) +
        geom_segment(x = star, xend = star, y = 0, yend = rho, linetype = "dashed", colour = "#666666") +
        annotate("point", x = star, y = rho, size = 3) +
        annotate("text", x = star + .05, y = .03, hjust = 0, size = 3.2, label = "Grenze 1/(1 \u2212 0,3) = 1,43") +
        annotate("text", x = 2.98, y = .52, hjust = 1, size = 3.2, label = "Fehler des Pools: 1 \u2212 V/g") +
        annotate("text", x = 2.98, y = rho + .035, hjust = 1, size = 3.2, label = "Fehler der Einzeleinschätzung: \u03c1 = 0,3") +
        scale_y_continuous(labels = function(v) paste0(100 * v, " %"), limits = c(0, .7)) + scale_x_continuous(labels = de) +
        labs(x = "Reserve / mittlere Poolreserve", y = "Relativer Fehler") + th, "abb2")

# 3: Identifikationsplot mit Grenze
top <- .pool_rows(ecd, years, eot); top <- top[top$Entry_reserve_class == 5, ]
flag <- cand$Claim_id[cand$Reason == "size"]
g <- c("Pool: andere Schäden", "Pool: Vergangenheit der Sonderschäden", "aktuell: Großschaden", "aktuell: Sonderschaden")
d3 <- rbind(data.frame(d = pmin(top$Dev_year_since_large, sot) - .16, r = top$Ind_entry_cl_reserve, w = ifelse(top$Claim_id %in% flag, g[2], g[1])),
            data.frame(d = pmin(cand$Dev_year, sot) + .22, r = cand$Reserve, w = ifelse(cand$Claim_id %in% flag, g[4], g[3])))
d3$w <- factor(d3$w, g)
lim <- aggregate(Limit ~ d, data.frame(d = pmin(cand$Dev_year, sot), Limit = cand$Limit), mean)
save(ggplot(d3, aes(d, r / 1e6)) +
        geom_segment(data = lim, aes(x = d - .42, xend = d + .42, y = Limit / 1e6, yend = Limit / 1e6), linewidth = .8, colour = "#191919") +
        geom_point(aes(fill = w, shape = w, colour = w), size = 2.3, stroke = .7) +
        scale_shape_manual(values = c(21, 21, 24, 24)) + scale_fill_manual(values = c("#d0d0d0", "#ffffff", aqua, orange)) +
        scale_colour_manual(values = c(grey, orange, "#191919", "#191919")) +
        guides(fill = guide_legend(nrow = 2), shape = guide_legend(nrow = 2), colour = guide_legend(nrow = 2)) +
        scale_x_continuous(breaks = 2:sot, labels = c(2:(sot - 1), "Tail")) + scale_y_continuous(labels = de) +
        labs(x = "Entwicklungsjahr seit Großschaden (nächstes Jahr)", y = "Indexierte Reserve (Mio.)") + th, "abb3", h = 3.9)

# 4: Simulation, Basisfall
s <- read.csv("analyse/ergebnisse/simulation.csv"); s <- s[s$scenario == "Basis", ]
nm <- c(kein = "keine Sonderschäden", maximum = "größer als Poolmaximum", tukey = "Boxplot-Regel (log)", pareto = "Pareto-Test 5 %",
        satz1 = "Satz 1: Pool unverändert", satz1_mischung = "Satz 1, diese gemischt",
        satz1_abzug = "Satz 1 mit Abzug", alle_proportional = "alle proportional zur Reserve", satz2 = "Satz 2: Pool mit abgeschnitten", satz3 = "Satz 3: alle gemischt", alle = "alle einzeln schätzen")
s <- s[s$method %in% names(nm), ]
d4 <- rbind(data.frame(m = s$method, v = s$claim, w = "Fehler je Schaden"), data.frame(m = s$method, v = s$portfolio, w = "Fehler des Portfolios"))
d4$m <- factor(nm[d4$m], rev(nm)); d4$w <- factor(d4$w, unique(d4$w))
save(ggplot(d4, aes(v, m)) + geom_segment(aes(x = 0, xend = v, yend = m), colour = "#d0d0d0") + geom_point(size = 2.8, colour = blue) +
        geom_text(aes(label = paste0(round(v), " %")), hjust = -.45, size = 3) + facet_wrap(~w, scales = "free_x") +
        scale_x_continuous(expand = expansion(c(0, .3))) + labs(x = "RMSE in % des wahren Best Estimates", y = NULL) + th, "abb4", h = 3.8)

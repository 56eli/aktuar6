# Gemeinsame Vorbereitung: Beispieldaten von sicr, Parameter wie in der Vignette. Aufruf aus dem Repo-Verzeichnis.
suppressMessages(library(sicr))
source("R/sonderschaeden.R")
first <- 1989; last <- 2023; years <- 2014:2023; sot <- 17; eot <- 50
rc <- c(1, 200001, 400001, 700001, 1400001)
ecd <- prepare_data(claims_data_xmpl, indices_xmpl, 400000, first, last, 3, rc, pool_of_annuities_xmpl)
pools <- generate_pools(ecd, rc, years, sot, eot, -Inf, Inf, pool_of_annuities_xmpl)
vignette_ids <- c("Claim#3258", "Claim#3200", "Claim#3164", "Claim#2691", "Claim#1474")

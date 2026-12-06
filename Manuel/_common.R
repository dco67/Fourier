# ============================================================================
# _common.R — chargé au début de chaque chapitre
# Les nombres cités dans le texte sont calculés ici, avec le moteur de
# l'application (_moteur.R = copie exacte de global.R) et la graine par défaut
# de l'application (2026). Ils correspondent donc à ce que l'application affiche.
# ============================================================================

source("_moteur.R", encoding = "UTF-8")

knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE,
                      fig.align = "center", out.width = "90%")

GRAINE <- 2026

# Nombre au format français (virgule décimale, espace des milliers)
fr <- function(x, d = 2) formatC(round(x, d), format = "f", digits = d,
                                 decimal.mark = ",", big.mark = " ")
pct <- function(x, d = 1) paste0(fr(x, d), " %")

# Signal d'un exemple prédéfini, tel que généré par l'application
sig_preset <- function(nom, n = 512, bruit = NULL, aligner = FALSE, graine = GRAINE) {
  p <- presets[[nom]]
  b <- if (is.null(bruit)) p$bruit else bruit
  generate_signal(n, p$amp, p$freq, p$phase, b, forme = p$forme,
                  graine = graine, aligner = aligner)
}

# Indicateurs d'un exemple : k95, entropie, tests de stationnarité
indic_preset <- function(nom, ...) {
  d  <- sig_preset(nom, ...)
  sp <- compute_spectrum(d$signal)
  e  <- entropie_spectrale(sp)
  list(k95 = k_energie(sp), H = e$H, Hn = e$H_norm, Hmax = e$H_max,
       adf  = suppressWarnings(tseries::adf.test(d$signal)$p.value),
       kpss = suppressWarnings(tseries::kpss.test(d$signal)$p.value),
       emax = 100 * max(sp$energie))
}

noms5 <- c("Simple (2 composantes)", "ECG (électrocardiogramme)", "Signal sismique",
           "Marché boursier", "Signal chaotique")
IND <- setNames(lapply(noms5, indic_preset), noms5)

# Repliement d'un angle dans ]-pi, pi]
replie <- function(a) { r <- (a + pi) %% (2*pi) - pi; ifelse(abs(r + pi) < 1e-9, pi, r) }

# Dépassement de Gibbs (onde carrée, signal pur filtré), en % du saut
gibbs_pct <- function(fc, largeur = 0, n = 512) {
  d  <- sig_preset("Onde carrée (Gibbs)", n = n)
  sp <- compute_spectrum(d$signal_pur)
  r  <- apply_mask(d$signal_pur, filter_mask(sp$freq, "low", 0, fc, largeur))
  100 * (max(r) - max(d$signal_pur)) / diff(range(d$signal_pur))
}

# Reconstruction par les k fréquences les plus puissantes (onglet Reconstruction)
recons_k <- function(sig, k) {
  n <- length(sig); X <- fft(sig); half <- seq_len(floor(n/2) + 1)
  ord <- order(Mod(X[half])^2, decreasing = TRUE)
  mask <- rep(0, n); b <- ord[seq_len(k)]; mask[b] <- 1
  mi <- n + 2 - b; mi <- mi[mi >= 1 & mi <= n]; mask[mi] <- 1
  Re(fft(X * mask, inverse = TRUE)) / n
}
# Plus petit k : (a) erreur < 5 % ; (b) au plus 10 % des 40 premiers lags hors de l'IC
k_criteres <- function(sig, kmax = 60) {
  n <- length(sig); ci <- qnorm(0.975) / sqrt(n); ka <- kb <- NA
  for (k in seq_len(kmax)) {
    r <- sig - recons_k(sig, k)
    if (is.na(ka) && sum(r^2) / sum(sig^2) < 0.05) ka <- k
    a <- acf(r, lag.max = 40, plot = FALSE)$acf[-1]
    if (is.na(kb) && mean(abs(a) > ci) <= 0.10) kb <- k
    if (!is.na(ka) && !is.na(kb)) break
  }
  c(erreur = ka, acf = kb)
}

# Régression log-log du bruit coloré, répétée sur plusieurs graines
bruit_rep <- function(beta, nrep = 200, n = 512) {
  r <- t(sapply(seq_len(nrep), function(i) {
    sp <- compute_spectrum(gen_colored_noise(n, beta, graine = i))
    ok <- sp$freq > 0 & sp$puissance > 0
    f  <- lm(log10(sp$puissance[ok]) ~ log10(sp$freq[ok]))
    c(-coef(f)[2], summary(f)$r.squared)
  }))
  list(beta_moy = mean(r[, 1]), beta_sd = sd(r[, 1]), R2 = mean(r[, 2]),
       R2_min = quantile(r[, 2], 0.05), R2_max = quantile(r[, 2], 0.95))
}

# Voyelle synthétique (/a/ masculin) : source harmonique à F0 = 120 Hz filtrée
# par trois résonances à 700, 1200 et 2600 Hz, fs = 16 000 Hz.
voyelle <- function(fs = 16000, duree = 0.6, f0 = 120,
                    formants = c(700, 1200, 2600), r = 0.97) {
  t <- seq(0, duree, by = 1/fs)
  y <- rowSums(sapply(1:60, function(k) sin(2*pi*k*f0*t) / k))
  for (F in formants) y <- signal::filter(1, c(1, -2*r*cos(2*pi*F/fs), r^2), y)
  y <- as.numeric(y); y / max(abs(y))
}

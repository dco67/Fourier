# ============================================================================
# Transformée de Fourier — Outil pédagogique interactif
# global.R — moteur de calcul (partagé par app.R et par le manuel : _moteur.R)
# Version 3 : décembre 2026
# ============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(shinyWidgets)
  library(bslib)
  library(ggplot2)
  library(plotly)
  library(DT)
  library(dplyr)
  library(tidyr)
  library(signal)
  library(wavelets)
  library(purrr)
  library(tuneR)      # lecture WAV
  library(tseries)    # tests ADF et KPSS
})

# Les fonctions de signal et de stats portent les mêmes noms : on fixe ceux de stats.
filter <- stats::filter

# ── Thème graphique (texte agrandi) ─────────────────────────────────────────
theme_fourier <- function(base = 14) {
  theme_bw(base_size = base) +
    theme(
      plot.title       = element_text(face = "bold", size = base + 1, colour = "#1a3a5c"),
      plot.subtitle    = element_text(size = base - 1, colour = "grey35"),
      axis.title       = element_text(size = base, face = "bold"),
      axis.text        = element_text(size = base - 2),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      legend.text      = element_text(size = base - 2)
    )
}

# ── Fenêtres ─────────────────────────────────────────────────────────────────
win_rect     <- function(n) rep(1, n)
win_hanning  <- function(n) 0.5  * (1 - cos(2*pi*(0:(n-1))/(n-1)))
win_hamming  <- function(n) 0.54 - 0.46 * cos(2*pi*(0:(n-1))/(n-1))
win_blackman <- function(n) 0.42 - 0.5*cos(2*pi*(0:(n-1))/(n-1)) +
                             0.08*cos(4*pi*(0:(n-1))/(n-1))

win_fn <- function(type, n) switch(type,
  rect     = win_rect(n),
  hanning  = win_hanning(n),
  hamming  = win_hamming(n),
  blackman = win_blackman(n)
)

# ── Exemples prédéfinis ───────────────────────────────────────────────────────
# forme : "sinus" (somme de sinusoïdes), "carre" ou "scie" (forme non sinusoïdale
# dont la fréquence fondamentale et l'amplitude sont celles de la composante 1).
presets <- list(
  "Simple (2 composantes)" = list(
    desc  = "Deux sinusoïdes pures — idéal pour débuter.",
    forme = "sinus", n = 2, amp = c(1.0, 0.5), freq = c(0.05, 0.13),
    phase = c(0, pi/4), bruit = 0.03
  ),
  "ECG (électrocardiogramme)" = list(
    desc  = "Mélange simulant les ondes P, QRS et T.",
    forme = "sinus", n = 5, amp = c(2, 1.5, 1, 0.8, 0.4),
    freq  = c(0.015, 0.04, 0.08, 0.15, 0.25),
    phase = c(0, pi/6, pi/4, pi/3, pi/2), bruit = 0.08
  ),
  "Signal sismique" = list(
    desc  = "Cinq bandes de 0,03 à 0,30 évoquant ondes P (rapides) et S (lentes) ; stationnaire : toutes présentes en permanence.",
    forme = "sinus", n = 5, amp = c(1.5, 1.2, 0.8, 0.5, 0.3),
    freq  = c(0.30, 0.20, 0.12, 0.07, 0.03),
    phase = c(0, pi/8, pi/4, 3*pi/8, pi/2), bruit = 0.12
  ),
  "Marché boursier" = list(
    desc  = "Composante très lente (« tendance ») + cycles + forte volatilité.",
    forme = "sinus", n = 4, amp = c(2, 0.8, 0.4, 0.2),
    freq  = c(0.002, 0.02, 0.08, 0.18),
    phase = c(0, pi/6, pi/3, pi/2), bruit = 0.25
  ),
  "Signal chaotique" = list(
    desc  = "Six fréquences non harmoniques — spectre dense. Quasi périodique, et non réellement chaotique.",
    forme = "sinus", n = 6, amp = c(1, 1.1, 0.9, 0.7, 0.5, 0.3),
    freq  = c(0.023, 0.057, 0.131, 0.199, 0.267, 0.353),
    phase = c(0, pi/5, 2*pi/5, 3*pi/5, 4*pi/5, pi), bruit = 0.20
  ),
  "Onde carrée (Gibbs)" = list(
    desc  = "Créneau ±1 : harmoniques impaires d'amplitude 4/(πk). L'exemple classique du phénomène de Gibbs.",
    forme = "carre", n = 1, amp = 1, freq = 1/64, phase = 0, bruit = 0
  ),
  "Dent de scie" = list(
    desc  = "Rampe répétée : toutes les harmoniques, d'amplitude 2/(πk).",
    forme = "scie", n = 1, amp = 1, freq = 1/64, phase = 0, bruit = 0
  )
)

formes_signal <- c("Somme de sinusoïdes" = "sinus",
                   "Onde carrée"          = "carre",
                   "Dent de scie"         = "scie")

# ── Fréquences de la grille FFT ─────────────────────────────────────────────
# Fréquence (cycles/point) du coefficient k = 0, …, n-1 ; seule la moitié
# 0 … floor(n/2) est affichée.
fft_freqs <- function(n) (seq_len(floor(n/2) + 1) - 1) / n

# Arrondit une fréquence au multiple de 1/n le plus proche (« alignement »)
align_freq <- function(f, n) pmin(0.5, pmax(1/n, round(f * n) / n))

# ── Génération du signal simulé ─────────────────────────────────────────────
# Retourne le signal bruité, le signal pur, les composantes et l'écart-type
# du bruit (connu en simulation, ce qui permet d'évaluer honnêtement les filtres).
generate_signal <- function(n_pts, amplitudes, frequencies, phases, bruit,
                            forme = "sinus", graine = NA, aligner = FALSE) {
  if (isTRUE(aligner)) frequencies <- align_freq(frequencies, n_pts)
  t     <- seq(0, n_pts - 1)
  comps <- matrix(0, nrow = n_pts, ncol = length(amplitudes))
  if (forme == "sinus") {
    for (i in seq_along(amplitudes))
      comps[, i] <- amplitudes[i] * sin(2*pi*frequencies[i]*t + phases[i])
  } else {
    # Forme périodique non sinusoïdale construite sur la composante 1
    A <- amplitudes[1]; f <- frequencies[1]; ph <- phases[1]
    cyc <- (f * t + ph / (2*pi)) %% 1              # position dans le cycle [0, 1)
    comps <- matrix(switch(forme,
      carre = A * ifelse(cyc < 0.5, 1, -1),
      scie  = A * (2 * cyc - 1)), ncol = 1)
  }
  sig <- rowSums(comps)
  sd_bruit <- bruit * max(abs(sig), 1)
  if (!is.na(graine) && graine > 0) set.seed(as.integer(graine))
  noise <- rnorm(n_pts, 0, sd_bruit)
  df <- data.frame(t = t, signal = sig + noise, signal_pur = sig)
  for (i in seq_len(ncol(comps))) df[[paste0("c", i)]] <- comps[, i]
  attr(df, "sd_bruit") <- sd_bruit
  attr(df, "freq")     <- frequencies
  df
}

# ── Spectre (demi-spectre 0 … Nyquist) ──────────────────────────────────────
# amplitude : amplitude d'une sinusoïde (2|X|/N ; DC et Nyquist sans le facteur 2)
# puissance : amplitude²
# energie   : part de l'énergie totale (somme de |x|² ou, centrée, de la variance)
#             portée par cette fréquence, miroir compris (Parseval exact).
compute_spectrum <- function(signal_vec) {
  n       <- length(signal_vec)
  fft_raw <- fft(signal_vec)
  idx     <- seq_len(floor(n/2) + 1)
  mult    <- rep(2, length(idx))
  mult[1] <- 1
  if (n %% 2 == 0) mult[length(idx)] <- 1          # Nyquist présent si N pair
  amp     <- Mod(fft_raw[idx]) * mult / n
  e       <- mult * Mod(fft_raw[idx])^2
  data.frame(freq = fft_freqs(n), amplitude = amp, puissance = amp^2,
             energie = e / sum(e), phase = Arg(fft_raw[idx]))
}

# Étend un masque défini sur le demi-spectre à tous les N coefficients
# (symétrie hermitienne), pour N pair ou impair.
mask_full <- function(msk_half, n) {
  k <- 0:(n - 1)
  k_sym <- pmin(k, n - k)               # fréquence « repliée » de chaque coefficient
  msk_half[k_sym + 1]
}

# Masque de filtre sur le demi-spectre : rectangulaire (largeur = 0) ou à
# transitions en cosinus surélevé de largeur « largeur » (cycles/point).
filter_mask <- function(freq, type, flo, fhi, largeur = 0) {
  rampe <- function(x, bord, montant) {          # 0 → 1 autour de « bord »
    if (largeur <= 0) return(as.numeric(if (montant) x >= bord else x <= bord))
    u <- (x - (bord - largeur/2)) / largeur
    u <- pmin(1, pmax(0, u))
    r <- 0.5 - 0.5 * cos(pi * u)
    if (montant) r else 1 - r
  }
  bas  <- rampe(freq, flo, TRUE)                  # passe au-dessus de flo
  haut <- rampe(freq, fhi, FALSE)                 # passe sous fhi
  m <- switch(type,
    band  = bas * haut,
    low   = haut,
    high  = bas,
    notch = 1 - bas * haut)
  if (type %in% c("band", "notch") && flo <= 0) m <- switch(type, band = haut, notch = 1 - haut)
  pmin(1, pmax(0, m))
}

# Applique un masque (demi-spectre) à un signal et reconstruit par TFI
apply_mask <- function(sig, msk_half) {
  n <- length(sig)
  Re(fft(fft(sig) * mask_full(msk_half, n), inverse = TRUE)) / n
}

find_peaks <- function(x, seuil = 1.5) {
  pics   <- which(diff(sign(diff(x))) == -2) + 1
  thresh <- mean(x) + seuil * sd(x)
  pics[x[pics] > thresh]
}

rms <- function(x) sqrt(mean(x^2))

# ── Filtre de Wiener ────────────────────────────────────────────────────────
# Pour un bruit blanc d'écart-type σ, E|N_k|² = N σ² pour chaque coefficient.
# H_k = S_k / (S_k + N σ²), où S_k = puissance du signal utile.
#  - "oracle"  : S_k calculée sur le signal pur et σ connu (borne idéale)
#  - "estime"  : σ² estimé par la médiane de |X_k|² (le bruit domine la plupart
#                des fréquences : médiane de N σ² · Exp(1) = N σ² ln 2), puis
#                S_k = max(|X_k|² − N σ̂², 0) (soustraction spectrale).
wiener_filter <- function(sig, sig_pur = NULL, sd_bruit = NULL, mode = "estime") {
  n <- length(sig)
  X <- fft(sig); P <- Mod(X)^2
  if (mode == "oracle" && !is.null(sig_pur) && !is.null(sd_bruit)) {
    s2 <- sd_bruit^2
    S  <- Mod(fft(sig_pur))^2
  } else {
    s2 <- median(P) / (n * log(2))
    S  <- pmax(P - n * s2, 0)
  }
  H  <- S / (S + n * s2 + 1e-300)
  list(H_full = H, H = H[seq_len(floor(n/2) + 1)], sigma2 = s2,
       filtre = Re(fft(X * H, inverse = TRUE)) / n)
}

# ── Bruit coloré : bruit blanc → FFT → pondération |f|^(-β/2) → TFI ─────────
gen_colored_noise <- function(n, beta, graine = NA) {
  if (!is.na(graine) && graine > 0) set.seed(as.integer(graine))
  X  <- fft(rnorm(n))
  k  <- 0:(n - 1)
  f  <- pmin(k, n - k) / n                      # |fréquence| de chaque coefficient
  w  <- ifelse(f > 0, f^(-beta / 2), 0)         # DC supprimée
  sig <- Re(fft(X * w, inverse = TRUE)) / n
  mx <- max(abs(sig))
  if (mx > 0) sig / mx else sig
}

# ── Largeurs quadratiques moyennes (principe d'incertitude) ─────────────────
# Δt : écart-type de t pondéré par |w(t)|² ;  Δf : écart-type de f pondéré par
# |W(f)|², calculé sur les fréquences −0,5 … 0,5 (spectre bilatéral).
gabor_widths <- function(win, np = 8192) {
  nw <- length(win); t <- seq_len(nw)
  p_t <- win^2 / sum(win^2)
  mu  <- sum(t * p_t)
  dt  <- sqrt(sum((t - mu)^2 * p_t))
  W   <- Mod(fft(c(win, rep(0, np - nw))))^2
  k   <- 0:(np - 1)
  f   <- ifelse(k <= np/2, k, k - np) / np
  p_f <- W / sum(W)
  df  <- sqrt(sum(f^2 * p_f))
  list(dt = dt, df = df, prod = dt * df)
}

# ── Voix : F0 par autocorrélation, formants par enveloppe LPC ───────────────
estimate_f0 <- function(sig, fs, fmin = 60, fmax = 500) {
  if (is.na(fs) || length(sig) < 3 * fs / fmin) return(NA_real_)
  x   <- sig - mean(sig)
  ac  <- acf(x, lag.max = ceiling(fs / fmin), plot = FALSE)$acf[, 1, 1]
  lag <- seq_along(ac) - 1
  ok  <- lag >= floor(fs / fmax)
  l0  <- lag[ok][which.max(ac[ok])]
  if (ac[l0 + 1] < 0.3) return(NA_real_)        # pas de périodicité nette
  fs / l0
}

lpc_formants <- function(sig, fs, n_max = 3) {
  if (is.na(fs) || fs < 4000) return(NULL)
  x <- sig - mean(sig)
  q <- max(1L, floor(fs / 10000))                 # ramener vers ~10 kHz
  if (q > 1) { x <- signal::decimate(x, q); fs <- fs / q }
  x <- signal::filter(c(1, -0.97), 1, x)          # pré-accentuation
  x <- as.numeric(x) * win_hamming(length(x))
  ordre <- min(2 + round(fs / 1000), 24)
  a <- tryCatch(ar(x, aic = FALSE, order.max = ordre, method = "yule-walker")$ar,
                error = function(e) NULL)
  if (is.null(a)) return(NULL)
  r  <- polyroot(rev(c(1, -a)))
  r  <- r[Im(r) > 0]
  fr <- Arg(r) * fs / (2*pi)
  bw <- -log(Mod(r)) * fs / pi
  ok <- fr > 90 & bw < 500
  fr <- sort(fr[ok])
  env_f <- seq(0, fs/2, length.out = 512)
  z  <- exp(-1i * 2*pi * env_f / fs)
  A  <- 1 - Reduce(`+`, lapply(seq_along(a), function(j) a[j] * z^j))
  list(formants = head(fr, n_max), ordre = ordre,
       env = data.frame(freq = env_f, db = -20 * log10(Mod(A))))
}

# ── Utilitaires divers ──────────────────────────────────────────────────────

# Paragraphes sans espaces parasites : htmltools sépare les enfants d'une balise
# par des sauts de ligne, ce qui affiche « 18 ) » ou « mot . ». P() et D() collent
# les morceaux tels quels ; les arguments nommés restent des attributs.
sans_ws <- function(tagfun) function(...) {
  a  <- list(...); nm <- names(a) %||% rep("", length(a))
  at <- a[nm != ""]; ct <- a[nm == ""]
  ct <- ct[!vapply(ct, is.null, logical(1))]
  txt <- vapply(ct, function(x)
    if (inherits(x, c("shiny.tag", "shiny.tag.list", "html"))) as.character(x)
    else htmltools::htmlEscape(paste(as.character(x), collapse = "")), character(1))
  do.call(tagfun, c(at, list(htmltools::HTML(paste0(txt, collapse = "")))))
}
P <- sans_ws(htmltools::tags$p)
D <- sans_ws(htmltools::tags$div)

entropie_spectrale <- function(sp) {
  pk <- sp$energie[sp$energie > 0]
  H  <- -sum(pk * log2(pk))
  H_max <- log2(nrow(sp))
  list(H = H, H_max = H_max, H_norm = 100 * H / H_max)
}

k_energie <- function(sp, seuil = 0.95) {
  e <- sort(sp$energie, decreasing = TRUE)
  which(cumsum(e) >= seuil)[1]
}

# Fréquence apparente après échantillonnage (repliement)
freq_apparente <- function(f) abs(f - round(f))

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

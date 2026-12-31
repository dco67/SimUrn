# ===========================================================================
# _common.R — réglages et objets partagés par tous les chapitres du manuel.
#
# Chaque chapitre le charge au début : source("_common.R").
# Les calculs viennent de _moteur.R, copie du moteur de l'application : avec
# les mêmes réglages et la même graine, on obtient exactement les nombres et
# les tirages affichés à l'écran.
# ===========================================================================

suppressPackageStartupMessages(library(ggplot2))

source("_moteur.R", encoding = "UTF-8")

knitr::opts_chunk$set(
  echo = FALSE, message = FALSE, warning = FALSE,
  fig.align = "center", out.width = "85%", fig.width = 7.5, fig.height = 4,
  dpi = 200,
  # ragg_png pour tous les formats : le périphérique pdf() ne sait pas écrire ≤, ≥, −.
  dev = "ragg_png"
)

# ── Raccourcis pour le texte ────────────────────────────────────────────────
nb  <- function(x, d = 6) fmt(x, d)                       # 0,246094
nbm <- function(x, d = 6) latex_nombre(signif(x, d))      # pour l'intérieur de $…$
fr  <- function(a, b) fmt_frac(a, b)                      # 12/90
pct <- function(x, d = 1) paste0(fmt(100 * x, d + 2), " %")

# ── Thème graphique ─────────────────────────────────────────────────────────
COUL_BLEU   <- "#2471a3"
COUL_ROUGE  <- "#c0392b"
COUL_ORANGE <- "#d35400"
COUL_GRIS   <- "#5596c5"

theme_set(theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 12),
        plot.subtitle = element_text(colour = "grey35", size = 10)))

virgule <- function(x) vapply(x, function(v) if (is.na(v)) NA_character_ else
  sub("^-", "−", trimws(formatC(v, format = "fg", digits = 3, decimal.mark = ","))), character(1))
axes_fr <- function() list(scale_y_continuous(labels = virgule, expand = expansion(mult = c(0, 0.06))))
axe_x_entier <- function(k) scale_x_continuous(breaks = function(l) unique(round(pretty(l))), labels = function(b) fmt_entier(b))

# ── Les urnes « fil rouge » ─────────────────────────────────────────────────
# Situation « Deux couleurs équilibrées » : 10 blanches, 10 noires, cibles 5 et 5.
eq_avec  <- nouvelle_urne(c(10, 10), c(5, 5), "avec")
eq_sans  <- nouvelle_urne(c(10, 10), c(5, 5), "sans")
# Situation « Trois couleurs » : 4 blanches, 3 noires, 3 bleues, cibles 1, 1, 1.
trois_sans <- nouvelle_urne(c(4, 3, 3), c(1, 1, 1), "sans")
trois_avec <- nouvelle_urne(c(4, 3, 3), c(1, 1, 1), "avec")
# Situations « Événement rare » et « Couleur absente »
rare    <- nouvelle_urne(c(1, 19), c(4, 6), "avec")
absente <- nouvelle_urne(c(10, 0), c(4, 1), "avec")

GRAINE <- 42

# Tableau du parcours pas à pas après r tirages (comme dans l'application)
tableau_historique <- function(v, tirages, r) {
  h <- historique_parcours(v, tirages, r)
  data.frame(Tirage = h$tirage, Couleur = COULEURS[h$couleur],
             `Billes / total avant` = fmt_frac(h$bonnes, h$total),
             `P(avant le tirage)` = fmt_v(h$p),
             `P(séquence jusqu’ici)` = fmt_v(exp(h$log_seq)), check.names = FALSE)
}

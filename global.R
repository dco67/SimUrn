# ===========================================================================
# Probabilités discrètes — explorer une urne
# global.R : moteur de calcul et mise en forme.
#
# Le manuel Quarto recopie ce fichier dans _moteur.R : toute modification du
# moteur doit y être reportée pour que les nombres du manuel restent ceux de
# l'écran.
# ===========================================================================

COULEURS <- c("Blanche", "Noire", "Bleue", "Rouge", "Verte", "Jaune", "Violette")
TEINTES  <- c("#f1f1f1", "#343a40", "#3498db", "#e74c3c", "#27ae60", "#f1c40f", "#8e44ad")

# Situations prêtes à explorer (effectifs m, cibles x, règle de tirage).
EXEMPLES <- list(
  equilibre = list(m = c(10, 10), x = c(5, 5), remise = "avec"),
  trois     = list(m = c(4, 3, 3), x = c(1, 1, 1), remise = "sans"),
  rare      = list(m = c(1, 19), x = c(4, 6), remise = "avec"),
  absente   = list(m = c(10, 0), x = c(4, 1), remise = "avec")
)

# ── Mise en forme française ─────────────────────────────────────────────────
# Virgule décimale, espace fine insécable pour les milliers. Les très petites
# valeurs sont écrites en notation scientifique (1,00 × 10⁻⁶) pour ne pas être
# confondues avec une probabilité nulle.
EXPOSANTS <- c("-" = "⁻", "0" = "⁰", "1" = "¹", "2" = "²", "3" = "³",
               "4" = "⁴", "5" = "⁵", "6" = "⁶", "7" = "⁷", "8" = "⁸", "9" = "⁹")

exposant <- function(e) paste(EXPOSANTS[strsplit(as.character(e), "")[[1]]], collapse = "")

fmt <- function(x, chiffres = 6) {
  if (length(x) == 0 || is.null(x)) return("—")
  x <- suppressWarnings(as.numeric(x[1]))
  if (is.na(x) || !is.finite(x)) return("—")
  if (x == 0) return("0")
  if (abs(x) < 1e-4) {
    e <- floor(log10(abs(x)))
    mant <- formatC(x / 10^e, format = "f", digits = 2, decimal.mark = ",")
    return(paste0(sub("^-", "−", mant), " × 10", exposant(e)))
  }
  s <- formatC(signif(x, chiffres), format = "fg", digits = chiffres,
               decimal.mark = ",", big.mark = " ")
  sub("^-", "−", trimws(s))
}

# Vecteur de nombres → vecteur de chaînes
fmt_v <- function(x, chiffres = 6) vapply(x, fmt, character(1), chiffres = chiffres)

# Entier avec séparateur de milliers
fmt_entier <- function(n) formatC(n, format = "d", big.mark = " ")

# Fraction non simplifiée « a/b », telle qu'elle se lit dans l'urne
fmt_frac <- function(num, den) paste0(fmt_entier(num), "/", fmt_entier(den))

# Nombre pour une formule MathJax : virgule protégée, puissances de 10 en TeX
latex_nombre <- function(x) {
  if (is.na(x) || !is.finite(x)) return("\\text{—}")
  if (x != 0 && abs(x) < 1e-4) {
    e <- floor(log10(abs(x)))
    mant <- formatC(x / 10^e, format = "f", digits = 2, decimal.mark = "{,}")
    return(paste0(mant, "\\times 10^{", e, "}"))
  }
  gsub(",", "{,}", gsub(" ", "\\\\,", fmt(x)))
}

# Étiquettes d'axe à la française pour les graphiques de base
etiquettes_fr <- function(at) vapply(at, function(a) sub("^-", "−",
  formatC(a, format = "fg", digits = 6, decimal.mark = ",")), character(1))

# Axe horizontal à graduations entières (nombres de billes)
axe_entiers <- function(k) {
  at <- pretty(range(k))
  at <- unique(at[at == floor(at) & at >= min(k) & at <= max(k)])
  if (length(at) < 2) at <- unique(c(min(k), max(k)))
  axis(1, at = at, labels = fmt_entier(at))
}

# ── L'urne et l'expérience ─────────────────────────────────────────────────
# m : effectifs ; x : cibles ; remise : "avec" ou "sans".
nouvelle_urne <- function(m, x, remise) {
  list(m = m, x = x, n = sum(x), N = sum(m), remise = remise, actifs = which(m > 0))
}

# Une composition est impossible si une couleur absente a une cible positive,
# ou si, sans remise, une cible dépasse l'effectif de sa couleur.
impossible <- function(v) any(v$m == 0 & v$x > 0) || (v$remise == "sans" && any(v$x > v$m))

raison_impossible <- function(v) {
  if (any(v$m == 0 & v$x > 0)) "Une couleur absente a une cible positive."
  else "Sans remise, une cible dépasse l’effectif disponible de sa couleur."
}

# Logarithme de la probabilité de la composition exacte (ordre non imposé)
log_exacte <- function(v) {
  if (impossible(v)) return(-Inf)
  if (v$remise == "sans") sum(lchoose(v$m, v$x)) - lchoose(v$N, v$n)
  else dmultinom(v$x, prob = v$m / v$N, log = TRUE)
}
exacte <- function(v) exp(log_exacte(v))

nom_loi <- function(v) {
  k <- length(v$actifs)
  if (k == 1) return("Cas dégénéré : une seule couleur présente")
  if (v$remise == "avec") { if (k == 2) "Binomiale" else "Multinomiale" }
  else { if (k == 2) "Hypergéométrique" else "Hypergéométrique multivariée" }
}

# Distribution marginale du nombre de billes de la couleur i en n tirages
marginale <- function(m, i, n, remise) {
  k <- 0:n; N <- sum(m)
  if (remise == "avec") dbinom(k, n, m[i] / N) else dhyper(k, m[i], N - m[i], n)
}

moments_marginale <- function(m, i, n, remise) {
  N <- sum(m); p <- m[i] / N
  variance <- n * p * (1 - p)
  if (remise == "sans") variance <- if (N > 1) variance * (N - n) / (N - 1) else 0
  list(esperance = n * p, variance = variance, ecart_type = sqrt(variance))
}

# ── Deux tirages successifs ────────────────────────────────────────────────
# Numérateurs et dénominateur communs des probabilités conjointes
# P(couleur i au 1er et couleur j au 2e) = num[i, j] / den.
#   Avec remise : m_i m_j / N² ;
#   Sans remise : m_i m_j / (N(N − 1)) si i ≠ j, m_i (m_i − 1) / (N(N − 1)) si i = j.
conjoint_deux <- function(m, remise) {
  N <- sum(m)
  num <- outer(m, m)
  if (remise == "sans") {
    diag(num) <- m * pmax(m - 1, 0)
    den <- N * (N - 1)
  } else den <- N^2
  list(num = num, den = den, prob = num / den)
}

# Effectifs avant le deuxième tirage, sachant que le premier a donné la couleur i
apres_premier <- function(m, i, remise) {
  a <- m
  if (remise == "sans") a[i] <- a[i] - 1
  a
}

# Résumé du cas « couleur i au 1er, couleur j au 2e »
deux_tirages <- function(m, remise, i, j) {
  N <- sum(m)
  if (remise == "sans" && N < 2) return(list(possible = FALSE, raison = "billes"))
  p1 <- m[i] / N
  if (m[i] == 0) return(list(possible = FALSE, raison = "absente", p1 = 0))
  a <- apres_premier(m, i, remise)
  list(possible = TRUE, p1 = p1, apres = a, N2 = sum(a),
       p2 = a[j] / sum(a), pjoint = p1 * a[j] / sum(a))
}

# ── Tirages pas à pas ──────────────────────────────────────────────────────
# La séquence complète est tirée au lancement (graine) puis révélée peu à peu.
preparer_parcours <- function(v, graine) {
  set.seed(as.integer(graine))
  restants <- v$m; tirages <- integer(v$n)
  for (j in seq_len(v$n)) {
    tirages[j] <- sample.int(length(restants), size = 1, prob = restants)
    if (v$remise == "sans") restants[tirages[j]] <- restants[tirages[j]] - 1
  }
  tirages
}

# Effectifs restants et billes déjà tirées après r tirages révélés
etat_parcours <- function(v, tirages, r) {
  tirees <- tabulate(tirages[seq_len(r)], nbins = length(v$m))
  restants <- if (v$remise == "sans") v$m - tirees else v$m
  list(tirees = tirees, restants = restants)
}

# Historique des r premiers tirages : composition avant chaque tirage,
# probabilité conditionnelle et probabilité cumulée de la séquence.
historique_parcours <- function(v, tirages, r) {
  restants <- v$m; log_seq <- 0
  lignes <- lapply(seq_len(r), function(j) {
    i <- tirages[j]; total <- sum(restants); bonnes <- restants[i]
    p <- bonnes / total
    log_seq <<- log_seq + log(p)
    ligne <- data.frame(tirage = j, couleur = i, bonnes = bonnes, total = total,
                        p = p, log_seq = log_seq)
    if (v$remise == "sans") restants[i] <<- restants[i] - 1
    ligne
  })
  do.call(rbind, lignes)
}

# « 7 blanches, 3 noires » : composition lisible (couleurs présentes seulement)
texte_composition <- function(comp) {
  idx <- which(comp > 0)
  if (!length(idx)) return("aucune bille")
  noms <- tolower(COULEURS[idx])
  paste(paste0(comp[idx], " ", ifelse(comp[idx] > 1, paste0(noms, "s"), noms)), collapse = ", ")
}

# Nombre d'ordres possibles pour une composition c (coefficient multinomial)
log_nb_ordres <- function(c) lfactorial(sum(c)) - sum(lfactorial(c))

# ── Simulation ─────────────────────────────────────────────────────────────
# Chaque répétition est un échantillon complet de n tirages ; un succès
# signifie que toutes les cibles sont atteintes simultanément.
simuler_urne <- function(v, B, graine) {
  set.seed(as.integer(graine))
  if (impossible(v)) return(integer(B))
  k <- length(v$m)
  if (v$remise == "avec") {
    z <- rmultinom(B, v$n, v$m / v$N)                     # k × B
    return(as.integer(colSums(z == v$x) == k))
  }
  # Sans remise : tirages hypergéométriques conditionnels, couleur par couleur.
  reste_n <- rep(v$n, B); reste_N <- v$N; ok <- rep(TRUE, B)
  for (j in seq_len(k - 1L)) {
    zj <- rhyper(B, v$m[j], reste_N - v$m[j], reste_n)
    ok <- ok & (zj == v$x[j])
    reste_n <- reste_n - zj; reste_N <- reste_N - v$m[j]
  }
  as.integer(ok & (reste_n == v$x[k]))
}

# Intervalle de confiance de Wilson à 95 % pour une proportion
wilson <- function(succes, B, niveau = 0.95) {
  z <- qnorm(1 - (1 - niveau) / 2); p <- succes / B
  denom <- 1 + z^2 / B
  centre <- (p + z^2 / (2 * B)) / denom
  demi <- z * sqrt(p * (1 - p) / B + z^2 / (4 * B^2)) / denom
  # Bornes exactes aux extrêmes : l'arrondi en virgule flottante laisserait
  # sinon une borne de l'ordre de 1e-19 au lieu de 0 (ou de 1).
  inf <- if (succes == 0) 0 else max(0, centre - demi)
  sup <- if (succes == B) 1 else min(1, centre + demi)
  c(inf = inf, sup = sup)
}

# ── Tableau HTML avec surlignage ───────────────────────────────────────────
# df : data.frame de chaînes ; classes : matrice (même dimension) de classes CSS
# pour les cellules ; entete_ligne : TRUE si la 1re colonne est un en-tête.
table_html <- function(df, classes = NULL, legende = NULL, classe_table = "table table-sm table-bordered tableau-urne") {
  entetes <- names(df)
  corps <- lapply(seq_len(nrow(df)), function(r) {
    tags$tr(lapply(seq_along(entetes), function(cc) {
      cl <- if (!is.null(classes)) classes[r, cc] else ""
      if (cc == 1) tags$th(scope = "row", class = cl, HTML(df[r, cc]))
      else tags$td(class = cl, HTML(df[r, cc]))
    }))
  })
  tags$table(class = classe_table,
    if (!is.null(legende)) tags$caption(legende),
    tags$thead(tags$tr(lapply(entetes, function(h) tags$th(scope = "col", HTML(h))))),
    tags$tbody(corps))
}

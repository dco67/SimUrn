"""
captures.py — parcourt l'application « Probabilités discrètes — explorer une
urne » avec Playwright, vérifie qu'aucune erreur n'apparaît et produit les
captures d'écran du manuel.

Usage : python3 captures.py URL DOSSIER_IMAGES
MathJax est servi depuis une copie locale (MATHJAX_DIR) si le CDN est
inaccessible ; les polices distantes sont bloquées.
"""
import os, re, sys
from playwright.sync_api import sync_playwright

URL = sys.argv[1] if len(sys.argv) > 1 else "http://127.0.0.1:7778"
OUT = sys.argv[2] if len(sys.argv) > 2 else "captures"
MATHJAX_DIR = os.environ.get("MATHJAX_DIR", "/tmp/claude-0/src/mj/package")
os.makedirs(OUT, exist_ok=True)
erreurs = []


def attendre(page, extra=0.8):
    page.wait_for_timeout(300)
    page.wait_for_function("!document.documentElement.classList.contains('shiny-busy')", timeout=60000)
    page.wait_for_timeout(int(extra * 1000))


def onglet(page, nom):
    page.locator("a[data-toggle='tab']:visible, a[data-bs-toggle='tab']:visible", has_text=nom).first.click()
    attendre(page)


def nombre(page, ident, valeur):
    page.evaluate(f"$('#{ident}').val({valeur}).trigger('change')")
    attendre(page, 0.5)


def choisir(page, ident, valeur):
    page.evaluate(f"$('#{ident}')[0].selectize.setValue('{valeur}')")
    attendre(page, 0.7)


def radio(page, nom, valeur):
    page.evaluate(f"$('input[name={nom}][value={valeur}]').prop('checked', true).trigger('change')")
    attendre(page, 0.7)


def cocher(page, ident, etat=True):
    page.evaluate(f"$('#{ident}').prop('checked', {str(etat).lower()}).trigger('change')")
    attendre(page, 0.6)


def cliquer(page, ident, extra=0.8):
    page.locator(f"#{ident}").click()
    attendre(page, extra)


def charger(page, exemple):
    choisir(page, "exemple", exemple)
    cliquer(page, "charger_exemple", 1.2)


def verifier(page, contexte):
    errs = [e for e in page.locator(".shiny-output-error:visible").all_inner_texts() if e.strip()]
    if errs:
        erreurs.append(f"{contexte} : {errs}")


def capture_zone(page, nom, selecteurs, marge=10):
    """Capture la boîte englobant plusieurs éléments visibles."""
    boites = []
    for s in selecteurs:
        loc = page.locator(s).first
        loc.scroll_into_view_if_needed()
        b = loc.bounding_box()
        if b and b["width"] > 0:
            boites.append(b)
    if not boites:
        erreurs.append(f"capture {nom} : aucun élément")
        return
    page.wait_for_timeout(300)
    r = page.evaluate("""(sels) => { let x1=1e9,y1=1e9,x2=-1e9,y2=-1e9;
        for (const s of sels) { const e = document.querySelector(s); if (!e) continue;
          const nodes = getComputedStyle(e).display === 'contents' ? e.children : [e];
          for (const n of nodes) { const b = n.getBoundingClientRect(); if (b.width === 0) continue;
            x1=Math.min(x1,b.left); y1=Math.min(y1,b.top); x2=Math.max(x2,b.right); y2=Math.max(y2,b.bottom); } }
        return {x: x1 + window.scrollX, y: y1 + window.scrollY, w: x2 - x1, h: y2 - y1}; }""", selecteurs)
    chemin = os.path.join(OUT, nom + ".png")
    page.screenshot(path=chemin, full_page=True,
                    clip={"x": max(0, r["x"] - marge), "y": max(0, r["y"] - marge),
                          "width": r["w"] + 2 * marge, "height": r["h"] + 2 * marge})
    print("capture", chemin)


def capture_page(page, nom):
    chemin = os.path.join(OUT, nom + ".png")
    page.screenshot(path=chemin)
    print("capture", chemin)


with sync_playwright() as p:
    nav = p.chromium.launch()
    page = nav.new_page(viewport={"width": 1440, "height": 1000}, device_scale_factor=1.5)
    page.on("pageerror", lambda e: erreurs.append("pageerror : " + str(e)))
    page.route(re.compile(r"https://fonts\.(googleapis|gstatic)\.com/.*"), lambda r: r.abort())

    def servir_mathjax(route):
        rel = re.sub(r"^https://[^/]+/(mathjax/)?(latest|[0-9.]+)/", "", route.request.url).split("?")[0]
        chemin = os.path.join(MATHJAX_DIR, rel)
        route.fulfill(path=chemin) if os.path.exists(chemin) else route.abort()
    page.route(re.compile(r"https://(mathjax\.rstudio\.com|cdn\.jsdelivr\.net/npm/mathjax@[^/]+|cdnjs\.cloudflare\.com/ajax/libs/mathjax/[^/]+)/.*"), servir_mathjax)

    page.goto(URL); attendre(page, 3)

    # ── Barre latérale et introduction ─────────────────────────────
    verifier(page, "Accueil")
    capture_page(page, "app-accueil")
    capture_zone(page, "app-barre", [".well"])
    onglet(page, "Théorie"); attendre(page, 1.5)
    capture_zone(page, "app-theorie", [".tab-pane.active .tab-pane.active"])

    # ── Composition exacte : deux couleurs avec et sans remise ─────
    onglet(page, "Calculs"); onglet(page, "Composition exacte"); attendre(page, 1.5)
    verifier(page, "Composition exacte")
    capture_zone(page, "app-composition-avec", ["#calcul", "#composition", "#distribution"])
    radio(page, "remise", "sans"); attendre(page, 1.5)
    capture_zone(page, "app-composition-sans", ["#calcul"])
    # Trois couleurs (situation prête)
    charger(page, "trois"); attendre(page, 1.5)
    verifier(page, "Trois couleurs")
    capture_zone(page, "app-composition-trois", ["#calcul", "#composition", "#distribution"])
    # Couleur absente
    charger(page, "absente"); attendre(page, 1.2)
    capture_zone(page, "app-composition-absente", ["#calcul"])

    # ── Probabilités cumulées ──────────────────────────────────────
    charger(page, "equilibre")
    onglet(page, "Probabilités cumulées"); attendre(page, 1.5)
    choisir(page, "relation_cumul", "plus"); nombre(page, "seuil_cumul", 4); attendre(page, 1.2)
    verifier(page, "Cumul")
    capture_zone(page, "app-cumul-auplus4", ["#resultat_cumul", "#graphique_cumul"])
    choisir(page, "relation_cumul", "entre"); nombre(page, "seuil_cumul", 4); nombre(page, "borne_sup", 6); attendre(page, 1.2)
    capture_zone(page, "app-cumul-entre", ["#resultat_cumul", "#graphique_cumul"])
    nombre(page, "borne_sup", 2); attendre(page, 0.8)
    if "borne supérieure doit" not in page.locator("body").inner_text():
        erreurs.append("Cumul : message de borne absent")

    # ── Comparer les tirages ───────────────────────────────────────
    onglet(page, "Comparer les tirages"); attendre(page, 1.2)
    verifier(page, "Comparer 10")
    capture_zone(page, "app-comparer-10", ["#resume_compare", "#graphique_compare", "#stats_compare"])
    nombre(page, "n_compare", 20); attendre(page, 1)
    verifier(page, "Comparer 20")
    capture_zone(page, "app-comparer-20", ["#graphique_compare", "#stats_compare"])
    nombre(page, "n_compare", 21)
    if "plus petit de la taille" not in page.locator("body").inner_text():
        erreurs.append("Comparer : message n > N absent")

    # ── Probabilité conditionnelle : trois couleurs, sans remise ───
    charger(page, "trois")
    onglet(page, "Tirages successifs"); onglet(page, "Probabilité conditionnelle"); attendre(page, 1.5)
    choisir(page, "premiere_cond", "Blanche"); choisir(page, "seconde_cond", "Noire"); attendre(page, 1.5)
    verifier(page, "Conditionnelle trois sans")
    capture_zone(page, "app-cond-resultat", ["#resultat_cond"])
    capture_zone(page, "app-cond-table", ["#table_cond"])
    capture_zone(page, "app-cond-arbre", ["#arbre_cond"])
    capture_zone(page, "app-cond-joint", ["#table_joint"])
    capture_zone(page, "app-cond-bayes", ["#resultat_bayes", "#table_bayes"])
    # Même urne, avec remise
    radio(page, "remise", "avec"); attendre(page, 1.5)
    verifier(page, "Conditionnelle trois avec")
    capture_zone(page, "app-cond-joint-avec", ["#table_joint"])
    capture_zone(page, "app-cond-bayes-avec", ["#table_bayes"])
    # Décimales seules
    radio(page, "remise", "sans"); cocher(page, "fractions_cond", False); attendre(page, 1)
    verifier(page, "Conditionnelle sans fractions")
    cocher(page, "fractions_cond", True)
    # Couleur absente au premier tirage
    nombre(page, "nb_couleurs", 4); attendre(page, 1)
    choisir(page, "premiere_cond", "Rouge"); attendre(page, 1)
    verifier(page, "Conditionnelle couleur absente")
    if "absente" not in page.locator("#resultat_cond").inner_text():
        erreurs.append("Conditionnelle : message couleur absente manquant")
    nombre(page, "nb_couleurs", 3)

    # ── Tirages pas à pas : deux couleurs, sans remise ─────────────
    charger(page, "equilibre"); radio(page, "remise", "sans")
    onglet(page, "Tirages pas à pas"); attendre(page, 1)
    cliquer(page, "commencer_pas", 1)
    verifier(page, "Pas à pas début")
    capture_zone(page, "app-pas-debut", ["#etat_pas", "#urne_pas", "#prob_pas"])
    for _ in range(3):
        cliquer(page, "suivant_pas", 0.6)
    verifier(page, "Pas à pas 3")
    capture_zone(page, "app-pas-3", ["#urne_pas", "#prob_pas"])
    capture_zone(page, "app-pas-3-historique", ["#sequence_pas", "#historique_pas"])
    cliquer(page, "tout_pas", 1)
    verifier(page, "Pas à pas fin")
    capture_zone(page, "app-pas-fin", ["#sequence_pas", "#historique_pas"])
    # Avec remise
    radio(page, "remise", "avec")
    if "Les paramètres ont changé" not in page.locator("#etat_pas").inner_text():
        erreurs.append("Pas à pas : avertissement de changement absent")
    cliquer(page, "commencer_pas", 1)
    for _ in range(3):
        cliquer(page, "suivant_pas", 0.6)
    capture_zone(page, "app-pas-avec-3", ["#prob_pas", "#historique_pas"])
    # Message d'erreur : plus de 100 tirages
    nombre(page, "cible1", 60); nombre(page, "cible2", 60)
    cliquer(page, "commencer_pas", 1)
    if "limitez l’échantillon à 100" not in page.locator("#message_pas").inner_text():
        erreurs.append("Pas à pas : message > 100 tirages absent")
    charger(page, "equilibre")

    # ── Simulation ─────────────────────────────────────────────────
    onglet(page, "Simulation"); attendre(page, 1)
    if "Lancer la simulation" not in page.locator("#resultat_sim").inner_text():
        erreurs.append("Simulation : message initial absent")
    cliquer(page, "simuler", 3)
    verifier(page, "Simulation équilibre")
    capture_zone(page, "app-simulation", ["#resultat_sim", "#convergence"])
    cocher(page, "echelle_log", True); attendre(page, 1.5)
    capture_zone(page, "app-simulation-log", ["#convergence"])
    cocher(page, "echelle_log", False)
    charger(page, "rare"); onglet(page, "Simulation")
    nombre(page, "essais", 1000); cliquer(page, "simuler", 2)
    verifier(page, "Simulation rare")
    capture_zone(page, "app-simulation-rare", ["#resultat_sim"])
    charger(page, "absente"); onglet(page, "Simulation"); cliquer(page, "simuler", 2)
    verifier(page, "Simulation absente")
    capture_zone(page, "app-simulation-absente", ["#resultat_sim"])

    # ── Cas limites ────────────────────────────────────────────────
    charger(page, "equilibre")
    nombre(page, "nb_couleurs", 7); nombre(page, "effectif7", 5); nombre(page, "nb_couleurs", 2)
    onglet(page, "Calculs"); onglet(page, "Composition exacte")
    verifier(page, "Sept couleurs puis deux")
    nombre(page, "effectif1", 0); nombre(page, "effectif2", 0)
    if "au moins une bille" not in page.locator("body").inner_text():
        erreurs.append("Urne vide : message absent")
    nav.close()

print("\n=== ERREURS ===" if erreurs else "\n=== Aucune erreur ===")
for e in erreurs:
    print(" -", e)

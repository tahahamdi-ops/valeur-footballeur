# =====================================================================
# Projet  : Analyse Exploratoire de Données & Data Storytelling
# Thème   : Qu'est-ce qui explique la valeur marchande d'un footballeur ?
# Source  : transfermarkt.com (effectifs des 5 grands championnats)
# Usage   : ouvrir R à la RACINE du projet puis source("analyse_transfermarkt.R")
# v4      : analyse sur PLUSIEURS saisons (modèle sur toutes les saisons, erreurs
#           standard groupées par club, contrôle de la saison, stabilité par saison)
# Sorties : data/transfermarkt_joueurs.csv, data/transfermarkt_performances.csv,
#           poster/figures/*.png, poster/resultats.tex, poster/table_desc.tex,
#           discours_oral.md (discours + questions probables, chiffres remplis)
# =====================================================================


# ---- 0. Paramètres --------------------------------------------------
SAISON      <- 2026   # année de DÉBUT de la dernière saison (2026 = saison 2026/27)
NB_SAISONS  <- 3      # nombre de saisons étudiées (2024/25, 2025/26, 2026/27)
PAUSE       <- 3       # secondes entre deux requêtes (politesse envers le site)
MODE_TEST   <- FALSE # TRUE = 1 championnat, 2 clubs (pour tester le scraping)
FICHIER_CSV <- "data/transfermarkt_joueurs_saisons.csv"   # cache / plan B
# Performances : on utilise la dernière saison COMPLÈTE (la saison en cours
# n'a que quelques matchs en novembre) pour expliquer la valeur actuelle.
SAISON_PERF  <- SAISON - 1
FICHIER_PERF <- "data/transfermarkt_performances_saisons.csv"
# Saisons étudiées ; pour chacune, la valeur est expliquée par les performances
# de la saison d'avant (s - 1).
SAISONS <- (SAISON - NB_SAISONS + 1):SAISON
if (MODE_TEST) SAISONS <- SAISON
BASE        <- "https://www.transfermarkt.com"
UA          <- paste("Mozilla/5.0 (Windows NT 10.0; Win64; x64)",
                     "AppleWebKit/537.36 (KHTML, like Gecko)",
                     "Chrome/124.0 Safari/537.36")

# ---- 1. Packages (installés automatiquement si absents) -------------
pkgs <- c("tidyverse", "rvest", "httr2", "broom", "scales", "knitr",
          "sandwich", "lmtest")
manquants <- setdiff(pkgs, rownames(installed.packages()))
if (length(manquants) > 0) install.packages(manquants)
invisible(lapply(pkgs, library, character.only = TRUE))

# Championnats à collecter (nécessite tibble, chargé avec le tidyverse)
LIGUES <- tribble(
  ~championnat,     ~slug,            ~code,
  "Premier League", "premier-league", "GB1",
  "La Liga",        "laliga",         "ES1",
  "Serie A",        "serie-a",        "IT1",
  "Bundesliga",     "bundesliga",     "L1",
  "Ligue 1",        "ligue-1",        "FR1"
)

dir.create("data/cache",          recursive = TRUE, showWarnings = FALSE)
dir.create("poster/figures",      recursive = TRUE, showWarnings = FALSE)


# ---- 2. Fonctions de scraping ---------------------------------------

# Télécharge une page ; renvoie NULL (au lieu de planter) en cas d'échec
lire_page <- function(url) {
  Sys.sleep(PAUSE)
  tryCatch({
    resp <- request(url) |>
      req_user_agent(UA) |>
      req_retry(max_tries = 3) |>
      req_perform()
    read_html(resp_body_string(resp))
  }, error = function(e) {
    message("Échec : ", url, " -> ", conditionMessage(e))
    NULL
  })
}

# Liste des clubs d'un championnat (identifiant + slug présents dans les liens)
extraire_clubs <- function(code, slug, saison = SAISON) {
  url  <- paste0(BASE, "/", slug, "/startseite/wettbewerb/", code,
                 "?saison_id=", saison)
  page <- lire_page(url)
  if (is.null(page)) return(tibble())
  liens <- page |>
    html_elements("table.items td.hauptlink a") |>
    html_attr("href")
  liens <- unique(liens[str_detect(liens, "/startseite/verein/")])
  tibble(
    club_id  = str_match(liens, "/verein/(\\d+)")[, 2],
    club_slug = str_match(liens, "^/([^/]+)/")[, 2]
  )
}

# Convertit "€45.00m", "€800k", "€1.20bn" en euros (numérique)
parse_valeur <- function(x) {
  x      <- str_to_lower(str_remove_all(x, "[€\\s]"))   # "€45.00M" -> "45.00m"
  x[x %in% c("-", "")] <- NA                            # pas de valeur marchande
  nombre <- parse_number(x)
  case_when(
    str_detect(x, "bn$") ~ nombre * 1e9,
    str_detect(x, "m$")  ~ nombre * 1e6,
    str_detect(x, "k$")  ~ nombre * 1e3,
    TRUE                 ~ NA_real_
  )
}

# Extrait les variables d'UNE ligne du tableau d'effectif
extraire_ligne <- function(ligne) {
  cellules <- ligne |> html_elements("td.zentriert") |> html_text2()
  texte    <- paste(cellules, collapse = " | ")
  age      <- str_match(texte, "\\((\\d{2})\\)")
  taille   <- str_match(texte, "(\\d),(\\d{2})\\s?m")
  tibble(
    joueur      = ligne |> html_element("td.hauptlink a") |> html_text2(),
    poste       = ligne |> html_element("td.posrela table.inline-table tr:nth-child(2) td") |>
                    html_text2(),
    age         = as.numeric(age[, 2]),
    taille      = as.numeric(taille[, 2]) + as.numeric(taille[, 3]) / 100,
    nationalite = ligne |> html_element("td.zentriert img.flaggenrahmen") |>
                    html_attr("title"),
    valeur_txt  = ligne |> html_element("td.rechts.hauptlink") |> html_text2()
  )
}

# Effectif complet d'un club (avec cache disque : reprise possible si coupure)
extraire_effectif <- function(club_id, club_slug, championnat, saison = SAISON) {
  cache <- file.path("data/cache", paste0(club_id, "_", saison, ".rds"))
  if (file.exists(cache)) return(readRDS(cache))

  url  <- paste0(BASE, "/", club_slug, "/kader/verein/", club_id,
                 "/saison_id/", saison, "/plus/1")
  page <- lire_page(url)
  if (is.null(page)) return(tibble())

  lignes <- page |> html_elements("table.items > tbody > tr")
  classes <- html_attr(lignes, "class")
  lignes <- lignes[str_detect(replace_na(classes, ""), "odd|even")]

  res <- lignes |>
    map(extraire_ligne) |>
    list_rbind() |>
    mutate(club = str_to_title(str_replace_all(club_slug, "-", " ")),
           championnat = championnat)
  saveRDS(res, cache)
  res
}

collecter <- function() {
  ligues <- if (MODE_TEST) slice(LIGUES, 1) else LIGUES

  brut <- SAISONS |>
    map(\(s) {
      clubs <- ligues |>
        pmap(\(championnat, slug, code) {
          extraire_clubs(code, slug, s) |> mutate(championnat = championnat)
        }) |>
        list_rbind()
      if (MODE_TEST) clubs <- slice_head(clubs, n = 2)
      message("Saison ", s, " : ", nrow(clubs), " clubs à collecter...")
      clubs |>
        pmap(\(club_id, club_slug, championnat) {
          message("  ", s, " -> ", club_slug)
          extraire_effectif(club_id, club_slug, championnat, s)
        }) |>
        list_rbind() |>
        mutate(saison = s)
    }) |>
    list_rbind()

  # Contrôles de validité du scraping
  stopifnot(nrow(brut) > 0,
            all(c("joueur", "poste", "age", "valeur_txt") %in% names(brut)))
  if (mean(is.na(brut$valeur_txt)) > 0.5)
    warning("Plus de 50 % de valeurs manquantes : les sélecteurs CSS ont peut-être changé.")
  brut
}


# ---- 2b. Performances de la saison précédente -----------------------

# "1.234'" -> 1234 ; "-" ou vide -> 0
parse_entier <- function(x) {
  x <- str_remove_all(x, "[.'’\\s]")
  x[is.na(x) | x %in% c("-", "")] <- "0"
  suppressWarnings(as.numeric(x))
}

# Une ligne du tableau "leistungsdaten" (page performances d'un club).
# On lit depuis la FIN de la ligne (minutes = dernière colonne), ce qui reste
# valable même si les colonnes de gauche changent :
#   ... | matchs | buts | passes | jaunes | 2e jaune | rouges |
#       entrées | sorties | points/match | minutes
extraire_ligne_perf <- function(ligne) {
  # Toutes les cellules "td" : la colonne des minutes n'est pas une "td.zentriert"
  cellules <- ligne |> html_elements("td") |> html_text2()
  i_min <- suppressWarnings(max(which(str_detect(cellules, "['’]$"))))
  ok    <- is.finite(i_min) && i_min >= 10
  tibble(
    joueur  = ligne |> html_element("td.hauptlink a") |> html_text2(),
    matchs  = if (ok) parse_entier(cellules[i_min - 9]) else NA_real_,
    buts    = if (ok) parse_entier(cellules[i_min - 8]) else NA_real_,
    passes  = if (ok) parse_entier(cellules[i_min - 7]) else NA_real_,
    minutes = if (ok) parse_entier(cellules[i_min])     else NA_real_
  )
}

extraire_perf_club <- function(club_id, club_slug, saison_perf = SAISON_PERF) {
  cache <- file.path("data/cache", paste0("perf_", club_id, "_", saison_perf, ".rds"))
  if (file.exists(cache)) return(readRDS(cache))

  url  <- paste0(BASE, "/", club_slug, "/leistungsdaten/verein/", club_id,
                 "/reldata/%26", saison_perf, "/plus/1")
  page <- lire_page(url)
  if (is.null(page)) return(tibble())

  lignes  <- page |> html_elements("table.items > tbody > tr")
  classes <- html_attr(lignes, "class")
  lignes  <- lignes[str_detect(replace_na(classes, ""), "odd|even")]

  res <- lignes |> map(extraire_ligne_perf) |> list_rbind()
  # On ne met en cache que si les minutes ont bien été lues
  if (nrow(res) > 0 && mean(!is.na(res$minutes)) > 0.3) saveRDS(res, cache)
  res
}

collecter_perf <- function() {
  ligues <- if (MODE_TEST) slice(LIGUES, 1) else LIGUES

  perf_brut <- SAISONS |>
    map(\(s) {
      sp <- s - 1                       # saison des performances
      clubs <- ligues |>
        pmap(\(championnat, slug, code) extraire_clubs(code, slug, sp)) |>
        list_rbind() |>
        distinct(club_id, .keep_all = TRUE)
      if (MODE_TEST) clubs <- slice_head(clubs, n = 2)
      message("Performances ", sp, " (pour la saison ", s, ") : ",
              nrow(clubs), " clubs...")
      clubs |>
        pmap(\(club_id, club_slug) {
          message("  ", sp, " -> ", club_slug)
          extraire_perf_club(club_id, club_slug, sp)
        }) |>
        list_rbind() |>
        mutate(saison = s)              # saison de valeur que ces performances expliquent
    }) |>
    list_rbind()

  # Contrôles de validité : colonnes décalées = chiffres incohérents
  stopifnot(nrow(perf_brut) > 0)
  if (mean(is.na(perf_brut$minutes)) > 0.6)
    warning("Beaucoup de minutes manquantes : sélecteurs ou URL à revoir.")
  incoherent <- mean(perf_brut$minutes > perf_brut$matchs * 130 |
                     perf_brut$buts > perf_brut$matchs * 4, na.rm = TRUE)
  if (isTRUE(incoherent > 0.05))
    warning("Plus de 5 % de lignes incohérentes : les colonnes sont peut-être décalées.")
  perf_brut
}


# ---- 3. Collecte (ou lecture du cache CSV) --------------------------
if (file.exists(FICHIER_CSV) && !MODE_TEST) {
  message("Lecture du fichier local : ", FICHIER_CSV)
  brut <- read_csv(FICHIER_CSV, show_col_types = FALSE)
  if (!all(SAISONS %in% brut$saison))
    stop("Le CSV ne contient pas toutes les saisons demandées : supprimez-le puis relancez ",
         "(le dossier data/cache évite de tout retélécharger).", call. = FALSE)
} else {
  brut <- collecter()
  if (!MODE_TEST) write_csv(brut, FICHIER_CSV)
}
glimpse(brut)

# Performances (saison précédente)
if (file.exists(FICHIER_PERF) && !MODE_TEST) {
  message("Lecture du fichier local : ", FICHIER_PERF)
  perf_brut <- read_csv(FICHIER_PERF, show_col_types = FALSE)
  if (!all(SAISONS %in% perf_brut$saison))
    stop("Le CSV des performances ne contient pas toutes les saisons demandées : ",
         "supprimez-le puis relancez.", call. = FALSE)
} else {
  perf_brut <- collecter_perf()
  if (!MODE_TEST) write_csv(perf_brut, FICHIER_PERF)
}

# Un joueur ayant changé de club en cours de saison apparaît plusieurs fois :
# on additionne ses lignes. (Homonymes : cas rare, ignoré.)
perf <- perf_brut |>
  mutate(joueur = str_squish(joueur)) |>
  group_by(saison, joueur) |>
  summarise(across(c(matchs, buts, passes, minutes), \(x) sum(x, na.rm = TRUE)),
            .groups = "drop")


# ---- 4. Nettoyage ----------------------------------------------------
joueurs <- brut |>
  mutate(
    valeur   = parse_valeur(valeur_txt),
    valeur_m = valeur / 1e6,                      # valeur en millions d'euros
    poste_groupe = case_when(
      str_detect(poste, "Goalkeeper")            ~ "Gardien",
      str_detect(poste, "Back")                  ~ "Défenseur",
      str_detect(poste, "Midfield")              ~ "Milieu",
      str_detect(poste, "Winger|Forward|Striker") ~ "Attaquant",
      TRUE                                       ~ NA_character_
    )
  )

n_avant <- nrow(joueurs)

joueurs <- joueurs |>
  filter(!is.na(valeur_m), valeur_m > 0,          # valeur manquante ou nulle
         !is.na(poste_groupe),
         between(age, 15, 45)) |>                 # âges aberrants
  mutate(
    joueur       = str_squish(joueur),            # supprime espaces parasites
    log_valeur   = log(valeur_m),                 # distribution très asymétrique
    poste_groupe = factor(poste_groupe,
                          levels = c("Défenseur", "Gardien", "Milieu", "Attaquant")),
    championnat  = factor(championnat),
    taille_dm    = taille * 10,                   # taille en décimètres (+1 = +10 cm)
    saison_f     = factor(saison)                 # contrôle : les valeurs évoluent
  )

# Référence = Ligue 1 si elle est présente (absente en MODE_TEST)
if ("Ligue 1" %in% levels(joueurs$championnat)) {
  joueurs$championnat <- relevel(joueurs$championnat, ref = "Ligue 1")
}

message(n_avant - nrow(joueurs), " lignes écartées sur ", n_avant,
        " (valeur/poste/âge manquants ou aberrants)")

# Jointure avec les performances de la saison précédente.
# Les joueurs absents (arrivés d'un autre championnat, jeunes, 0 minute) n'ont
# pas de statistiques : on met 0 et on garde un indicateur "stats_connues".
joueurs <- joueurs |>
  left_join(perf, by = c("saison", "joueur")) |>
  mutate(
    across(c(matchs, buts, passes, minutes), \(x) replace_na(x, 0)),
    stats_connues = minutes > 0,
    contrib   = if_else(poste_groupe == "Gardien", 0, buts + passes),  # buts + passes décisives
    minutes_k = minutes / 1000
  )
# Toutes les saisons (pour les modèles) / dernière saison seule (descriptif, tests,
# figures 1 et 2 : évite de compter plusieurs fois le même joueur)
joueurs_all <- joueurs
joueurs     <- filter(joueurs_all, saison == SAISON)
couverture_stats <- mean(joueurs$stats_connues)
message(round(100 * couverture_stats), " % des joueurs de la saison ", SAISON,
        " ont des statistiques de la saison ", SAISON_PERF)
if (couverture_stats < 0.4)
  warning("Moins de 40 % de joueurs appariés : vérifier la collecte des performances.")

# En mode test : on vérifie la collecte et le nettoyage, puis on s'arrête
# (2 clubs ne suffisent pas pour les tests et la régression).
if (MODE_TEST) {
  print(joueurs |> select(joueur, poste_groupe, age, valeur_m, matchs, minutes,
                          buts, passes, stats_connues, club))
  stop("MODE_TEST : collecte et nettoyage OK. Passez MODE_TEST <- FALSE pour le run complet.",
       call. = FALSE)
}

stopifnot("Il faut au moins 2 saisons : mettez NB_SAISONS >= 2." = length(SAISONS) >= 2)

# Contrôles propres aux plusieurs saisons : le site doit renvoyer les valeurs et les
# âges DE CHAQUE SAISON (pas ceux d'aujourd'hui).
suivi <- joueurs_all |>
  group_by(joueur) |>
  filter(n_distinct(saison) > 1) |>
  summarise(valeur_identique = n_distinct(valeur_m) == 1,
            ecart_age = median(diff(age[order(saison)])), .groups = "drop")
if (nrow(suivi) > 0 && mean(suivi$valeur_identique) > 0.8)
  warning("Plus de 80 % des joueurs ont la même valeur d'une saison à l'autre : ",
          "le site renvoie peut-être la valeur ACTUELLE. Vérifiez quelques joueurs à la main.")
if (nrow(suivi) > 0 && isTRUE(abs(median(suivi$ecart_age, na.rm = TRUE) - 1) > 0.5))
  warning("L'âge n'augmente pas de 1 an par saison : âges non mis à jour par saison ?")
message(nrow(joueurs_all), " observations joueur-saison sur ", length(SAISONS), " saisons.")

# Les très fortes valeurs sont réelles (stars) : on les conserve,
# mais on travaille en échelle logarithmique pour limiter leur influence.
q_log <- quantile(joueurs$log_valeur, c(.25, .75))
n_extremes <- sum(joueurs$log_valeur > q_log[2] + 1.5 * diff(q_log))
message(n_extremes, " valeurs extrêmes (règle IQR sur le log), conservées.")


# ---- 5. Statistiques descriptives -----------------------------------
desc_poste <- joueurs |>
  group_by(poste_groupe) |>
  summarise(n = n(),
            moyenne    = mean(valeur_m),
            mediane    = median(valeur_m),
            ecart_type = sd(valeur_m),
            q1 = quantile(valeur_m, .25),
            q3 = quantile(valeur_m, .75),
            .groups = "drop")
print(desc_poste)

desc_ligue <- joueurs |>
  group_by(championnat) |>
  summarise(n = n(), mediane = median(valeur_m), moyenne = mean(valeur_m),
            .groups = "drop")
print(desc_ligue)

# Test : la valeur diffère-t-elle selon le poste ? (non paramétrique,
# car la distribution brute est très asymétrique)
kw <- kruskal.test(log_valeur ~ poste_groupe, data = joueurs)
print(kw)


# ---- 6. Modèle : régression linéaire sur le log de la valeur --------
#   Modèle de base : ln(V) = b0 + b1*age + b2*age^2 + b3*taille + poste + championnat
#   Modèle complet : + minutes jouées + (buts + passes) de la saison précédente
modele_df <- joueurs_all |> drop_na(taille_dm)      # TOUTES les saisons

# Erreurs standard groupées par club : les joueurs d'un même club (et un joueur qui
# reste plusieurs saisons) ne sont pas indépendants ; sans ce groupement, les
# intervalles de confiance seraient trop étroits.
coefs_cluster <- function(m, groupe) {
  vc   <- sandwich::vcovCL(m, cluster = groupe, type = "HC1")
  est  <- unname(coef(m))
  se   <- unname(sqrt(diag(vc)))
  g    <- n_distinct(groupe)
  tval <- est / se
  tibble(term = names(coef(m)), estimate = est, std.error = se, statistic = tval,
         p.value   = 2 * pt(abs(tval), df = g - 1, lower.tail = FALSE),
         conf.low  = est - qt(.975, g - 1) * se,
         conf.high = est + qt(.975, g - 1) * se)
}

# La saison est une variable de contrôle (les valeurs évoluent d'une saison à l'autre)
f_base <- paste("log_valeur ~ age + I(age^2) + taille_dm + poste_groupe + championnat",
                "+ saison_f")
f_perf <- paste(f_base, "+ minutes_k + contrib + stats_connues")
modele_base <- lm(as.formula(f_base), data = modele_df)
modele      <- lm(as.formula(f_perf), data = modele_df)
print(summary(modele))

# Les performances apportent-elles quelque chose ? Test F entre modèles emboîtés,
# avec erreurs groupées par club.
wt    <- lmtest::waldtest(modele_base, modele,
                          vcov = \(x) sandwich::vcovCL(x, cluster = modele_df$club,
                                                       type = "HC1"))
print(wt)
aov_p <- wt$`Pr(>F)`[2]

coefs   <- coefs_cluster(modele, modele_df$club)
r2      <- glance(modele)
r2_base <- glance(modele_base)
message("R2 : ", round(r2_base$r.squared, 3), " (base) -> ", round(r2$r.squared, 3),
        " (avec performances)")

# Sommet de la parabole -b1 / (2 b2) :
#  - modèle de base : pic de valeur sans tenir compte des performances (cohérent
#    avec la courbe brute de la figure 1) ;
#  - modèle complet : pic "à minutes et performances égales".
b_base       <- coef(modele_base)
age_pic      <- unname(-b_base["age"] / (2 * b_base["I(age^2)"]))
b_perf       <- coef(modele)
age_pic_perf <- unname(-b_perf["age"] / (2 * b_perf["I(age^2)"]))
message("Âge du pic de valeur : ", round(age_pic, 1), " ans (modèle de base), ",
        round(age_pic_perf, 1), " ans (à performances égales)")

# Effets en % : exp(coef) - 1 (interprétation multiplicative du modèle log)
# (stats_connues est une variable de contrôle : non affichée)
effets <- coefs |>
  filter(str_detect(term, "^poste_groupe|^championnat|^taille_dm|^minutes_k|^contrib")) |>
  mutate(
    variable = case_when(
      str_detect(term, "^poste")        ~ "Poste (réf. : défenseur)",
      str_detect(term, "^championnat")  ~ "Championnat (réf. : Ligue 1)",
      str_detect(term, "^minutes|^contrib") ~ "Performances (saison préc.)",
      TRUE                              ~ "Morphologie"
    ),
    libelle = case_when(
      term == "taille_dm" ~ "Taille (+10 cm)",
      term == "minutes_k" ~ "Minutes (+1000)",
      term == "contrib"   ~ "Buts+passes (+5)",
      TRUE ~ str_remove(term, "^poste_groupe|^championnat")
    ),
    facteur = if_else(term == "contrib", 5, 1),      # effet pour +5 buts+passes
    effet = 100 * (exp(estimate  * facteur) - 1),
    bas   = 100 * (exp(conf.low  * facteur) - 1),
    haut  = 100 * (exp(conf.high * facteur) - 1)
  )

# Plus gros effet parmi poste et championnat (pour le texte du poster)
plus_gros <- effets |>
  filter(str_detect(variable, "^Poste|^Championnat")) |>
  slice_max(abs(estimate), n = 1, with_ties = FALSE)
p_taille <- coefs$p.value[coefs$term == "taille_dm"]

# Stabilité : le même modèle est estimé séparément pour chaque saison.
formule_perf <- as.formula(paste("log_valeur ~ age + I(age^2) + taille_dm + poste_groupe",
                                 "+ championnat + minutes_k + contrib + stats_connues"))
par_saison <- split(modele_df, modele_df$saison) |>
  imap(\(d, s) {
    m <- lm(formule_perf, data = d)
    b <- coef(m)
    coefs_cluster(m, d$club) |>
      mutate(saison  = as.integer(s),
             age_pic = unname(-b["age"] / (2 * b["I(age^2)"])),
             r2      = glance(m)$r.squared)
  }) |>
  list_rbind()
resume_saison <- par_saison |> distinct(saison, age_pic, r2)
pl_saison <- par_saison |>
  filter(term == "championnatPremier League") |>
  mutate(effet = 100 * (exp(estimate) - 1))
med_saison <- joueurs_all |>
  group_by(saison) |>
  summarise(med = median(valeur_m), .groups = "drop")
print(resume_saison)
print(pl_saison |> select(saison, effet))

# Diagnostic des résidus (non affiché sur le poster, utile pour l'oral)
diag_df <- tibble(ajuste = fitted(modele), residu = resid(modele))
p_diag <- ggplot(diag_df, aes(ajuste, residu)) +
  geom_point(alpha = .25) + geom_hline(yintercept = 0, colour = "red") +
  labs(title = "Résidus vs valeurs ajustées", x = "Valeurs ajustées (log)", y = "Résidus") +
  theme_minimal(base_size = 14)
ggsave("poster/figures/diagnostic_residus.png", p_diag, width = 7, height = 5, dpi = 150)


# ---- 7. Graphiques (ggplot2) -----------------------------------------
theme_poster <- theme_minimal(base_size = 26) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom",
        panel.grid.minor = element_blank())
palette <- scale_colour_brewer(palette = "Dark2")

# Figure 1 : valeur selon l'âge, par poste
fig1 <- ggplot(joueurs, aes(age, valeur_m, colour = poste_groupe)) +
  geom_point(alpha = .15, size = 1.2) +
  geom_smooth(method = "loess", se = TRUE, linewidth = 1.6, formula = y ~ x) +
  scale_y_log10(labels = label_number(suffix = " M€")) +
  palette +
  labs(title = paste0("La valeur culmine vers ", round(age_pic), " ans"),
       subtitle = "Courbes lissées par poste, échelle logarithmique",
       x = "Âge (ans)", y = "Valeur marchande", colour = NULL) +
  theme_poster
ggsave("poster/figures/fig1_age_valeur.png", fig1, width = 12, height = 6.5, dpi = 200)

# Figure 2 : distribution de la valeur par poste
fig2 <- ggplot(joueurs, aes(poste_groupe, valeur_m, fill = poste_groupe)) +
  geom_boxplot(outlier.alpha = .25, show.legend = FALSE) +
  scale_y_log10(labels = label_number(suffix = " M€")) +
  scale_fill_brewer(palette = "Dark2") +
  labs(title = "Des écarts de valeur marqués selon le poste",
       subtitle = "Médiane, quartiles et valeurs extrêmes (échelle log)",
       x = "Poste", y = "Valeur marchande") +
  theme_poster
ggsave("poster/figures/fig2_poste_boxplot.png", fig2, width = 12, height = 6.5, dpi = 200)

# Figure 3 : effets estimés du modèle (en %)
fig3 <- ggplot(effets, aes(effet, reorder(libelle, effet), colour = variable)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = bas, xmax = haut), linewidth = 1.2, size = 1) +
  facet_grid(variable ~ ., scales = "free_y", space = "free_y") +
  scale_colour_brewer(palette = "Dark2") +
  labs(title = "Effet estimé sur la valeur, à âge égal",
       subtitle = "Variation en % (IC à 95 %), toutes choses égales par ailleurs",
       x = "Variation de la valeur (%)", y = NULL) +
  theme_poster + theme(legend.position = "none", text = element_text(size = 22),
                       strip.text.y = element_text(angle = 0, hjust = 0))
ggsave("poster/figures/fig3_effets_modele.png", fig3, width = 12, height = 7, dpi = 200)


# Figure 4 : stabilité des effets d'une saison à l'autre
effets_saison <- par_saison |>
  filter(term %in% c("championnatPremier League", "poste_groupeGardien",
                     "poste_groupeAttaquant", "minutes_k")) |>
  mutate(
    libelle = case_when(
      term == "championnatPremier League" ~ "Premier League (vs Ligue 1)",
      term == "poste_groupeGardien"       ~ "Gardien (vs défenseur)",
      term == "poste_groupeAttaquant"     ~ "Attaquant (vs défenseur)",
      TRUE                                ~ "Minutes jouées (+1000)"
    ),
    effet = 100 * (exp(estimate) - 1),
    bas   = 100 * (exp(conf.low) - 1),
    haut  = 100 * (exp(conf.high) - 1),
    saison_txt = sprintf("%d/%02d", saison, (saison + 1) %% 100)
  )
fig4 <- ggplot(effets_saison, aes(saison_txt, effet, group = libelle)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(linewidth = 1, colour = "grey60") +
  geom_pointrange(aes(ymin = bas, ymax = haut, colour = libelle),
                  linewidth = 1.2, size = 1, show.legend = FALSE) +
  facet_wrap(~ libelle, scales = "free_y", ncol = 2) +
  scale_colour_brewer(palette = "Dark2") +
  labs(title = "Les effets sont-ils stables d'une saison à l'autre ?",
       subtitle = "Variation en % (IC à 95 %), modèle estimé séparément par saison",
       x = "Saison", y = "Variation de la valeur (%)") +
  theme_poster + theme(text = element_text(size = 22))
ggsave("poster/figures/fig4_saisons.png", fig4, width = 12, height = 7, dpi = 200)


# ---- 8. Export pour le poster LaTeX ----------------------------------
# Les chiffres du poster sont injectés automatiquement : pas de copier-coller.
fmt <- function(x, d = 1) gsub(",", "{,}", formatC(x, format = "f", digits = d,
                                                   decimal.mark = ","), fixed = TRUE)
fmt_pct <- function(x) paste0("$", sprintf("%+.0f", x), "\\,\\%$")
fmt_p   <- function(p) if (p < 1e-4) "$<10^{-4}$" else paste0("$=", fmt(p, 4), "$")
echapper <- function(s) gsub("([&%$#_{}])", "\\\\\\1", s)
eff <- function(lib) effets$effet[effets$libelle == lib]

plus_cher <- joueurs |> slice_max(valeur_m, n = 1, with_ties = FALSE)

macros <- c(
  nobs      = nrow(joueurs),
  nclubs    = n_distinct(joueurs$club),
  saison    = sprintf("%d/%02d", SAISON, (SAISON + 1) %% 100),
  medvaleur = fmt(median(joueurs$valeur_m)),
  moyvaleur = fmt(mean(joueurs$valeur_m)),
  maxvaleur = fmt(plus_cher$valeur_m, 0),
  maxnom    = echapper(plus_cher$joueur),
  pkw       = fmt_p(kw$p.value),
  hkw       = fmt(unname(kw$statistic), 1),
  rdeux     = fmt(r2$r.squared, 2),
  rdeuxpct  = fmt(100 * r2$r.squared, 0),
  rdeuxbase = fmt(r2_base$r.squared, 2),
  gainrdeux = fmt(100 * (r2$r.squared - r2_base$r.squared), 0),
  partinexpliquee = fmt(100 * (1 - r2$r.squared), 0),
  saisonperf = sprintf("%d/%02d", SAISON_PERF, (SAISON_PERF + 1) %% 100),
  couvstats = fmt(100 * couverture_stats, 0),
  plusgroslib = echapper(plus_gros$libelle),
  plusgroseff = fmt_pct(plus_gros$effet),
  effetminutes = fmt_pct(eff("Minutes (+1000)")),
  effetcontrib = fmt_pct(eff("Buts+passes (+5)")),
  taillesignif = if (p_taille > 0.05) "n'est pas statistiquement significatif"
                 else "reste statistiquement significatif",
  agepic    = fmt(age_pic, 1),
  agepicperf = fmt(age_pic_perf, 1),
  effetatt  = fmt_pct(eff("Attaquant")),
  effetmil  = fmt_pct(eff("Milieu")),
  effetgar  = fmt_pct(eff("Gardien")),
  effettaille = fmt_pct(eff("Taille (+10 cm)")),
  effetpl   = fmt_pct(eff("Premier League")),
  multpl    = fmt(1 + eff("Premier League") / 100, 1),     # facteur multiplicatif
  exemplepl = fmt(10 * (1 + eff("Premier League") / 100), 0), # 10 M€ en Ligue 1 -> ? M€
  nsaisons  = length(SAISONS),
  saisonsplage = sprintf("%d/%02d à %d/%02d", min(SAISONS), (min(SAISONS) + 1) %% 100,
                         SAISON, (SAISON + 1) %% 100),
  nobsmodele = nrow(modele_df),
  medsaisondebut = fmt(med_saison$med[1]),
  medsaisonfin   = fmt(med_saison$med[nrow(med_saison)]),
  effetplmin = fmt_pct(min(pl_saison$effet)),
  effetplmax = fmt_pct(max(pl_saison$effet)),
  agepicsmin = fmt(min(resume_saison$age_pic), 1),
  agepicsmax = fmt(max(resume_saison$age_pic), 1),
  rdeuxsmin  = fmt(min(resume_saison$r2), 2),
  rdeuxsmax  = fmt(max(resume_saison$r2), 2),
  datescrap = format(Sys.Date(), "%d/%m/%Y")
)
writeLines(sprintf("\\newcommand{\\%s}{%s}", names(macros), macros),
           "poster/resultats.tex")

# Tableau descriptif (valeurs en M€)
desc_poste |>
  kable(format = "latex", booktabs = TRUE, digits = 1,
        format.args = list(decimal.mark = ",", nsmall = 1),
        col.names = c("Poste", "n", "Moyenne", "Médiane", "Écart-type", "Q1", "Q3")) |>
  writeLines("poster/table_desc.tex")

# ---- 9. Discours oral + questions probables (chiffres remplis) --------
fr   <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
frp  <- function(x) sprintf("%+.0f %%", x)
f_ef <- function(lib) frp(eff(lib))
# aov_p (test F avec erreurs groupées par club) est calculé à la section 6
phrase_perf <- if (aov_p < 0.05) {
  "Ajouter les performances améliore significativement le modèle (test F)."
} else {
  "Ajouter les performances n'améliore pas significativement le modèle (test F)."
}

discours <- glue::glue(r"---(
# Discours oral (environ 3 minutes) et questions probables

*Généré automatiquement par le script avec VOS résultats. Relisez-le, reformulez-le avec vos mots
et soyez prêt à expliquer chaque chiffre.*

## 1. Accroche (30 s)
Combien vaut un footballeur ? Transfermarkt donne une valeur à chaque joueur, et ces valeurs
guident les transferts. Ma question : à profil comparable, qu'est-ce qui explique qu'un joueur
vaille plus qu'un autre ?

## 2. Données et méthode (45 s)
J'ai collecté par scraping avec R les effectifs de {n_distinct(joueurs$club)} clubs des cinq grands
championnats, soit {nrow(joueurs)} joueurs, avec leur âge, leur poste, leur taille et leur valeur.
J'y ai ajouté les minutes, buts et passes de la saison {SAISON_PERF}/{(SAISON_PERF + 1) %% 100}
({fr(100 * couverture_stats, 0)} % des joueurs ont des statistiques). La valeur est très
asymétrique : médiane {fr(median(joueurs$valeur_m))} M€, moyenne {fr(mean(joueurs$valeur_m))} M€.
J'ai donc travaillé sur son logarithme. Pour que les résultats ne dépendent pas d'une seule
saison, j'ai répété la collecte sur {length(SAISONS)} saisons ({nrow(modele_df)} observations
joueur-saison) et contrôlé la saison dans le modèle.

## 3. Résultats (1 min)
- Le poste compte : test de Kruskal-Wallis, H = {fr(unname(kw$statistic))}, p {if (kw$p.value < 1e-4) "< 10^-4" else paste0("= ", fr(kw$p.value, 4))}.
- Dans la régression, l'effet le plus fort parmi poste et championnat est « {plus_gros$libelle} » :
  {frp(plus_gros$effet)} de valeur par rapport à la référence.
- La valeur culmine vers {fr(age_pic)} ans (modèle de base). À minutes et performances égales, le pic
  se déplace vers {fr(age_pic_perf)} ans : le marché pourrait valoriser le potentiel des jeunes joueurs.
- Un attaquant vaut {f_ef("Attaquant")} par rapport à un défenseur, un gardien {f_ef("Gardien")}.
- Performances : +1000 minutes jouées = {f_ef("Minutes (+1000)")} ; +5 buts ou passes = {f_ef("Buts+passes (+5)")}.
- Stabilité : l'effet « Premier League » reste compris entre {frp(min(pl_saison$effet))} et
  {frp(max(pl_saison$effet))} selon la saison ; l'âge du pic varie de {fr(min(resume_saison$age_pic))}
  à {fr(max(resume_saison$age_pic))} ans. La valeur médiane passe de {fr(med_saison$med[1])} M€
  à {fr(med_saison$med[nrow(med_saison)])} M€ entre la première et la dernière saison.
- La taille {if (p_taille > 0.05) "n'a pas d'effet significatif" else "a un effet significatif"} (p = {fr(p_taille, 3)}).

## 4. Limites (30 s)
Le modèle de base expliquait {fr(100 * r2_base$r.squared, 0)} % de la variabilité du log de la valeur ;
avec les performances, {fr(100 * r2$r.squared, 0)} %. {phrase_perf}
Il reste donc {fr(100 * (1 - r2$r.squared), 0)} % non expliqués : réputation, contrat, potentiel,
blessures. La valeur est une estimation communautaire, et ces résultats décrivent des
associations, pas des causalités.

## 5. Conclusion (15 s)
Le championnat, l'âge, le poste et les performances expliquent une partie de la valeur d'un joueur,
mais pas tout. Le code est reproductible via le QR code.

---

## Questions probables

**Pourquoi le logarithme de la valeur ?** La valeur est très asymétrique (médiane {fr(median(joueurs$valeur_m))} M€,
moyenne {fr(mean(joueurs$valeur_m))} M€). Le log rend la distribution plus symétrique et les effets
deviennent multiplicatifs : un coefficient b correspond à un effet de 100(exp(b) − 1) %.

**Comment lire « {plus_gros$libelle} : {frp(plus_gros$effet)} » ?** À âge, taille, poste et performances égaux,
la valeur moyenne (au sens multiplicatif) est {frp(plus_gros$effet)} par rapport à la référence.
Ce n'est pas un effet causal.

**Comment calculez-vous l'âge du pic ?** Le modèle contient âge et âge². Le sommet de la parabole est en
−b1 / (2 b2) : {fr(age_pic)} ans dans le modèle de base, {fr(age_pic_perf)} ans une fois les performances
contrôlées. La différence s'explique par le fait que les joueurs plus âgés jouent plus de minutes ;
à minutes égales, les jeunes sont relativement mieux valorisés.

**Pourquoi le test de Kruskal-Wallis ?** Il compare plusieurs groupes sans supposer la normalité,
adapté à une distribution très asymétrique (ici appliqué au log de la valeur).

**Que signifie R² = {fr(r2$r.squared, 2)} ?** Le modèle explique {fr(100 * r2$r.squared, 0)} % de la variabilité de
ln(valeur). Le reste dépend de variables non observées (réputation, contrat, potentiel).

**Pourquoi les performances de la saison précédente ?** Début {format(Sys.Date(), "%B %Y")}, la saison en cours
compte très peu de matchs. La dernière saison complète est plus informative sur le niveau du joueur.

**Pourquoi plusieurs saisons ?** Une seule saison peut être particulière (transferts, blessures). En
répétant l'analyse sur {length(SAISONS)} saisons, je vérifie que les effets sont stables (figure 4) et
j'ai plus d'observations.

**Pourquoi des erreurs standard groupées par club ?** Les joueurs d'un même club, et un même joueur
qui reste plusieurs saisons, ne sont pas indépendants : sans correction, les intervalles seraient trop
étroits. J'utilise des erreurs groupées par club (sandwich::vcovCL).

**Quelle limite importante ?** Les observations d'un même club restent liées ; le regroupement par club
corrige les intervalles, mais un modèle à effet aléatoire par club serait plus rigoureux.

**Les joueurs sans statistiques ne biaisent-ils pas les résultats ?** Ils sont signalés par un indicateur
(stats_connues) dans le modèle. Ce sont surtout des joueurs arrivés d'un autre championnat ou des jeunes.

**Le scraping est-il légal et reproductible ?** Pause entre requêtes, cache local, CSV fourni dans le dépôt.
Les conditions d'utilisation du site doivent être respectées ; l'usage ici est pédagogique.

**Quelle part de l'IA ?** À déclarer honnêtement (aide au débogage R et LaTeX), en étant capable
d'expliquer chaque ligne du code.
)---")
writeLines(as.character(discours), "discours_oral.md")

message("Terminé. Compilez le poster : cd poster && pdflatex poster.tex")
message("Discours et questions probables : discours_oral.md")

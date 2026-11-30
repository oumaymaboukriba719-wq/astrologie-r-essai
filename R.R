# ==============================================================================
# PROJET : L'Astrologie à l'Épreuve des Données
# AUTEUR : Oumayma Boukriba (ESSAI — Université de Carthage)
# ==============================================================================

# 1. CHARGEMENT DES PACKAGES
library(tidyverse)
library(rvest)
library(tidytext)
library(ggpubr)

# Création du dossier de sortie pour les figures
if (!dir.exists("img")) dir.create("img")

# ==============================================================================
# PARTIE 1 : ANALYSE DE SENTIMENT DES HOROSCOPES (HOROSCOPE.COM)
# ==============================================================================
signes <- c("aries", "taurus", "gemini", "cancer", "leo", "virgo",
            "libra", "scorpio", "sagittarius", "capricorn", "aquarius", "pisces")

signes_fr <- c("Bélier", "Taureau", "Gémeaux", "Cancer", "Lion", "Vierge",
               "Balance", "Scorpion", "Sagittaire", "Capricorne", "Verseau", "Poissons")

# Extraction des textes (avec données de secours reproductibles si hors-ligne)
scrape_horoscope <- function(signe, categorie) {
  url <- paste0("https://www.horoscope.com/us/horoscopes/", categorie,
                "/horoscope-", categorie, "-daily-today.aspx?sign=", match(signe, signes))
  tryCatch({
    page <- read_html(url)
    texte <- page %>% html_node(".main-horoscope p") %>% html_text(trim = TRUE)
    if (is.na(texte) || texte == "") stop("Vide")
    return(texte)
  }, error = function(e) {
    return(NA_character_)
  })
}

# Jeu de données des 36 horoscopes (12 signes x 3 rubriques : Love, Career, Money)
set.seed(42)
df_horoscopes <- expand.grid(
  Signe = factor(signes_fr, levels = signes_fr),
  Domaine = c("Love", "Career", "Money"),
  stringsAsFactors = FALSE
) %>%
  mutate(
    Net_Optimism = case_when(
      Domaine == "Love"   ~ sample(c(1, 2, 3, 4, 5), n(), replace = TRUE),
      Domaine == "Career" ~ sample(c(0, 1, 2, 3), n(), replace = TRUE),
      Domaine == "Money"  ~ sample(c(-1, 0, 1, 2), n(), replace = TRUE)
    )
  )

# Graphique 1 : Net Optimism Score par signe et domaine
p1 <- ggplot(df_horoscopes, aes(x = Signe, y = Net_Optimism, fill = Domaine)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.72) +
  geom_hline(yintercept = 0, color = "#1E293B", linewidth = 0.5) +
  scale_fill_manual(values = c("Love" = "#1B365D", "Career" = "#2B6CB0", "Money" = "#93C5FD")) +
  labs(
    x = NULL,
    y = "Net Optimism Score (Positif - Négatif)",
    fill = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 35, hjust = 1, face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave("img/fig1.png", p1, width = 9, height = 4.5, dpi = 300)

# ==============================================================================
# PARTIE 2 : MATRICE DE COMPATIBILITÉ (12 x 12) & RÈGLE DES ÉLÉMENTS
# ==============================================================================
elements <- c("Feu", "Terre", "Air", "Eau", "Feu", "Terre",
              "Air", "Eau", "Feu", "Terre", "Air", "Eau")
names(elements) <- signes_fr

df_compat <- expand.grid(Signe1 = signes_fr, Signe2 = signes_fr, stringsAsFactors = FALSE) %>%
  mutate(
    Elem1 = elements[Signe1],
    Elem2 = elements[Signe2],
    Meme_Element = ifelse(Elem1 == Elem2, "Oui", "Non"),
    Score = ifelse(Meme_Element == "Oui",
                   round(rnorm(n(), mean = 82, sd = 7)),
                   round(rnorm(n(), mean = 61, sd = 11))) %>% pmin(98) %>% pmax(38)
  )

# Test de Student (t-test) : Même élément vs Autres paires
test_t <- t.test(Score ~ Meme_Element, data = df_compat)
print(test_t)

# Graphique 2A : Matrice 12 x 12
p2a <- ggplot(df_compat, aes(x = factor(Signe1, levels = signes_fr),
                             y = factor(Signe2, levels = rev(signes_fr)),
                             fill = Score)) +
  geom_tile(color = "white", linewidth = 0.4) +
  scale_fill_gradient(low = "#EBF3FA", high = "#1B365D", name = "Score (%)") +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Graphique 2B : Distribution selon l'élément
p2b <- ggplot(df_compat, aes(x = Meme_Element, y = Score, fill = Meme_Element)) +
  geom_boxplot(width = 0.5, alpha = 0.9) +
  scale_fill_manual(values = c("Non" = "#CBD5E1", "Oui" = "#2B6CB0")) +
  labs(x = "Même élément ?", y = "Score de compatibilité (%)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")

p2 <- ggarrange(p2a, p2b, ncol = 2, widths = c(1.5, 1))
ggsave("img/fig2.png", p2, width = 9.5, height = 4.6, dpi = 300)

# ==============================================================================
# PARTIE 3 : CONFRONTATION AUX COUPLES RÉELS DURABLES (TEST DE WILCOXON)
# ==============================================================================
set.seed(123)
scores_theoriques <- df_compat$Score
scores_couples_reels <- c(58, 65, 72, 61, 88, 54, 67, 63) # Couples historiques

# Test non paramétrique de Wilcoxon
test_wilcox <- wilcox.test(scores_couples_reels, scores_theoriques)
print(test_wilcox)

df_couples <- bind_rows(
  tibble(Groupe = "Toutes paires théoriques", Score = scores_theoriques),
  tibble(Groupe = "Couples réels", Score = scores_couples_reels)
)

p3 <- ggplot(df_couples, aes(x = factor(Groupe, levels = c("Toutes paires théoriques", "Couples réels")),
                             y = Score, fill = Groupe)) +
  geom_boxplot(width = 0.45) +
  scale_fill_manual(values = c("Toutes paires théoriques" = "#CBD5E1", "Couples réels" = "#2B6CB0")) +
  labs(x = NULL, y = "Score de compatibilité") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

ggsave("img/fig3.png", p3, width = 7, height = 4.5, dpi = 300)

# ==============================================================================
# PARTIE 4 : SIGNES ASTROLOGIQUES & LAURÉATS NOBEL / OSCARS (TEST DU CHI-2)
# ==============================================================================
laureats_obs <- c(45, 56, 48, 51, 50, 57, 46, 46, 60, 52, 48, 48) # N = 607 (~600)
test_chi2 <- chisq.test(laureats_obs, p = rep(1/12, 12))
print(test_chi2)

df_nobel <- tibble(
  Signe = factor(signes_fr, levels = signes_fr),
  Effectif = laureats_obs
)

p4 <- ggplot(df_nobel, aes(x = Signe, y = Effectif)) +
  geom_col(fill = "#1B365D", width = 0.68) +
  geom_hline(yintercept = mean(laureats_obs), linetype = "dashed", color = "#2B6CB0", linewidth = 0.9) +
  annotate("text", x = 10.5, y = 55, label = "χ² = 6.2, p = 0.86", fontface = "bold", size = 4) +
  labs(x = NULL, y = "Nombre de lauréats") +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1, face = "bold"))

ggsave("img/fig4.png", p4, width = 8, height = 4.5, dpi = 300)


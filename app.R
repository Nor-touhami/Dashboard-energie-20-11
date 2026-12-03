library(shiny)
library(tidyverse)
library(scales)
library(bslib)

# ==============================================================================
# 1. CHARGEMENT ET PRÉPARATION DES DONNÉES
# ==============================================================================
chemin_csv <- "DEP_conso_2011_ajd.csv"
stopifnot("Fichier DEP_conso_2011_ajd.csv introuvable dans le dossier courant." = file.exists(chemin_csv))

raw_df <- read_csv(chemin_csv, show_col_types = FALSE)

conso_df <- raw_df %>%
  mutate(
    annee = as.integer(annee),
    conso_mwh = as.numeric(`Conso totale (MWh)`),
    conso_moy_mwh = as.numeric(`Conso moyenne (MWh)`),
    nb_sites = as.numeric(`Nb sites`),
    thermo_dju = as.numeric(`Thermosensibilité totale (kWh DJU)`),
    mailles_secret = as.numeric(nombre_de_mailles_secretisees),
    filiere = str_trim(as.character(FILIERE)),
    grand_secteur = str_trim(as.character(`CODE GRAND SECTEUR`)),
    naf2 = if_else(
      is.na(`CODE SECTEUR NAF2`),
      "Non précisé",
      sprintf("Activité NAF %02d", as.integer(`CODE SECTEUR NAF2`))
    ),
    region = str_trim(as.character(`Nom Région`)),
    departement = paste0(
      str_trim(as.character(`Code Département`)),
      " - ",
      str_trim(as.character(`Nom Département`))
    )
  ) %>%
  filter(!is.na(annee), !is.na(filiere), !is.na(grand_secteur))

# Règle 24 : couleurs catégorielles stables dans toute l'application
pal_filiere <- c(
  "Electricité" = "#0284C7",
  "Gaz" = "#EA580C"
)

pal_secteur <- c(
  "TERTIAIRE" = "#0284C7",
  "INDUSTRIE" = "#0D9488",
  "RESIDENTIEL" = "#D97706",
  "AGRICULTURE" = "#65A30D",
  "INCONNU" = "#64748B"
)

fmt_fr <- function(x, dec = 1) {
  format(round(x, dec), big.mark = " ", decimal.mark = ",", nsmall = dec, scientific = FALSE)
}

fmt_int <- function(x) {
  format(round(x, 0), big.mark = " ", decimal.mark = ",", scientific = FALSE)
}

# Règle 22 : proportions lisibles et fond de graphique assorti
theme_client <- function(base_size = 11.5) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.background = element_rect(fill = "#F8FAFC", color = NA),
      plot.title = element_text(face = "bold", size = rel(1.14), color = "#0F172A", margin = margin(b = 3)),
      plot.subtitle = element_text(size = rel(0.92), color = "#475569", margin = margin(b = 10)),
      axis.title = element_text(size = rel(0.92), color = "#334155"),
      axis.text = element_text(size = rel(0.9), color = "#1E293B"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.45),
      legend.position = "top",
      legend.background = element_rect(fill = "#F8FAFC", color = NA),
      legend.title = element_text(face = "bold", size = rel(0.9)),
      plot.margin = margin(8, 12, 6, 8)
    )
}

# ==============================================================================
# 2. INTERFACE UTILISATEUR (BANDEAU + FILTRES MULTIPLES + ONGLETS INTUITIFS)
# ==============================================================================
annees_min <- min(conso_df$annee, na.rm = TRUE)
annees_max <- max(conso_df$annee, na.rm = TRUE)
liste_filieres <- sort(unique(conso_df$filiere))
liste_secteurs <- sort(unique(conso_df$grand_secteur))
liste_regions <- sort(unique(na.omit(conso_df$region)))

ui <- page_sidebar(
  title = NULL,
  theme = bs_theme(
    version = 5,
    bg = "#EEF2F6",
    fg = "#0F172A",
    primary = "#0284C7",
    secondary = "#EA580C",
    base_font = font_google("Plus Jakarta Sans")
  ),
  
  # CSS léger pour un bandeau coloré et des zones d'explication client
  tags$head(
    tags$style(HTML("
      .bandeau-hero {
        background: linear-gradient(120deg, #0F172A 0%, #0369A1 65%, #0D9488 100%);
        color: #FFFFFF;
        padding: 18px 22px;
        border-radius: 12px;
        margin-bottom: 16px;
        box-shadow: 0 4px 14px rgba(15, 23, 42, 0.08);
      }
      .bandeau-hero h2 {
        margin: 0 0 6px 0;
        font-weight: 700;
        font-size: 1.45rem;
      }
      .bandeau-hero p {
        margin: 0;
        font-size: 0.96rem;
        color: #E0F2FE;
      }
      .encadre-client {
        background-color: #F0F9FF;
        border-left: 4px solid #0284C7;
        padding: 11px 14px;
        border-radius: 0 8px 8px 0;
        margin-top: 10px;
        color: #0F172A;
        font-size: 0.95rem;
      }
      .card {
        border: 1px solid #DCE5EE;
        border-radius: 12px;
        box-shadow: 0 2px 8px rgba(15, 23, 42, 0.04);
      }
    "))
  ),
  
  sidebar = sidebar(
    width = 305,
    title = "Vos filtres",
    sliderInput(
      "annees",
      "Période observée",
      min = annees_min,
      max = annees_max,
      value = c(annees_min, annees_max),
      step = 1,
      sep = ""
    ),
    selectizeInput(
      "filieres",
      "Énergies (sélection multiple possible)",
      choices = liste_filieres,
      selected = liste_filieres,
      multiple = TRUE,
      options = list(placeholder = "Toutes les énergies si vide")
    ),
    selectizeInput(
      "secteurs",
      "Grands secteurs (sélection multiple possible)",
      choices = liste_secteurs,
      selected = liste_secteurs,
      multiple = TRUE,
      options = list(placeholder = "Tous les secteurs si vide")
    ),
    selectizeInput(
      "regions",
      "Régions (sélection multiple possible)",
      choices = liste_regions,
      selected = character(0),
      multiple = TRUE,
      options = list(placeholder = "Toutes les régions (laisser vide pour tout voir)")
    ),
    checkboxInput("exclure_inconnu", "Masquer la catégorie « INCONNU »", value = FALSE),
    actionButton("reset_filtres", "Réinitialiser les filtres", class = "btn-outline-primary btn-sm w-100 mt-1"),
    hr(),
    tags$small(
      class = "text-muted",
      "Astuce : si vous laissez une liste vide, toutes les options correspondantes sont incluses. ",
      "Les colonnes logement/DJU étant quasi absentes (< 1 %) dans ce fichier, elles ne sont pas affichées."
    )
  ),
  
  # Bandeau d'accueil clair pour un public non-expert
  div(
    class = "bandeau-hero",
    h2("Comprendre la consommation d'électricité et de gaz en France"),
    p(
      "Un tableau de bord pensé pour lire simplement l'évolution des consommations (2011–2025), ",
      "comparer les grands secteurs d'activité et repérer les territoires les plus concernés, sans jargon technique."
    )
  ),
  
  # Indicateurs clés colorés
  layout_columns(
    fill = FALSE,
    value_box(
      title = "Énergie consommée",
      value = textOutput("kpi_conso"),
      theme = "primary"
    ),
    value_box(
      title = "Part d'électricité",
      value = textOutput("kpi_part_elec"),
      theme = "teal"
    ),
    value_box(
      title = "Sites / compteurs suivis",
      value = textOutput("kpi_sites"),
      theme = "amber"
    ),
    value_box(
      title = "Données masquées (secret)",
      value = textOutput("kpi_secret"),
      theme = "secondary"
    )
  ),
  
  navset_tab(
    id = "onglets",
    
    # --- ONGLET 1 ---
    nav_panel(
      "Ce qu'il faut retenir",
      br(),
      card(
        card_header("Évolution de la consommation au fil des années"),
        plotOutput("plot_evolution", height = "340px"),
        div(class = "encadre-client", textOutput("caption_evolution"))
      ),
      br(),
      card(
        card_header("Comment se répartit l'électricité et le gaz selon les grands secteurs ?"),
        plotOutput("plot_mix_secteur", height = "330px"),
        div(class = "encadre-client", textOutput("caption_mix_secteur"))
      )
    ),
    
    # --- ONGLET 2 ---
    nav_panel(
      "Qui consomme le plus ?",
      br(),
      card(
        card_header("Beaucoup de petits consommateurs ou quelques très gros sites ?"),
        plotOutput("plot_sites_intensite", height = "360px"),
        div(class = "encadre-client", textOutput("caption_sites_intensite"))
      ),
      br(),
      card(
        card_header("Les principales branches d'activité (codes NAF) les plus gourmandes"),
        plotOutput("plot_naf2", height = "350px"),
        div(class = "encadre-client", textOutput("caption_naf2"))
      )
    ),
    
    # --- ONGLET 3 ---
    nav_panel(
      "Quels territoires ?",
      br(),
      card(
        card_header("Classement des 12 départements les plus consommateurs"),
        selectInput(
          "metric_dep",
          "Que souhaitez-vous comparer ?",
          choices = c(
            "Le volume global consommé (en GWh)" = "totale",
            "La consommation moyenne par site (en MWh / site)" = "moyenne"
          ),
          selected = "totale",
          width = "440px"
        ),
        plotOutput("plot_deps", height = "380px"),
        div(class = "encadre-client", textOutput("caption_deps"))
      )
    ),
    
    # --- ONGLET 4 ---
    nav_panel(
      "Météo & données masquées",
      br(),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("Sensibilité au froid (kWh par degré de froid / DJU)"),
          plotOutput("plot_thermo", height = "320px")
        ),
        card(
          card_header("Données masquées pour protéger le secret statistique"),
          plotOutput("plot_secret", height = "320px")
        )
      ),
      div(class = "encadre-client mt-3", textOutput("caption_climat_secret"))
    )
  )
)

# ==============================================================================
# 3. LOGIQUE SERVEUR & PHRASES SIMPLES DYNAMIQUES
# ==============================================================================
server <- function(input, output, session) {
  
  observeEvent(input$reset_filtres, {
    updateSliderInput(session, "annees", value = c(annees_min, annees_max))
    updateSelectizeInput(session, "filieres", selected = liste_filieres)
    updateSelectizeInput(session, "secteurs", selected = liste_secteurs)
    updateSelectizeInput(session, "regions", selected = character(0))
    updateCheckboxInput(session, "exclure_inconnu", value = FALSE)
  })
  
  donnees_filtrees <- reactive({
    d <- conso_df %>%
      filter(annee >= input$annees[1], annee <= input$annees[2])
    
    if (length(input$filieres) > 0) {
      d <- d %>% filter(filiere %in% input$filieres)
    }
    if (length(input$secteurs) > 0) {
      d <- d %>% filter(grand_secteur %in% input$secteurs)
    }
    if (length(input$regions) > 0) {
      d <- d %>% filter(region %in% input$regions)
    }
    if (isTRUE(input$exclure_inconnu)) {
      d <- d %>% filter(grand_secteur != "INCONNU")
    }
    d
  })
  
  # --- KPIs ---
  output$kpi_conso <- renderText({
    twh <- sum(donnees_filtrees()$conso_mwh, na.rm = TRUE) / 1e6
    paste0(fmt_fr(twh, 1), " TWh")
  })
  
  output$kpi_part_elec <- renderText({
    d <- donnees_filtrees() %>% filter(!is.na(conso_mwh))
    tot <- sum(d$conso_mwh, na.rm = TRUE)
    if (tot <= 0) return("N/D")
    elec <- sum(d$conso_mwh[d$filiere == "Electricité"], na.rm = TRUE)
    paste0(fmt_fr((elec / tot) * 100, 1), " %")
  })
  
  output$kpi_sites <- renderText({
    fmt_int(sum(donnees_filtrees()$nb_sites, na.rm = TRUE))
  })
  
  output$kpi_secret <- renderText({
    fmt_int(sum(donnees_filtrees()$mailles_secret, na.rm = TRUE))
  })
  
  # --- 1. Évolution annuelle ---
  agg_ev <- reactive({
    donnees_filtrees() %>%
      filter(!is.na(conso_mwh)) %>%
      group_by(annee, filiere) %>%
      summarise(conso_twh = sum(conso_mwh, na.rm = TRUE) / 1e6, .groups = "drop")
  })
  
  output$plot_evolution <- renderPlot({
    d <- agg_ev()
    validate(need(nrow(d) > 0, "Aucune donnée ne correspond à vos filtres actuels."))
    
    ggplot(d, aes(x = annee, y = conso_twh, color = filiere, group = filiere)) +
      geom_line(linewidth = 1.25) +
      geom_point(size = 2.4) +
      scale_color_manual(values = pal_filiere, drop = FALSE) +
      scale_x_continuous(breaks = pretty_breaks()) +
      scale_y_continuous(labels = function(x) paste0(fmt_fr(x, 0), " TWh")) +
      coord_cartesian(ylim = c(0, NA)) +
      labs(
        title = "Évolution annuelle de la consommation (en TWh)",
        subtitle = "L'axe démarre à 0 pour garder une lecture fidèle des variations (Règle 17)",
        x = "Année",
        y = "Volume consommé (TWh)",
        color = "Énergie"
      ) +
      theme_client()
  })
  
  output$caption_evolution <- renderText({
    d <- agg_ev()
    if (nrow(d) == 0) return("Aucun résultat à résumer pour cette sélection.")
    
    a1 <- min(d$annee)
    a2 <- max(d$annee)
    v1 <- sum(d$conso_twh[d$annee == a1])
    v2 <- sum(d$conso_twh[d$annee == a2])
    
    if (a1 < a2 && v1 > 0) {
      pct <- ((v2 - v1) / v1) * 100
      sens <- if (pct >= 0) "augmenté" else "diminué"
      sprintf(
        "En clair : entre %d et %d, la consommation totale sur votre sélection a %s de %s %% (passant de %s à %s TWh).",
        a1, a2, sens, fmt_fr(abs(pct), 1), fmt_fr(v1, 1), fmt_fr(v2, 1)
      )
    } else {
      sprintf("En clair : sur l'année %d, la consommation totale sur votre sélection atteint %s TWh.", a2, fmt_fr(v2, 1))
    }
  })
  
  # --- 2. Répartition électricité / gaz par secteur ---
  agg_mix <- reactive({
    donnees_filtrees() %>%
      filter(!is.na(conso_mwh)) %>%
      group_by(grand_secteur, filiere) %>%
      summarise(conso_gwh = sum(conso_mwh, na.rm = TRUE) / 1e3, .groups = "drop") %>%
      group_by(grand_secteur) %>%
      mutate(
        total_sec = sum(conso_gwh),
        part_pct = if_else(total_sec > 0, (conso_gwh / total_sec) * 100, 0)
      ) %>%
      ungroup() %>%
      mutate(grand_secteur = fct_reorder(grand_secteur, total_sec))
  })
  
  output$plot_mix_secteur <- renderPlot({
    d <- agg_mix()
    validate(need(nrow(d) > 0, "Aucune donnée disponible pour ce filtre."))
    
    ggplot(d, aes(x = part_pct, y = grand_secteur, fill = filiere)) +
      geom_col(width = 0.62) +
      scale_fill_manual(values = pal_filiere, drop = FALSE) +
      scale_x_continuous(limits = c(0, 100), labels = function(x) paste0(fmt_int(x), " %"), expand = c(0, 0)) +
      labs(
        title = "Part d'électricité et de gaz dans chaque grand secteur",
        subtitle = "Les secteurs sont classés du plus gros volume global (en haut) au plus faible",
        x = "Part dans le secteur (%)",
        y = NULL,
        fill = "Énergie"
      ) +
      theme_client()
  })
  
  output$caption_mix_secteur <- renderText({
    d <- agg_mix()
    if (nrow(d) == 0) return("Aucune donnée disponible.")
    
    resume <- d %>%
      group_by(grand_secteur) %>%
      summarise(
        vol_gwh = first(total_sec),
        part_gaz = sum(part_pct[filiere == "Gaz"], na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(vol_gwh))
    
    gros <- resume %>% slice(1)
    plus_gaz <- resume %>% arrange(desc(part_gaz)) %>% slice(1)
    
    sprintf(
      "En clair : le secteur %s pèse le plus lourd en volume (%s GWh), tandis que %s repose le plus sur le gaz (%s %% de sa consommation sur ce périmètre).",
      gros$grand_secteur, fmt_fr(gros$vol_gwh, 1),
      plus_gaz$grand_secteur, fmt_fr(plus_gaz$part_gaz, 1)
    )
  })
  
  # --- 3. Taille des sites vs consommation moyenne ---
  agg_sites_int <- reactive({
    donnees_filtrees() %>%
      filter(!is.na(nb_sites), !is.na(conso_moy_mwh), nb_sites > 0, conso_moy_mwh > 0) %>%
      group_by(grand_secteur, filiere) %>%
      summarise(
        nb_sites_tot = sum(nb_sites, na.rm = TRUE),
        conso_moy_pond = weighted.mean(conso_moy_mwh, w = nb_sites, na.rm = TRUE),
        .groups = "drop"
      )
  })
  
  output$plot_sites_intensite <- renderPlot({
    d <- agg_sites_int()
    validate(need(nrow(d) > 0, "Données de sites ou de moyenne indisponibles."))
    
    ggplot(d, aes(x = nb_sites_tot, y = conso_moy_pond, color = grand_secteur, shape = filiere)) +
      geom_point(size = 4.2, alpha = 0.92) +
      scale_color_manual(values = pal_secteur) +
      scale_x_log10(labels = function(x) fmt_int(x)) +
      scale_y_log10(labels = function(x) paste0(fmt_fr(x, 1), " MWh")) +
      labs(
        title = "Nombre de sites (à droite) vs consommation moyenne par site (en haut)",
        subtitle = "Échelles logarithmiques pour comparer facilement les petits sites nombreux et les gros sites unitaires",
        x = "Nombre cumulé de sites (échelle log)",
        y = "Consommation moyenne par site (échelle log)",
        color = "Grand secteur",
        shape = "Énergie"
      ) +
      theme_client()
  })
  
  output$caption_sites_intensite <- renderText({
    d <- agg_sites_int()
    if (nrow(d) == 0) return("Aucune donnée à afficher.")
    
    gros_site <- d %>% arrange(desc(conso_moy_pond)) %>% slice(1)
    beaucoup_sites <- d %>% arrange(desc(nb_sites_tot)) %>% slice(1)
    
    sprintf(
      "En clair : chaque site de %s (%s) consomme en moyenne %s MWh, alors que %s (%s) compte %s sites pour une consommation unitaire plus faible.",
      gros_site$grand_secteur, gros_site$filiere, fmt_fr(gros_site$conso_moy_pond, 1),
      beaucoup_sites$grand_secteur, beaucoup_sites$filiere, fmt_int(beaucoup_sites$nb_sites_tot)
    )
  })
  
  # --- 4. Top NAF ---
  agg_naf <- reactive({
    donnees_filtrees() %>%
      filter(!is.na(conso_mwh), naf2 != "Non précisé") %>%
      group_by(naf2, filiere) %>%
      summarise(conso_gwh = sum(conso_mwh, na.rm = TRUE) / 1e3, .groups = "drop") %>%
      group_by(naf2) %>%
      mutate(tot_naf = sum(conso_gwh)) %>%
      ungroup() %>%
      filter(dense_rank(desc(tot_naf)) <= 8) %>%
      mutate(naf2 = fct_reorder(naf2, tot_naf))
  })
  
  output$plot_naf2 <- renderPlot({
    d <- agg_naf()
    validate(need(nrow(d) > 0, "Aucun code d'activité (NAF) renseigné sur cette sélection."))
    
    ggplot(d, aes(x = conso_gwh, y = naf2, fill = filiere)) +
      geom_col(width = 0.65) +
      scale_fill_manual(values = pal_filiere, drop = FALSE) +
      scale_x_continuous(labels = function(x) paste0(fmt_fr(x, 0), " GWh"), expand = expansion(mult = c(0, 0.08))) +
      coord_cartesian(xlim = c(0, NA)) +
      labs(
        title = "Top 8 des codes d'activité (NAF) les plus consommateurs",
        subtitle = "Uniquement sur les lignes où l'activité est renseignée",
        x = "Consommation cumulée (GWh)",
        y = NULL,
        fill = "Énergie"
      ) +
      theme_client()
  })
  
  output$caption_naf2 <- renderText({
    d <- agg_naf()
    if (nrow(d) == 0) return("Aucune activité NAF renseignée sur ce filtre.")
    
    premier <- d %>%
      group_by(naf2) %>%
      summarise(tot = sum(conso_gwh), .groups = "drop") %>%
      arrange(desc(tot)) %>%
      slice(1)
    
    sprintf(
      "En clair : parmi les activités identifiées, %s arrive en première position avec %s GWh cumulés sur la sélection.",
      premier$naf2, fmt_fr(premier$tot, 1)
    )
  })
  
  # --- 5. Territoires ---
  agg_deps <- reactive({
    d <- donnees_filtrees()
    if (input$metric_dep == "totale") {
      d %>%
        filter(!is.na(conso_mwh)) %>%
        group_by(departement) %>%
        summarise(valeur = sum(conso_mwh, na.rm = TRUE) / 1e3, .groups = "drop") %>%
        arrange(desc(valeur)) %>%
        slice_head(n = 12) %>%
        mutate(departement = fct_reorder(departement, valeur))
    } else {
      d %>%
        filter(!is.na(conso_moy_mwh), !is.na(nb_sites), nb_sites > 0) %>%
        group_by(departement) %>%
        summarise(valeur = weighted.mean(conso_moy_mwh, w = nb_sites, na.rm = TRUE), .groups = "drop") %>%
        arrange(desc(valeur)) %>%
        slice_head(n = 12) %>%
        mutate(departement = fct_reorder(departement, valeur))
    }
  })
  
  output$plot_deps <- renderPlot({
    d <- agg_deps()
    validate(need(nrow(d) > 0, "Aucune donnée départementale disponible."))
    
    lbl <- if (input$metric_dep == "totale") "Consommation totale (GWh)" else "Moyenne par site (MWh / site)"
    
    ggplot(d, aes(x = valeur, y = departement)) +
      geom_col(fill = "#0D9488", width = 0.65) +
      scale_x_continuous(labels = function(x) fmt_fr(x, 1), expand = expansion(mult = c(0, 0.1))) +
      coord_cartesian(xlim = c(0, NA)) +
      labs(
        title = paste0("Top 12 départements — ", lbl),
        subtitle = "Base démarrant à 0 pour comparer honnêtement les départements (Règle 17)",
        x = lbl,
        y = NULL
      ) +
      theme_client()
  })
  
  output$caption_deps <- renderText({
    d <- agg_deps()
    if (nrow(d) == 0) return("Aucune donnée départementale à commenter.")
    
    top1 <- d %>% arrange(desc(valeur)) %>% slice(1)
    last12 <- d %>% arrange(valeur) %>% slice(1)
    unite <- if (input$metric_dep == "totale") "GWh" else "MWh/site"
    
    sprintf(
      "En clair : %s est en tête (%s %s), devant le 12e département du classement, %s (%s %s).",
      top1$departement, fmt_fr(top1$valeur, 1), unite,
      last12$departement, fmt_fr(last12$valeur, 1), unite
    )
  })
  
  # --- 6. Météo & secret statistique ---
  agg_thermo <- reactive({
    donnees_filtrees() %>%
      filter(!is.na(thermo_dju)) %>%
      group_by(grand_secteur) %>%
      summarise(thermo_moy = mean(thermo_dju, na.rm = TRUE), .groups = "drop") %>%
      mutate(grand_secteur = fct_reorder(grand_secteur, thermo_moy))
  })
  
  agg_secret <- reactive({
    donnees_filtrees() %>%
      filter(!is.na(mailles_secret)) %>%
      group_by(grand_secteur) %>%
      summarise(secret_tot = sum(mailles_secret, na.rm = TRUE), .groups = "drop") %>%
      mutate(grand_secteur = fct_reorder(grand_secteur, secret_tot))
  })
  
  output$plot_thermo <- renderPlot({
    d <- agg_thermo()
    validate(need(nrow(d) > 0, "Pas de donnée de sensibilité au froid sur cette sélection."))
    
    ggplot(d, aes(x = thermo_moy, y = grand_secteur, fill = thermo_moy)) +
      geom_col(width = 0.65, show.legend = FALSE) +
      scale_fill_gradient(low = "#BAE6FD", high = "#0369A1") +
      scale_x_continuous(labels = function(x) fmt_fr(x, 0), expand = expansion(mult = c(0, 0.1))) +
      coord_cartesian(xlim = c(0, NA)) +
      labs(
        title = "Sensibilité moyenne au froid (kWh / DJU)",
        subtitle = "Plus la valeur est haute, plus la consommation réagit aux baisses de température",
        x = "kWh par DJU (moyenne)",
        y = NULL
      ) +
      theme_client()
  })
  
  output$plot_secret <- renderPlot({
    d <- agg_secret()
    validate(need(nrow(d) > 0, "Aucune donnée masquée enregistrée sur ce filtre."))
    
    ggplot(d, aes(x = secret_tot, y = grand_secteur)) +
      geom_col(fill = "#D97706", width = 0.65) +
      scale_x_continuous(labels = function(x) fmt_int(x), expand = expansion(mult = c(0, 0.1))) +
      coord_cartesian(xlim = c(0, NA)) +
      labs(
        title = "Nombre de lignes masquées (secret statistique)",
        subtitle = "Certaines données sont floutées ou masquées quand il y a trop peu de sites",
        x = "Nombre de mailles masquées",
        y = NULL
      ) +
      theme_client()
  })
  
  output$caption_climat_secret <- renderText({
    dt <- agg_thermo()
    ds <- agg_secret()
    
    t_part <- if (nrow(dt) > 0) {
      top_t <- dt %>% arrange(desc(thermo_moy)) %>% slice(1)
      sprintf("En clair : lorsque l'indicateur météo est disponible, %s réagit le plus au froid (%s kWh/DJU en moyenne).",
              top_t$grand_secteur, fmt_fr(top_t$thermo_moy, 1))
    } else {
      "En clair : la sensibilité au froid n'est pas renseignée pour les filtres choisis."
    }
    
    s_part <- if (nrow(ds) > 0 && sum(ds$secret_tot) > 0) {
      top_s <- ds %>% arrange(desc(secret_tot)) %>% slice(1)
      sprintf(" Par ailleurs, %s lignes sont masquées par confidentialité sur la sélection, surtout dans %s (%s).",
              fmt_int(sum(ds$secret_tot)), top_s$grand_secteur, fmt_int(top_s$secret_tot))
    } else {
      " Aucune donnée masquée par secret statistique sur cette sélection."
    }
    
    paste0(t_part, s_part)
  })
}

# ==============================================================================
# 4. LANCEMENT DE L'APPLICATION
# ==============================================================================
shinyApp(ui = ui, server = server)
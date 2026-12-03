# =====================================================================
# Fréquentation des musées de France : évolution et écarts entre établissements
# Application R Shiny - 5 graphiques, 2 pages
# Règles d'intégrité graphique appliquées : 17, 18, 22, 23, 24, 25 (+ 20 respectée)
# =====================================================================

library(shiny)
library(dplyr)
library(ggplot2)
library(scales)


donnees <- read.csv("ENTREES_ET_CATEGORIES_DE_PUBLIC.csv",
                 sep = ";", encoding = "UTF-8",
                 stringsAsFactors = FALSE, colClasses = "character")

# Une ligne = un établissement (IDPatrimostat) x une année.
# Quelques doublons existent : on additionne.
d <- donnees |>
  transmute(id = IDPatrimostat, nom = nom_du_musee, ville = ville, region = region,
            annee = as.integer(annee),
            payant = as.numeric(payant), gratuit = as.numeric(gratuit),
            total = as.numeric(total)) |>
  filter(!is.na(total), !is.na(annee)) |>
  group_by(id, annee) |>
  summarise(nom = first(nom), ville = first(ville), region = first(region),
            payant = sum(payant, na.rm = TRUE), gratuit = sum(gratuit, na.rm = TRUE),
            total = sum(total), .groups = "drop")

annees  <- sort(unique(d$annee))
regions <- sort(unique(d$region))

bleu       <- "#0A1F44"
blanc      <- "#FFFFFF"
bleu_clair <- "#8DB8FF"
corail     <- "#FF8F7A"
grille     <- "#2A4170"

theme_marine <- function() {
  theme_minimal(base_size = 14) +
    theme(
      plot.background  = element_rect(fill = bleu, color = NA),
      panel.background = element_rect(fill = bleu, color = NA),
      text             = element_text(color = blanc),
      axis.text        = element_text(color = blanc),
      panel.grid.major = element_line(color = grille, linewidth = 0.3),
      panel.grid.minor = element_blank(),
      legend.position  = "top",
      legend.background = element_rect(fill = bleu, color = NA),
      legend.key       = element_rect(fill = bleu, color = NA),
      plot.title       = element_text(face = "bold", size = 15),
      plot.subtitle    = element_text(color = bleu_clair),
      plot.margin      = margin(12, 16, 12, 12)
    )
}

HAUTEUR <- "460px"

fmt_m <- function(x) paste0(format(round(x / 1e6, 1), decimal.mark = ",", nsmall = 1), " M")
fmt_n <- function(x) format(round(x), big.mark = " ", scientific = FALSE)
fmt_p <- function(x) paste0(ifelse(x >= 0, "+", "-"), round(abs(x)), " %")
axe_court <- label_number(scale_cut = cut_short_scale())

# ---------------------------------------------------------------------
# 3. Interface
# ---------------------------------------------------------------------
css <- sprintf("
  body { background:%s; color:%s; font-family: 'Helvetica Neue', Arial, sans-serif; }
  .container-fluid { max-width: 900px; margin: auto; }
  h1 { font-weight: 700; margin-top: 25px; }
  .intro { color:%s; margin-bottom: 20px; }
  .commentaire { padding: 4px 0; margin: 8px 0 40px 0; font-size: 15px; line-height: 1.55; }
  .nav-tabs > li > a { color:%s; background: transparent; border: none; }
  .nav-tabs > li.active > a, .nav-tabs > li.active > a:focus, .nav-tabs > li.active > a:hover
     { color:%s; background: transparent; border: none; border-bottom: 3px solid %s; font-weight:700; }
  .nav-tabs { border-bottom: 1px solid %s; margin-bottom: 20px; }
  label, .control-label { color:%s; }
  .conclusion { background:#12306B; padding: 18px 22px; border-radius: 6px; margin: 20px 0 50px 0; }
  .fiche { position:absolute; z-index:100; background:%s; color:%s; padding:8px 12px;
           border-radius:4px; pointer-events:none; font-size:14px; line-height:1.4;
           box-shadow: 0 2px 8px rgba(0,0,0,0.4); }
", bleu, blanc, bleu_clair, bleu_clair, blanc, blanc, grille, blanc, blanc, bleu)

ui <- fluidPage(
  tags$head(tags$style(HTML(css))),
  h1("Fréquentation des musées de France"),
  p(class = "intro",
    "Comment la fréquentation des musées a-t-elle évolué entre 2014 et 2024, ","et quelles différences observe-t-on entre les établissements ?"),
  
  tabsetPanel(
    # ------------------------- PAGE 1 -------------------------------
    tabPanel("Évolution dans le temps",
             br(),
             selectInput("region", "Région", choices = c("Toutes", regions), width = "50%"),
             div(style = "position:relative;",
                 plotOutput("p1", height = HAUTEUR,
                            hover = hoverOpts("hover1", delay = 60, delayType = "debounce")),
                 uiOutput("fiche1")),
             div(class = "commentaire", textOutput("com1")),
             plotOutput("p2", height = HAUTEUR),
             div(class = "commentaire", textOutput("com2"))
    ),
    
    # ------------------------- PAGE 2 -------------------------------
    tabPanel("Différences entre établissements",
             br(),
             selectInput("annee", "Année étudiée",
                         choices = rev(annees), selected = max(annees), width = "50%"),
             plotOutput("p3", height = HAUTEUR),
             div(class = "commentaire", textOutput("com3")),
             plotOutput("p4", height = HAUTEUR),
             div(class = "commentaire", textOutput("com4")),
             selectInput("annee_fin", "Comparer 2019 à l'année",
                         choices = rev(setdiff(annees, 2014:2019)), selected = max(annees), width = "50%"),
             plotOutput("p5", height = HAUTEUR),
             div(class = "commentaire", textOutput("com5")),
             
             div(class = "conclusion",
                 h4("Conclusion"),
                 p("La fréquentation s'effondre en 2020 suite au Covid-19, puis remonte petit à petit.","Mais cette moyenne cache des inégalités. es musées très connus comme le Louvre ou Versailles attirent naturellement la grande majorité des visiteurs, tandis que les plus petits musées, souvent situés dans des régions plus isolées, ont du mal à avoir des visiteurs.","La crise du Covid n’a fait qu'aggraver cette situation, et la reprise est très inégale : elle repart fort en Île-de-France ou en Pays de la Loire, mais reste à l'arrêt en Normandie ou en Bourgogne-Franche-Comté.","Et ce constat reste le même, que le musée soit gratuit ou payant."),
                 )
             )
    )
  )

# ---------------------------------------------------------------------
# 4. Serveur
# ---------------------------------------------------------------------
server <- function(input, output, session) {
  
  base <- reactive({
    x <- d
    if (input$region != "Toutes") x <- x[x$region == input$region, ]
    validate(need(nrow(x) > 0, "Aucun musée ne correspond à ce filtre."))
    x
  })
  
  serie <- reactive({
    base() |>
      group_by(annee) |>
      summarise(total = sum(total), payant = sum(payant), gratuit = sum(gratuit),
                .groups = "drop")
  })
  
  val <- function(s, col, a) {
    z <- s[[col]][s$annee == a]
    if (length(z) == 0) NA_real_ else z
  }
  

  output$p1 <- renderPlot({
    s <- serie()
    ggplot(s, aes(annee, total)) +
      geom_line(color = blanc, linewidth = 1.3) +
      geom_point(color = blanc, size = 3.5) +
      scale_x_continuous(breaks = annees) +
      scale_y_continuous(labels = axe_court, limits = c(0, NA),
                         expand = expansion(mult = c(0, 0.08))) +
      labs(title = "Entrées annuelles dans les musées",
           subtitle = ifelse(input$region == "Toutes", "France entière", input$region),
           x = NULL, y = "Entrées") +
      theme_marine()
  }, res = 96)
  
  output$fiche1 <- renderUI({
    hover <- input$hover1
    if (is.null(hover)) return(NULL)
    pt <- nearPoints(serie(), hover, xvar = "annee", yvar = "total",
                     threshold = 25, maxpoints = 1)
    if (nrow(pt) == 0) return(NULL)
    div(class = "fiche",
        style = paste0("left:", hover$coords_css$x + 12, "px; top:", hover$coords_css$y + 12, "px;"),
        strong(pt$annee), br(), fmt_n(pt$total), " entrées")
  })
  
  output$com1 <- renderText({
    s <- serie()
    a19 <- val(s, "total", 2019); a20 <- val(s, "total", 2020)
    a21 <- val(s, "total", 2021); a22 <- val(s, "total", 2022)
    a24 <- val(s, "total", 2024)
    avant <- s$total[s$annee <= 2019]
    if (any(is.na(c(a19, a20, a24))) || length(avant) < 2)
      return("Données incomplètes pour cette sélection.")
    
    stable <- max(avant) / max(min(avant), 1) < 1.15
    ratio <- a19 / max(a20, 1)
    chute <- if (ratio >= 2.5) "près de trois fois moins"
    else if (ratio >= 1.7) "environ deux fois moins"
    else if (ratio > 1.15) "nettement moins"
    else "à peine moins"
    niveau <- if (a24 / a19 > 1.03) "dépasse"
    else if (a24 / a19 < 0.97) "reste en dessous de"
    else "retrouve à peu près"
    
    txt <- paste0(
      if (stable) "De 2014 à 2019, la fréquentation reste globalement stable. "
      else "De 2014 à 2019, la fréquentation fluctue sans tendance très nette. ",
      "En 2020, la crise sanitaire fait chuter les entrées : il y en a ", chute, " qu'en 2019. ",
      if (!is.na(a21) && !is.na(a22) && a21 > a20 && a22 > a21)
        "La reprise arrive en 2021 et se confirme en 2022. " else "",
      "En 2024, le niveau ", niveau, " celui de 2019. ")
    txt
  })
  

  output$p2 <- renderPlot({
    s <- serie()
    long <- rbind(
      data.frame(annee = s$annee, type = "Entrées payantes",  v = s$payant),
      data.frame(annee = s$annee, type = "Entrées gratuites", v = s$gratuit))
    long$type <- factor(long$type, levels = c("Entrées gratuites", "Entrées payantes"))
    ggplot(long, aes(factor(annee), v, fill = type)) +
      geom_col(width = 0.75) +
      scale_fill_manual(values = c("Entrées payantes" = blanc, "Entrées gratuites" = bleu_clair),
                        breaks = c("Entrées payantes", "Entrées gratuites"), name = NULL) +
      scale_y_continuous(labels = axe_court, expand = expansion(mult = c(0, 0.05))) +
      labs(title = "Entrées payantes et gratuites",
           subtitle = ifelse(input$region == "Toutes", "France entière", input$region),
           x = NULL, y = "Entrées") +
      theme_marine()
  }, res = 96)
  
  output$com2 <- renderText({
    s <- serie()
    p19 <- val(s, "payant", 2019); p24 <- val(s, "payant", 2024)
    g19 <- val(s, "gratuit", 2019); g24 <- val(s, "gratuit", 2024)
    if (any(is.na(c(p19, p24, g19, g24))) || p19 == 0 || g19 == 0)
      return("Données insuffisantes pour comparer payant et gratuit sur cette sélection.")
    part <- s$gratuit / (s$payant + s$gratuit)
    lo <- round(min(part) * 10); hi <- round(max(part) * 10)
    part_txt <- if (lo == hi) paste0("environ ", lo, " entrées sur 10")
    else paste0("entre ", lo, " et ", hi, " entrées sur 10")
    moteur <- if (p24 / p19 > g24 / g19) "payantes" else "gratuites"
    paste0(
      "Les entrées gratuites représentent ", part_txt, " selon les années : la gratuité pèse ", "lourd dans la fréquentation des musées. La baisse de 2020 touche les deux types d'entrées. ","Depuis 2019, ce sont les entrées ", moteur, " qui ont le plus progressé.")
  })
  

  top10 <- reactive({
    d |>
      filter(annee == as.integer(input$annee)) |>
      arrange(desc(total)) |>
      slice_head(n = 10) |>
      mutate(nom_net = trimws(gsub("\\s*\\([^)]*\\)", "", nom)),
             etiquette = vapply(nom_net, function(x) paste(strwrap(x, 34), collapse = "\n"), ""),
             etiquette = make.unique(etiquette),
             etiquette = factor(etiquette, levels = rev(etiquette)))
  })
  
  output$p3 <- renderPlot({
    t <- top10()
    ggplot(t, aes(total, etiquette)) +
      geom_col(fill = blanc, width = 0.6) +
      scale_x_continuous(labels = axe_court, expand = expansion(mult = c(0, 0.05))) +
      labs(title = paste("Les 10 musées les plus fréquentés en", input$annee),
           x = "Entrées", y = NULL) +
      theme_marine() +
      theme(axis.text.y = element_text(size = 11, lineheight = 0.9),
            panel.grid.major.y = element_blank())
  }, res = 96)
  
  output$com3 <- renderText({
    a <- as.integer(input$annee)
    t <- top10()
    n <- sum(d$annee == a)
    paste0(
      "Une petite poignée de musées domine nettement : ", t$nom_net[1], " arrive en tête, suivi de ", t$nom_net[2], ". Le premier attire environ ", round(t$total[1] / t$total[10]), " fois plus de visiteurs que le dixième.")
  })
  

  distrib <- reactive({
    x <- d[d$annee == as.integer(input$annee), ]
    x[x$total > 0, ]
  })
  
  output$p4 <- renderPlot({
    h <- distrib()
    ggplot(h, aes(total)) +
      geom_histogram(binwidth = 0.5, boundary = 0, fill = blanc, color = bleu) +
      scale_x_log10(breaks = 10^(2:7), labels = axe_court) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
      labs(title = paste("Répartition des musées selon leur fréquentation en", input$annee),
           subtitle = "Échelle logarithmique : chaque classe multiplie les entrées par environ 3",
           x = "Entrées annuelles (échelle logarithmique)", y = "Nombre de musées") +
      theme_marine()
  }, res = 96)
  
  output$com4 <- renderText({
    h <- distrib()
    bas <- floor(log10(h$total) / 0.5) * 0.5
    tab <- table(bas)
    lo <- as.numeric(names(tab)[which.max(tab)])
    n_million <- sum(h$total >= 1e6)
    gros <- if (n_million == 0) "aucun musée ne dépasse le million d'entrées"
    else if (n_million <= 15) "seule une poignée de musées dépasse le million d'entrées"
    else "quelques dizaines de musées seulement dépassent le million d'entrées"
    paste0(
      "La grande majorité des musées reçoit relativement peu de visiteurs : la classe la plus ",
      "remplie se situe entre environ ", fmt_n(signif(10^lo, 1)), " et ",
      fmt_n(signif(10^(lo + 0.5), 1)), " entrées par an. À l'autre extrémité, ", gros)
  })
  

  evol_reg <- reactive({
    fin <- as.integer(input$annee_fin)
    a <- d |> filter(annee == 2019) |> select(id, region, a = total)
    b <- d |> filter(annee == fin)  |> select(id, b = total)
    inner_join(a, b, by = "id") |>
      group_by(region) |>
      summarise(n = n(), a = sum(a), b = sum(b), .groups = "drop") |>
      filter(n >= 5, a > 0) |>
      mutate(var = (b / a - 1) * 100)
  })
  
  output$p5 <- renderPlot({
    e <- evol_reg()
    validate(need(nrow(e) > 0, "Pas assez de données."))
    ggplot(e, aes(var, reorder(region, var), fill = var >= 0)) +
      geom_col(width = 0.7) +
      geom_vline(xintercept = 0, color = blanc, linewidth = 1) +
      geom_text(aes(label = fmt_p(var), hjust = ifelse(var >= 0, -0.15, 1.15)),
                color = blanc, size = 3.8) +
      scale_fill_manual(values = c("TRUE" = blanc, "FALSE" = corail), guide = "none") +
      scale_x_continuous(labels = function(x) paste0(x, " %"), expand = expansion(mult = 0.15)) +
      labs(title = paste("Évolution des entrées entre 2019 et", input$annee_fin, "par région"),
           subtitle = "Musées présents les deux années ; régions avec au moins 5 musées",
           x = "Variation des entrées", y = NULL) +
      theme_marine() +
      theme(panel.grid.major.y = element_blank())
  }, res = 96)
  
  output$com5 <- renderText({
    e <- evol_reg()
    if (nrow(e) == 0) return("Pas assez de données.")
    haut <- e[which.max(e$var), ]; bas <- e[which.min(e$var), ]
    nb_baisse <- sum(e$var < 0)
    paste0(
      "Le rebond n'est pas le même partout. La meilleure progression est en ", haut$region, " (",
      fmt_p(haut$var), "), la moins favorable en ", bas$region, " (", fmt_p(bas$var), "). ",
      nb_baisse, " régions sur ", nrow(e), " n'ont pas retrouvé leur niveau de 2019.")
  })
}

shinyApp(ui, server)

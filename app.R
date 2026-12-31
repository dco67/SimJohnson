# Virgule décimale dans les graphiques, sans toucher aux curseurs de Shiny
# (sliderInput formate ses valeurs avec format(), qui suit l'option OutDec).
renderPlot <- function(expr, ..., env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  expr <- bquote({
    .op <- options(OutDec = ","); on.exit(options(.op), add = TRUE)
    .p <- .(expr)
    if (inherits(.p, c("ggplot", "grob", "gtable", "recordedplot"))) print(.p)
    invisible(NULL)
  })
  shiny::renderPlot(expr, ..., env = env, quoted = TRUE)
}
# Tableaux et sorties texte en français : virgule décimale, pagination traduite
datatable <- function(data, ..., options = list()) {
  if (is.data.frame(data)) data[] <- lapply(data, function(x) if (is.numeric(x))
    vapply(x, function(v) if (is.na(v)) "" else sub(".", ",", format(round(v, 4), scientific = FALSE, trim = TRUE), fixed = TRUE), "") else x)
  if (is.null(options$language)) options$language <- list(
    paginate = list(previous = "Précédent", "next" = "Suivant"), search = "Rechercher :",
    info = "Lignes _START_ à _END_ sur _TOTAL_", infoEmpty = "Aucune ligne",
    lengthMenu = "Afficher _MENU_ lignes", emptyTable = "Aucune donnée")
  DT::datatable(data, ..., options = options)
}
virgule_txt <- function(s) gsub("([0-9])\\.([0-9])", "\\1,\\2", s)
renderText <- function(expr, ..., env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  expr <- bquote(virgule_txt(paste(.(expr), collapse = " ")))
  shiny::renderText(expr, ..., env = env, quoted = TRUE)
}
renderPrint <- function(expr, ..., env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  expr <- bquote(virgule_txt(paste(utils::capture.output(.(expr)), collapse = "\n")))
  shiny::renderText(expr, ..., env = env, quoted = TRUE)
}
library(shiny)
library(SuppDists)
library(shinyWidgets)
library(ggplot2)
library(DT)

# Moments théoriques exacts d'une loi de Johnson, calculés par intégration sur Z ~ N(0, 1).
# (SuppDists::sJohnson() renvoie une asymétrie de signe inversé pour la famille SU.)
x_johnson <- function(z, p) {
  u <- (z - p$gamma) / p$delta
  switch(as.character(p$type),
    SN = p$xi + p$lambda * u,
    SL = p$xi + p$lambda * exp(u),
    SU = p$xi + p$lambda * sinh(u),
    SB = p$xi + p$lambda / (1 + exp(-u)))
}
sJohnson2 <- function(parms) {
  s <- SuppDists::sJohnson(parms = parms)
  E <- function(g) integrate(function(z) g(x_johnson(z, parms)) * dnorm(z), -12, 12, subdivisions = 500L, rel.tol = 1e-10, stop.on.error = FALSE)$value
  m <- E(identity)
  v <- E(function(x) (x - m)^2)
  s$Mean <- m; s$Variance <- v; s$SD <- sqrt(v)
  s$Skewness...sqrtB1 <- E(function(x) (x - m)^3) / v^1.5
  s$Kurtosis...B2.minus.3 <- E(function(x) (x - m)^4) / v^2 - 3
  s
}

skewness <- function(x) { m <- mean(x); s <- sqrt(mean((x - m)^2)); mean((x - m)^3) / s^3 }
kurtosis <- function(x) { m <- mean(x); s2 <- mean((x - m)^2); mean((x - m)^4) / s2^2 }

# p_X(x) = \frac{\delta}{\sqrt{2\pi((x-xi)^2 + lambda^2)}}exp[-0.5(\gamma + \delta ln(\frac{x-xi + \sqrt{(x-xi)^2 + lambda^2}}{lambda}))^2].

ui <- fluidPage(
  tags$head(tags$style(HTML("body { font-size: 17px; } table.dataTable { font-size: 16px; }"))),
  # Lien vers le manuel
  div(class = "titre-et-manuel",
    tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .titre-et-manuel { display: flex; align-items: center; justify-content: space-between; gap: 20px; }
  .titre-et-manuel a.lien-manuel { margin-left: auto; }
  @media (max-width: 600px) { .titre-et-manuel { flex-wrap: wrap; row-gap: 0; } }
"))),
    titlePanel(h3("Le système de Johnson"), windowTitle = "Le système de Johnson"),
    tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
      title = "Ouvrir le manuel : La distribution de Johnson",
      href = "https://dcstats.org/simJohnson/")),
  withMathJax(),
  tags$div(HTML("<script type='text/x-mathjax-config' >
                MathJax.Hub.Config({
                tex2jax: {inlineMath: [['$','$'], ['\\\\(','\\\\)']]}
                });
                </script >
                ")),
  sidebarLayout(
    sidebarPanel(
      fluidRow(
        column(
          6,
          switchInput(
            inputId = "input_type",
            label = "Entrée",
            onLabel = "Curseur",
            offLabel = "Numérique",
            value = TRUE,
            size = "mini"
          )
        ),
        column(3,
          offset = 3,
          actionBttn("reset_button",
            "Réinit",
            icon = icon("refresh"),
            class = "btn-danger",
            style = "bordered",
            size = "xs",
            color = "default"
          )
        )
      ),
      conditionalPanel(
        condition = "input.input_type == true",
        sliderInput("gamma",
          "$\\gamma$:",
          min = -10,
          max = 10,
          step = 0.1,
          value = 0
        ),
        sliderInput("delta",
          "$\\delta$:",
          min = 0.1,
          max = 20,
          step = 0.1,
          value = 1
        ),
        sliderInput("xi",
          "$\\xi$:",
          min = -3,
          max = 3,
          step = 0.1,
          value = 0
        ),
        sliderInput("lambda",
          "$\\lambda$",
          min = 0.1,
          max = 10,
          step = 0.1,
          value = 1
        )
      ),
      conditionalPanel(
        condition = "input.input_type == false",
        numericInput("gamma_num",
          "$\\gamma$:",
          min = -10,
          max = 10,
          step = 0.1,
          value = 0,
          width = 150
        ),
        numericInput("delta_num",
          "$\\delta$:",
          min = 0.1,
          max = 20,
          step = 0.1,
          value = 1,
          width = 150
        ),
        numericInput("xi_num",
          "$\\xi$:",
          min = -3,
          max = 3,
          step = 0.1,
          value = 0,
          width = 150
        ),
        numericInput("lambda_num",
          "$\\lambda$:",
          min = 0.1,
          max = 10,
          step = 0.1,
          value = 1,
          width = 150
        )
      ),
      radioButtons("type",
        "Type:",
        choices = c("SN", "SL", "SU", "SB"),
        selected = "SN",
        inline = TRUE
      ),
      switchInput(
        inputId = "input_mode",
        label = "Données",
        onLabel = "Générées",
        offLabel = "Chargées",
        value = TRUE,
        size = "mini"
      ),
      conditionalPanel(
        condition = "input.input_mode == true",
        numericInput("num_observations",
          "# Données à générer:",
          value = 100,
          min = 4,
          max = 10000,
          width = 150
        ),
        fluidRow(
          column(
            6,
            actionBttn(
              inputId = "generate_button",
              label = "Générer",
              style = "unite",
              color = "primary",
              icon = icon("sliders"),
              size = "sm"
            )
          ),
          column(
            6,
            downloadBttn(
              outputId = "download_data",
              label = "Télécharger",
              style = "unite",
              color = "default",
              icon = icon("download"),
              size = "sm"
            )
          )
        )
      ),
      conditionalPanel(
        condition = "input.input_mode == false",
        fileInput("file1", "Fichier:",
          accept = c(
            "text/csv",
            "text/comma-separated-values,text/plain",
            ".csv"
          )
        ),
        helpText(
          "Estimation initiale par la méthode des quantiles :"
        ),
        DTOutput("fittedParams")
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Introduction",
          wellPanel(
            style = "background-color:#f5f9fc;",
            h4("Pourquoi utiliser la distribution de Johnson ?"),
            p(
              "La famille de Johnson permet de représenter une très grande variété ",
              "de distributions continues à partir d'une transformation de la distribution normale."
            ),
            p(
              "Elle est particulièrement utile lorsque les données présentent de l'asymétrie, ",
              "une forme plus ou moins aplatie ou concentrée que la normale, ou encore ",
              "des limites naturelles à leur domaine de variation."
            )
          ),
          h4("Principe général"),
          p(
            "La famille de Johnson repose sur une transformation d'une variable ",
            "X en une variable normale standardisée Z :"
          ),
          tags$div(
            style = "text-align:center; font-size:120%;",
            HTML(
              "$$Z = \\gamma + \\delta \\log f(U),
      \\qquad
      U = \\frac{X-\\xi}{\\lambda}$$"
            )
          ),
          p(
            "La fonction f(U) détermine la famille de Johnson utilisée. ",
            "Les quatre familles permettent de représenter des distributions ",
            "ayant des formes et des domaines différents."
          ),
          h4("Les quatre familles"),
          tags$table(
            class = "table table-bordered table-striped",
            tags$thead(
              tags$tr(
                tags$th("Type"),
                tags$th("Famille"),
                tags$th("Domaine"),
                tags$th("Caractéristique principale")
              )
            ),
            tags$tbody(
              tags$tr(
                tags$td(tags$b("SN")),
                tags$td("Normale"),
                tags$td("Non borné"),
                tags$td("Distribution normale")
              ),
              tags$tr(
                tags$td(tags$b("SL")),
                tags$td("Lognormale"),
                tags$td("Borné inférieurement"),
                tags$td("Distribution généralement asymétrique")
              ),
              tags$tr(
                tags$td(tags$b("SU")),
                tags$td("Non bornée"),
                tags$td("Non borné"),
                tags$td("Permet une grande variété d'asymétries et de formes")
              ),
              tags$tr(
                tags$td(tags$b("SB")),
                tags$td("Bornée"),
                tags$td("Borné aux deux extrémités"),
                tags$td("Adaptée aux variables dont les valeurs sont limitées")
              )
            )
          ),
          h4("Les quatre paramètres"),
          tags$ul(
            tags$li(
              HTML(
                "<b>&gamma; (gamma)</b> : paramètre de forme. ",
                "Il contribue notamment à déterminer l'asymétrie de la distribution."
              )
            ),
            tags$li(
              HTML(
                "<b>&delta; (delta)</b> : paramètre de forme, avec ",
                "&delta; &gt; 0. Il modifie la forme générale de la distribution."
              )
            ),
            tags$li(
              HTML(
                "<b>&xi; (xi)</b> : paramètre de localisation. ",
                "Il déplace la distribution sur l'axe horizontal."
              )
            ),
            tags$li(
              HTML(
                "<b>&lambda; (lambda)</b> : paramètre d'échelle, avec ",
                "&lambda; &gt; 0. Il agit sur la dispersion de la distribution."
              )
            )
          ),
          wellPanel(
            style = "background-color:#eef7ee;",
            h4("Comment utiliser l'application ?"),
            tags$ol(
              tags$li(
                "Choisissez d'abord une famille de Johnson : SN, SL, SU ou SB."
              ),
              tags$li(
                "Modifiez un seul paramètre à la fois et observez son effet ",
                "sur la densité et sur le diagramme Q-Q."
              ),
              tags$li(
                "Générez ensuite un échantillon afin de comparer la distribution ",
                "théorique aux données observées."
              ),
              tags$li(
                "Enfin, utilisez l'onglet Ajustement pour estimer une distribution ",
                "de Johnson à partir de données."
              )
            )
          ),
          h4("Ce qu'il faut retenir"),
          p(
            "La distribution de Johnson n'est donc pas une distribution unique, ",
            "mais une famille de distributions. Le choix de la famille et des ",
            "paramètres permet de produire des formes très différentes tout en ",
            "conservant un lien avec la distribution normale."
          ),
          h5("Références"),
          tags$ul(
            tags$li(
              "Johnson, N. L. (1949). Systems of frequency curves generated ",
              "by methods of translation. Biometrika, 36(1/2), 149-176."
            ),
            tags$li(
              "Johnson, N. L., Kotz, S., & Balakrishnan, N. (1995). ",
              "Continuous Univariate Distributions (Vol. 2). Wiley."
            )
          )
        ),
        tabPanel(
          "Explorer",
          wellPanel(
            style = "background-color:#f5f9fc;",
            h4("Explorer une distribution de Johnson"),
            p(
              "Choisissez une famille et modifiez les paramètres dans le panneau de gauche. ",
              "Commencez par changer un seul paramètre à la fois afin d'en observer l'effet."
            ),
            p(
              "Les graphiques du haut décrivent la distribution théorique. ",
              "Les graphiques du bas montrent ce qui se produit lorsqu'on en tire un échantillon."
            )
          ),
          h4("1. Distribution théorique"),
          fluidRow(
            column(
              width = 6,
              plotOutput("distPlot")
            ),
            column(
              width = 6,
              plotOutput("qqPlot")
            )
          ),
          uiOutput("theoretical_interpretation"),
          tags$hr(),
          h4("2. Échantillon observé"),
          uiOutput("sample_outdated_warning"),
          conditionalPanel(
            condition = "input.input_mode == true",
            p(
              "Cliquez sur Générer pour tirer un échantillon à partir de la ",
              "distribution théorique définie ci-dessus."
            ),
            fluidRow(
              column(
                width = 6,
                plotOutput("histPlot")
              ),
              column(
                width = 6,
                plotOutput("qqPlot_generated")
              )
            )
          ),
          conditionalPanel(
            condition = "input.input_mode == false",
            p(
              "Les graphiques suivants décrivent les données contenues dans ",
              "le fichier chargé."
            ),
            fluidRow(
              column(
                width = 6,
                plotOutput("histPlot_sample")
              ),
              column(
                width = 6,
                plotOutput("qqPlot_sample")
              )
            )
          ),
          uiOutput("sample_interpretation"),
          tags$hr(),
          conditionalPanel(
            condition = "input.input_mode == true",
            h4("3. Comparer théorie et observations"),
            DT::DTOutput("statsOutput")
          )
        ),
        tabPanel(
          "Ajustement",
          wellPanel(
            style = "background-color:#f5f9fc;",
            h4("Ajuster une distribution de Johnson"),
            p(
              "Cet onglet permet d'estimer la distribution de Johnson qui décrit ",
              "le mieux les données générées ou chargées."
            ),
            p(
              "L'ajustement comporte trois étapes : estimer les paramètres, ",
              "examiner la superposition des distributions, puis vérifier ",
              "graphiquement la qualité de l'ajustement."
            )
          ),
          h4("1. Choisir une méthode d'ajustement"),
          fluidRow(
            column(
              width = 6,
              selectInput(
                "fit_method",
                "Méthode d'ajustement :",
                choices = c(
                  "Quantiles" = "quant",
                  "Moments" = "find"
                ),
                selected = "quant"
              ),
              actionButton(
                "fit_button",
                "Ajuster la distribution",
                class = "btn-primary"
              ),
              uiOutput("fit_erreur")
            ),
            column(
              width = 6,
              uiOutput("fit_method_help")
            )
          ),
          tags$hr(),
          h4("2. Paramètres estimés"),
          fluidRow(
            column(
              width = 5,
              DT::DTOutput("fit_comparison")
            ),
            column(
              width = 7,
              uiOutput("fit_interpretation")
            )
          ),
          tags$hr(),
          h4("3. Examiner la qualité de l'ajustement"),
          fluidRow(
            column(
              width = 6,
              plotOutput("fit_hist")
            ),
            column(
              width = 6,
              plotOutput("fit_qq")
            )
          ),
          uiOutput("fit_diagnostic")
        )
      )
    )
  )
)


server <- function(input, output, session) {
  observeEvent(input$reset_button, {
    updateSliderInput(session, "gamma", value = 0)
    updateSliderInput(session, "delta", value = 1)
    updateSliderInput(session, "xi", value = 0)
    updateSliderInput(session, "lambda", value = 1)

    updateNumericInput(session, "gamma_num", value = 0)
    updateNumericInput(session, "delta_num", value = 1)
    updateNumericInput(session, "xi_num", value = 0)
    updateNumericInput(session, "lambda_num", value = 1)

    updateSwitchInput(session, "input_type", value = TRUE)
    updateSwitchInput(session, "input_mode", value = TRUE)
    updateRadioButtons(session, "type", selected = "SN")
    updateNumericInput(session, "num_observations", value = 100)
  })

  observe({
    if (input$input_mode) {
      output$data <- reactive({
        generate_observations()
      })
    } else {
      output$data <- reactive({
        req(input$file1)
        data <- read.csv(input$file1$datapath)
        if (!"x" %in% names(data) || !is.numeric(data$x)) {
          showNotification("Le fichier doit contenir une variable numérique nommée 'x'.", type = "error")
          return(NULL)
        }
        return(data$x)
      })
    }
  })


  output$fit_method_help <- renderUI({
    texte <- switch(input$fit_method,
      find = tagList(
        tags$b("Méthode des moments"),
        p(
          "L'ajustement cherche une distribution de Johnson dont les premiers ",
          "moments reproduisent ceux des données."
        ),
        p(
          "Cette méthode met donc directement l'accent sur la moyenne, ",
          "la dispersion, l'asymétrie et la kurtose."
        )
      ),
      quant = tagList(
        tags$b("Méthode des quantiles"),
        p(
          "L'ajustement utilise les quantiles observés pour déterminer ",
          "les paramètres de la distribution."
        ),
        p(
          "Cette méthode décrit la forme de la distribution à partir ",
          "de la position de plusieurs points de sa distribution cumulative."
        )
      )
    )

    wellPanel(
      style = "background-color:#eef7ee;",
      texte
    )
  })


  erreur_fit <- reactiveVal(NULL)
  output$fit_erreur <- renderUI({
    req(erreur_fit())
    div(class = "alert alert-warning", style = "margin-top:12px;", erreur_fit())
  })

  fit_distribution <- eventReactive(input$fit_button, {
    erreur_fit(NULL)
    # Récupérer les données à ajuster
    if (input$input_mode) {
      sample <- generated_sample()

      data <- sample$observations
      generation_params <- sample$params
    } else {
      req(input$file1)

      data <- read.csv(input$file1$datapath)$x
      generation_params <- NULL
    }

    # Vérifier qu'il y a suffisamment d'observations
    if (is.null(data) || length(data) < 4) {
      showNotification(
        "Il faut au moins 4 observations pour l'ajustement.",
        type = "warning"
      )

      return(NULL)
    }

    # Ajuster la distribution de Johnson
    tryCatch(
      {
        fit <- JohnsonFit(
          data,
          moment = input$fit_method
        )

        if (is.null(fit) || !is.list(fit)) {
          erreur_fit("L'ajustement n'a pas convergé. Essayez une autre méthode.")
          return(NULL)
        }

        # Si les données ont été générées, comparer les paramètres
        # estimés aux paramètres qui ont réellement servi à les générer
        if (input$input_mode) {
          current_params <- generation_params

          diff_gamma <- abs(fit$gamma - current_params$gamma) /
            max(1, abs(current_params$gamma))

          diff_delta <- abs(fit$delta - current_params$delta) /
            max(1, abs(current_params$delta))

          diff_xi <- abs(fit$xi - current_params$xi) /
            max(1, abs(current_params$xi))

          diff_lambda <- abs(fit$lambda - current_params$lambda) /
            max(1, abs(current_params$lambda))

          if (fit$type != current_params$type) {
            showNotification(
              sprintf(
                paste0(
                  "Le type estimé (%s) est différent du type ",
                  "ayant servi à générer les données (%s)."
                ),
                fit$type,
                current_params$type
              ),
              type = "warning"
            )
          }

          if (any(c(
            diff_gamma,
            diff_delta,
            diff_xi,
            diff_lambda
          ) > 0.5)) {
            showNotification(
              paste0(
                "Certains paramètres estimés diffèrent fortement ",
                "des paramètres ayant servi à générer les données."
              ),
              type = "warning"
            )
          }
        }

        return(
          list(
            fit = fit,
            data = data,
            original_params = generation_params
          )
        )
      },
      error = function(e) {
        erreur_fit(paste0(
          "L'ajustement a échoué (", e$message, "). ",
          if (input$fit_method == "find")
            "La méthode des moments échoue souvent lorsque l'asymétrie ou la voussure observées sont fortes : essayez la méthode des quantiles."
          else "Essayez un échantillon plus grand."))
        return(NULL)
      }
    )
  })

  parms <- reactive({
    if (input$input_type) {
      list(
        gamma = input$gamma,
        delta = input$delta,
        xi = input$xi,
        lambda = input$lambda,
        type = input$type
      )
    } else {
      list(
        gamma = input$gamma_num,
        delta = input$delta_num,
        xi = input$xi_num,
        lambda = input$lambda_num,
        type = input$type
      )
    }
  })

  generated_sample <- eventReactive(input$generate_button, {
    params <- parms()
    n <- input$num_observations

    observations <- rJohnson(
      n,
      parms = params
    )

    list(
      observations = observations,
      params = params,
      n = n
    )
  })

  generate_observations <- reactive({
    generated_sample()$observations
  })

  observeEvent(input$file1, {
    req(input$file1)
    data <- read.csv(input$file1$datapath)
    if (!"x" %in% names(data) || !is.numeric(data$x)) {
      showNotification("Le fichier doit contenir une variable numérique nommée 'x'.", type = "error")
      return(NULL)
    }
    fit <- JohnsonFit(data$x, moment = "quant")

    updateSliderInput(session, "gamma", value = fit$gamma)
    updateSliderInput(session, "delta", value = fit$delta)
    updateSliderInput(session, "xi", value = fit$xi)
    updateSliderInput(session, "lambda", value = fit$lambda)

    updateNumericInput(session, "gamma_num", value = fit$gamma)
    updateNumericInput(session, "delta_num", value = fit$delta)
    updateNumericInput(session, "xi_num", value = fit$xi)
    updateNumericInput(session, "lambda_num", value = fit$lambda)

    updateRadioButtons(session, "type", selected = fit$type)

    output$fittedParams <- DT::renderDT({
      formatted_params <- sub(".", ",", sprintf("%.4f", unlist(fit[c("gamma", "delta", "xi", "lambda")])), fixed = TRUE)
      formatted_params <- c(formatted_params, fit$type)
      datatable(
        data.frame(
          Paramètre = c("γ", "δ", "ξ", "λ", "Type"),
          Valeur = formatted_params
        ),
        options = list(
          dom = "t",
          paging = FALSE,
          searching = FALSE,
          info = FALSE,
          columnDefs = list(
            list(
              targets = 1,
              className = "dt-center"
            )
          )
        )
      )
    })

    output$histPlot_sample <- renderPlot({
      observations <- data$x

      df <- data.frame(x = observations)
      bins <- length(hist(observations, breaks = "FD")$breaks)

      p <- ggplot(df, aes(x)) +
        geom_histogram(aes(y = after_stat(density)),
          bins = bins,
          fill = "lightblue",
          color = "black"
        ) +
        labs(
          title = "Distribution de X",
          x = "X",
          y = "Densité"
        ) +
        theme_minimal() +
        theme(
          axis.line = element_line(color = "black", linewidth = 0.5),
          axis.text = element_text(size = 12),
          axis.title = element_text(size = 14),
          plot.title = element_text(size = 16, face = "bold"),
          legend.position.inside = "right",
          legend.justification = c(1, 1), # Justification for the position
          legend.text = element_text(size = 12)
        )

      p <- p + stat_function(
        fun = dnorm,
        args = list(mean = mean(df$x), sd = sd(df$x)),
        aes(color = "Normale"), show.legend = TRUE
      ) +
        geom_density(aes(color = "Observée"), alpha = 0.3, show.legend = TRUE) +
        scale_color_manual(
          values = c("Normale" = "red", "Observée" = "darkblue"),
          name = "Courbe...",
          labels = c("Normale", "Observée")
        ) +
        guides(color = guide_legend(override.aes = list(
          linetype = c("solid", "solid"),
          shape = c(NA, NA)
        )))

      print(p)
    })


    output$qqPlot_sample <- renderPlot({
      observations <- data$x
      df <- data.frame(Observations = observations)

      ggplot(df, aes(sample = Observations)) +
        geom_qq() +
        geom_qq_line(color = "red", linetype = "dashed") +
        labs(
          title = "Q-Q plot de l'échantillon",
          x = "Quantiles théoriques (Normale)",
          y = "Quantiles observés"
        ) +
        theme_minimal() +
        theme(
          axis.line = element_line(color = "black", linewidth = 0.5),
          axis.text = element_text(size = 12),
          axis.title = element_text(size = 14),
          plot.title = element_text(size = 16, face = "bold")
        )
    })
  })

  output$distPlot <- renderPlot({
    params <- parms()
    x_range <- qJohnson(c(0.001, 0.999), parms = params)
    x <- seq(x_range[1], x_range[2], length.out = 1000)
    y <- dJohnson(x, parms = params)

    df <- data.frame(x = x, y = y)

    ggplot(df, aes(x = x, y = y)) +
      geom_line() +
      labs(
        title = paste("Distribution de Johnson - Type:", input$type),
        x = "X",
        y = "Densité"
      ) +
      theme_minimal() +
      theme(
        axis.line = element_line(color = "black", linewidth = 0.5),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        plot.title = element_text(size = 16, face = "bold")
      )
  })

  output$qqPlot <- renderPlot({
    params <- parms()
    st <- sJohnson2(parms = params)   # moyenne et écart-type théoriques
    theoretical_quantiles <- qJohnson(ppoints(1000), parms = params)
    normal_quantiles <- qnorm(ppoints(1000), mean = st$Mean, sd = st$SD)
    df <- data.frame(
      Theoretical_Normal_Quantiles = normal_quantiles,
      Theoretical_Johnson_Quantiles = theoretical_quantiles
    )

    ggplot(df, aes(x = Theoretical_Normal_Quantiles, y = Theoretical_Johnson_Quantiles)) +
      geom_point(color = "blue") +
      geom_abline(intercept = 0, slope = 1, color = "red") +
      labs(
        title = "Écart par rapport à la normalité",
        x = "Quantiles théoriques (Normale)",
        y = "Quantiles théoriques (Johnson)"
      ) +
      theme_minimal() +
      theme(
        axis.line = element_line(color = "black", linewidth = 0.5),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        plot.title = element_text(size = 16, face = "bold")
      )
  })

  output$statsOutput <- DT::renderDT({
    sample <- generated_sample()

    params <- sample$params
    observations <- sample$observations

    stats <- sJohnson2(parms = params)

    stats_generated <- c(
      mean = round(mean(observations), 4),
      sd = round(sd(observations), 4),
      skewness = round(skewness(observations), 4),
      kurtosis = round(kurtosis(observations) - 3, 4)
    )

    df <- data.frame(
      Statistiques = c(
        "Moyenne",
        "Écart-type",
        "Asymétrie",
        "Excès de voussure"
      ),
      Théoriques = c(round(stats$Mean, 4), round(stats$SD, 4), round(stats$Skewness...sqrtB1, 4), round(stats$Kurtosis...B2.minus.3, 4)),
      Observées = c(stats_generated["mean"], stats_generated["sd"], stats_generated["skewness"], stats_generated["kurtosis"])
    )
    rownames(df) <- NULL
    options("digits" = 4)

    datatable(df,
      caption = htmltools::tags$caption(
        style = "caption-side: bottom; text-align: center;",
        htmltools::em(h4("Paramètres de la distribution théorique et statistiques des données générées"))
      ),
      class = "cell-border stripe",
      options = list(
        dom = "t",
        paging = FALSE,
        searching = FALSE,
        info = FALSE,
        autoWidth = TRUE,
        columnDefs = list(
          list(width = "100px", targets = "_all")
        )
      )
    )
  })

  output$histPlot <- renderPlot({
    observations <- generate_observations()

    df <- data.frame(x = observations)
    bins <- length(hist(observations, breaks = "FD")$breaks)

    p <- ggplot(df, aes(x)) +
      geom_histogram(aes(y = after_stat(density)),
        bins = bins,
        fill = "lightblue",
        color = "black"
      ) +
      labs(
        title = "Distribution de X",
        x = "X",
        y = "Densité"
      ) +
      theme_minimal() +
      theme(
        axis.line = element_line(color = "black", linewidth = 0.5),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        plot.title = element_text(size = 16, face = "bold"),
        legend.position = c(.55, .7),
        legend.justification = c(-1, -1), # Justification for the position
        legend.text = element_text(size = 12)
      )

    p <- p + stat_function(
      fun = dnorm,
      args = list(mean = mean(df$x), sd = sd(df$x)),
      aes(color = "Normale"), show.legend = TRUE
    ) +
      geom_density(aes(color = "Observée"), alpha = 0.3, show.legend = TRUE) +
      scale_color_manual(
        values = c("Normale" = "red", "Observée" = "darkblue"),
        name = "Courbe...",
        labels = c("Normale", "Observée")
      ) +
      guides(color = guide_legend(override.aes = list(
        linetype = c("solid", "solid"),
        shape = c(NA, NA)
      )))
    print(p)
  })


  output$qqPlot_generated <- renderPlot({
    observations <- generate_observations()
    df <- data.frame(Observations = observations)

    ggplot(df, aes(sample = Observations)) +
      geom_qq() +
      geom_qq_line(color = "red", linetype = "dashed") +
      labs(
        title = "Q-Q plot de l'échantillon",
        x = "Quantiles théoriques (Normale)",
        y = "Quantiles observés"
      ) +
      theme_minimal() +
      theme(
        axis.line = element_line(color = "black", linewidth = 0.5),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        plot.title = element_text(size = 16, face = "bold")
      )
  })


  # Histogramme avec courbes ajustées
  output$fit_qq <- renderPlot({
    req(fit_distribution())
    fit_data <- fit_distribution()
    if (is.null(fit_data) || is.null(fit_data$fit)) {
      return(NULL)
    }

    fit <- fit_data$fit
    data <- fit_data$data

    tryCatch(
      {
        theoretical_quantiles <- qJohnson(ppoints(length(data)), parms = fit)

        ggplot(
          data.frame(
            sample = sort(data),
            theoretical = sort(theoretical_quantiles)
          ),
          aes(x = theoretical, y = sample)
        ) +
          geom_point() +
          geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
          labs(
            title = "Q-Q Plot de l'ajustement",
            x = "Quantiles théoriques",
            y = "Quantiles observés"
          ) +
          theme_minimal()
      },
      error = function(e) {
        showNotification("Impossible de créer le Q-Q plot", type = "warning")
        return(NULL)
      }
    )
  })

  output$fit_hist <- renderPlot({
    req(fit_distribution())
    fit_data <- fit_distribution()
    if (is.null(fit_data) || is.null(fit_data$fit)) {
      return(NULL)
    }

    fit <- fit_data$fit
    data <- fit_data$data

    tryCatch(
      {
        df <- data.frame(x = data)
        bins <- length(hist(data, breaks = "FD", plot = FALSE)$breaks)

        p <- ggplot(df, aes(x)) +
          geom_histogram(aes(y = after_stat(density)),
            bins = bins,
            fill = "lightblue",
            color = "black"
          ) +
          geom_density(aes(color = "Observée"), linewidth = 1) +
          stat_function(
            fun = function(x) dJohnson(x, parms = fit),
            aes(color = "Johnson"),
            linewidth = 1
          ) +
          labs(
            title = paste("Ajustement par", switch(input$fit_method,
              find = "la méthode des moments",
              quant = "la méthode des quantiles"
            )),
            x = "X",
            y = "Densité"
          ) +
          scale_color_manual(
            values = c("Johnson" = "red", "Observée" = "blue"),
            name = "Distribution"
          ) +
          theme_minimal()

        print(p)
      },
      error = function(e) {
        showNotification("Impossible de créer l'histogramme", type = "warning")
        return(NULL)
      }
    )
  })

  # Tableau comparatif des méthodes
  output$fit_comparison <- DT::renderDT({
    req(fit_distribution())
    fit_data <- fit_distribution()
    fit <- fit_data$fit # Obtenir l'objet fit de la liste

    # Vérifier si fit est NULL ou si ses composants sont accessibles
    if (is.null(fit) || !all(c("gamma", "delta", "xi", "lambda", "type") %in% names(fit))) {
      # Retourner un tableau vide avec la structure correcte
      return(
        datatable(
          data.frame(
            Paramètre = character(0),
            Valeur = character(0)
          ),
          options = list(dom = "t")
        )
      )
    }

    # Si tout est OK, créer le tableau
    comparison <- data.frame(
      Paramètre = c("γ", "δ", "ξ", "λ", "Type"),
      Valeur = c(
        sub(".", ",", sprintf("%.4f", fit$gamma), fixed = TRUE),
        sub(".", ",", sprintf("%.4f", fit$delta), fixed = TRUE),
        sub(".", ",", sprintf("%.4f", fit$xi), fixed = TRUE),
        sub(".", ",", sprintf("%.4f", fit$lambda), fixed = TRUE),
        as.character(fit$type)
      ),
      stringsAsFactors = FALSE
    )

    datatable(comparison,
      options = list(
        dom = "t",
        columnDefs = list(list(
          className = "dt-center",
          targets = 1
        ))
      )
    )
  })

  output$theoretical_interpretation <- renderUI({
    params <- parms()

    stats <- sJohnson2(parms = params)

    skew <- stats$Skewness...sqrtB1
    kurt <- stats$Kurtosis...B2.minus.3

    skew_text <- if (abs(skew) < 0.10) {
      "La distribution est approximativement symétrique."
    } else if (skew > 0) {
      "La distribution présente une asymétrie positive : sa queue droite est la plus étendue."
    } else {
      "La distribution présente une asymétrie négative : sa queue gauche est la plus étendue."
    }

    kurt_text <- if (abs(kurt) < 0.20) {
      "Sa kurtose est proche de celle de la distribution normale."
    } else if (kurt > 0) {
      "Elle présente un excès de voussure positif par rapport à la normale."
    } else {
      "Elle présente un excès de voussure négatif par rapport à la normale."
    }

    wellPanel(
      style = "background-color:#eef7ee;",
      h5("Lecture guidée"),
      p(skew_text),
      p(kurt_text),
      p(
        "Le diagramme Q-Q montre directement comment les quantiles de cette ",
        "distribution s'écartent de ceux d'une distribution normale."
      )
    )
  })

  output$sample_interpretation <- renderUI({
    if (!input$input_mode) {
      return(
        wellPanel(
          style = "background-color:#fff8e8;",
          h5("Lecture guidée"),
          p(
            "L'histogramme décrit la forme empirique des données chargées. ",
            "La courbe normale superposée permet d'évaluer visuellement ",
            "les écarts par rapport à la normalité."
          ),
          p(
            "Le diagramme Q-Q complète cette lecture : des écarts systématiques ",
            "à la droite indiquent que la forme de la distribution diffère de la normale."
          )
        )
      )
    }

    observations <- generate_observations()

    req(observations)

    wellPanel(
      style = "background-color:#fff8e8;",
      h5("Lecture guidée"),
      p(
        paste0(
          "Cet échantillon contient ", length(observations),
          " observations. Sa forme ne reproduit pas exactement la distribution ",
          "théorique en raison de la variabilité d'échantillonnage."
        )
      ),
      p(
        "Augmentez la taille de l'échantillon et générez de nouvelles données. ",
        "Les caractéristiques observées tendront généralement à se rapprocher ",
        "des caractéristiques théoriques."
      )
    )
  })

  output$fit_interpretation <- renderUI({
    fit_data <- fit_distribution()
    req(fit_data)

    fit <- fit_data$fit
    req(fit)

    famille <- switch(fit$type,
      SN = "normale",
      SL = "lognormale",
      SU = "non bornée",
      SB = "bornée",
      fit$type
    )

    wellPanel(
      style = "background-color:#eef7ee;",
      h5("Lecture des résultats"),
      p(
        HTML(
          paste0(
            "La famille retenue est <b>", fit$type,
            "</b> (", famille, ")."
          )
        )
      ),
      p(
        HTML(
          paste0(
            "<b>&gamma;</b> = ", virgule_txt(round(fit$gamma, 3)),
            " et <b>&delta;</b> = ", virgule_txt(round(fit$delta, 3)),
            " décrivent principalement la forme de la distribution."
          )
        )
      ),
      p(
        HTML(
          paste0(
            "<b>&xi;</b> = ", virgule_txt(round(fit$xi, 3)),
            " détermine sa localisation et <b>&lambda;</b> = ",
            virgule_txt(round(fit$lambda, 3)),
            " son échelle."
          )
        )
      )
    )
  })

  output$fit_diagnostic <- renderUI({
    fit_data <- fit_distribution()
    req(fit_data)

    wellPanel(
      style = "background-color:#fff8e8;",
      h5("Comment juger l'ajustement ?"),
      tags$ul(
        tags$li(
          "Dans l'histogramme, la courbe de Johnson devrait suivre ",
          "raisonnablement bien la forme de la distribution observée."
        ),
        tags$li(
          "Dans le Q-Q plot, les points devraient rester près de la ",
          "droite de référence."
        ),
        tags$li(
          "Des écarts systématiques, notamment aux extrémités, indiquent ",
          "que la distribution ajustée reproduit moins bien certaines ",
          "parties des données."
        )
      ),
      p(
        strong("Important : "),
        "l'évaluation de l'ajustement doit reposer sur l'ensemble de ces ",
        "informations plutôt que sur un seul indicateur."
      )
    )
  })

  output$sample_outdated_warning <- renderUI({
    # Seulement pour les données générées
    if (!input$input_mode) {
      return(NULL)
    }

    sample <- generated_sample()
    req(sample)

    old <- sample$params
    current <- parms()

    params_changed <- !isTRUE(all.equal(
      unlist(old[c("gamma", "delta", "xi", "lambda", "type")]),
      unlist(current[c("gamma", "delta", "xi", "lambda", "type")]),
      check.attributes = FALSE
    ))

    n_changed <- !identical(
      as.integer(sample$n),
      as.integer(input$num_observations)
    )

    if (!params_changed && !n_changed) {
      return(NULL)
    }

    div(
      class = "alert alert-warning",
      style = "margin-bottom:15px;",
      tags$b("Paramètres de génération modifiés. "),
      "L'échantillon affiché correspond toujours aux paramètres et à la taille ",
      "utilisés lors de sa dernière génération. Cliquez sur ",
      tags$b("Générer"),
      " pour obtenir un nouvel échantillon correspondant aux valeurs actuelles."
    )
  })


  # DOWNLOAD BUTTON
  output$download_data <- downloadHandler(
    filename = function() {
      paste0("donnees-johnson-", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(
        data.frame(x = generate_observations()),
        file,
        row.names = FALSE
      )
    }
  )
}

shinyApp(ui = ui, server = server)

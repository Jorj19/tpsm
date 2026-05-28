library(shiny)
library(ggplot2)

source("helpers.R")

# Optional packages for a premium theme (used only if available)
theme <- NULL
if (requireNamespace("bslib", quietly = TRUE)) {
  theme <- bslib::bs_theme(
    version = 5,
    bootswatch = "minty",
    bg = "#f5f7fb",
    fg = "#17324d",
    primary = "#1463a0",
    base_font = bslib::font_google("Poppins")
  )
}

format_stats_df <- function(stats, label) {
  data.frame(
    Caracteristică = c("Media", "Varianța", "Deviația standard", "Minim", "Q1", "Mediană", "Q3", "Maxim"),
    Valoare = c(
      stats$mean,
      stats$variance,
      stats$sd,
      stats$min,
      stats$q1,
      stats$median,
      stats$q3,
      stats$max
    ),
    Serie = label,
    check.names = FALSE,
    row.names = NULL
  )
}

app_theme <- tags$head(
  list(
    # Google font (falls back to system if blocked)
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Poppins:wght@300;400;600;700&display=swap"),
    tags$style(HTML(
      "
    html, body { height: 100%; }
    body { font-family: 'Poppins', system-ui, -apple-system, 'Segoe UI', Roboto, 'Helvetica Neue', Arial; margin: 0; }
    .page-shell { min-height: 100vh; display: flex; flex-direction: column; }
    .page-content { flex: 1 0 auto; }
    .footer-wrap { margin-top: auto; }
    .hero-card { background: linear-gradient(180deg, rgba(255,255,255,0.98), rgba(250,252,255,0.9)); border-radius: 16px; padding: 22px 24px; box-shadow: 0 18px 40px rgba(13,35,56,0.08); max-width: 1480px; margin-left: auto; margin-right: auto; }
    .section-title { font-weight: 700; margin-top: 0; color: #12344a; }
    .small-note { color: #6b7785; font-size: 13px; }
    .value-pill { display:inline-block; padding:6px 10px; border-radius:999px; background: #e8f3ff; color:#11324a; font-weight:600; margin-right:6px }
    .shiny-input-container { margin-bottom: 10px }
    .brand { color:#ffffff; font-weight:800; font-size:28px; margin-left:12px; padding: 8px 0; line-height: 1; }
    .navbar { background: linear-gradient(90deg,#0f3b5a,#1463a0); }
    .navbar .navbar-brand { height: auto; padding-top: 14px; padding-bottom: 14px; }
    .table > thead > tr > th { background: #12344a; color: white }
    .stat-card { background: linear-gradient(180deg,#ffffff,#fbfdff); border-radius:12px; padding:12px; box-shadow: 0 8px 20px rgba(16,32,48,0.06); }
    /* Center navbar links while keeping brand left */
    .navbar-nav { position: absolute; left: 50%; transform: translateX(-50%); }
    .navbar .nav > li > a { color: rgba(255,255,255,0.98) !important; padding: 10px 22px; margin: 10px 4px; transition: all 0.18s cubic-bezier(.2,.8,.2,1); font-weight:600; border-radius:10px; line-height: 1; }
    .navbar .nav > li > a:hover { background: rgba(255,255,255,0.14); color: #ffffff !important; transform: translateY(-2px); box-shadow: 0 8px 18px rgba(2,12,24,0.12); }
    .navbar .nav > li.active > a { background: rgba(255,255,255,0.14) !important; color: #ffffff !important; }
    /* Big dashboard CTA buttons */
    .big-cta { background: linear-gradient(90deg,#1463a0,#0f3b5a); color: #fff; border: none; padding: 18px 32px; font-size: 19px; border-radius: 16px; box-shadow: 0 10px 28px rgba(16,32,48,0.12); cursor: pointer; }
    .big-cta:hover { transform: translateY(-8px); box-shadow: 0 26px 60px rgba(16,32,48,0.22); }
    .big-cta:focus { outline: none; box-shadow: 0 26px 60px rgba(16,32,48,0.28); }
    .footer { font-size: 14px; width: 100%; }
    .footer-bar { background: linear-gradient(90deg,#0f3b5a,#1463a0); color:#fff; padding: 14px 24px; }
    .footer-inner { max-width: 1480px; margin: 0 auto; display:flex; justify-content:space-between; align-items:center; gap: 16px; flex-wrap: wrap; }
    .container-fluid { padding-left: 18px; padding-right: 18px; }
    "))
  )
)

ui <- tagList(
  div(
    class = "page-shell",
    navbarPage(
      id = "main_nav",
      title = div(class = "brand", "Analiză variabile aleatoare"),
      header = app_theme,
      theme = theme,
      tabPanel(
        title = "Acasă",
        value = "home",
        fluidPage(
          div(
            class = "page-content",
            div(
              class = "hero-card text-center",
              h1(class = "section-title", "Proiect TPSM"),
              p(class = "small-note", "Interfață pentru generare, transformare și analiză a variabilelor aleatoare."),
              br(),
              div(style = "display:flex; justify-content:center; gap:18px; flex-wrap:wrap;",
                  actionButton("goto_1d", "Variabilă 1D", class = "big-cta"),
                  actionButton("goto_2d", "Bidimensională", class = "big-cta"),
                  actionButton("goto_doc", "Documentație", class = "big-cta")
              ),
              br(),
              div(class = "small-note", "Selectați una dintre opțiuni pentru a începe")
            )
          )
        )
      ),
      tabPanel(
        title = "Variabilă 1D",
        value = "var1d",
        fluidPage(
          div(
            class = "page-content",
            sidebarLayout(
              sidebarPanel(
                h3(class = "section-title", "Configurare 1D"),
                numericInput("n1d", "Dimensiune eșantion", value = 1000, min = 10, step = 1),
                selectInput(
                  "dist1d",
                  "Distribuție",
                  choices = c("Normala", "Exponentiala", "Uniforma", "Gamma"),
                  selected = "Normala"
                ),
                conditionalPanel(
                  condition = "input.dist1d == 'Normala'",
                  numericInput("mu", "Media (mu)", value = 0),
                  numericInput("sigma", "Deviația standard (sigma)", value = 1, min = 0.0001, step = 0.1)
                ),
                conditionalPanel(
                  condition = "input.dist1d == 'Exponentiala'",
                  numericInput("lambda", "Rata (lambda)", value = 1, min = 0.0001, step = 0.1)
                ),
                conditionalPanel(
                  condition = "input.dist1d == 'Uniforma'",
                  numericInput("a", "Limita inferioară (a)", value = 0),
                  numericInput("b", "Limita superioară (b)", value = 1)
                ),
                conditionalPanel(
                  condition = "input.dist1d == 'Gamma'",
                  numericInput("shape", "Shape (alpha)", value = 2, min = 0.0001, step = 0.1),
                  numericInput("scale", "Scale (theta)", value = 1, min = 0.0001, step = 0.1)
                ),
                actionButton("generate1d", "Generează eșantionul", class = "btn-primary"),
                tags$hr(),
                selectInput(
                  "transform1d",
                  "Transformare 1D",
                  choices = c(
                    "Fără transformare" = "none",
                    "x^2" = "x^2",
                    "|x|" = "|x|",
                    "log(x)" = "log(x)",
                    "exp(x)" = "exp(x)",
                    "sigmoid" = "sigmoid"
                  ),
                  selected = "none"
                ),
                p(class = "small-note", "Pentru log(x), valorile nevalide sunt transformate în NA și ignorate la statistici.")
              ),
              mainPanel(
                div(
                  class = "hero-card",
                  h3(class = "section-title", "Vizualizare și statistici"),
                  tabsetPanel(
                    tabPanel("Grafic",
                             fluidRow(
                               column(6, plotOutput("plot1d_orig", height = 420)),
                               column(6, plotOutput("plot1d_trans", height = 420))
                             )
                    ),
                    tabPanel("Statistici", tableOutput("stats1d"), verbatimTextOutput("note1d")),
                    tabPanel("Date brute", tableOutput("head1d"))
                  )
                )
              )
            )
          )
        )
      ),
      tabPanel(
        title = "Bidimensional",
        value = "var2d",
        fluidPage(
          div(
            class = "page-content",
            sidebarLayout(
              sidebarPanel(
                h3(class = "section-title", "Configurare 2D"),
                numericInput("n2d", "Dimensiune eșantion", value = 1000, min = 10, step = 1),
                numericInput("mux", "Media X", value = 10),
                numericInput("muy", "Media Y", value = 20),
                numericInput("sigx", "Deviația standard X", value = 2, min = 0.0001, step = 0.1),
                numericInput("sigy", "Deviația standard Y", value = 3, min = 0.0001, step = 0.1),
                sliderInput("rho", "Corelație (rho)", min = -0.99, max = 0.99, value = 0.7, step = 0.01),
                actionButton("generate2d", "Generează eșantionul", class = "btn-primary"),
                tags$hr(),
                selectInput(
                  "transform2d",
                  "Transformare 2D",
                  choices = c(
                    "X+Y" = "X+Y",
                    "X-Y" = "X-Y",
                    "X*Y" = "X*Y",
                    "sqrt(X^2+Y^2)" = "sqrt(X^2+Y^2)"
                  ),
                  selected = "X+Y"
                )
              ),
              mainPanel(
                div(
                  class = "hero-card",
                  h3(class = "section-title", "Analiză bidimensională"),
                  tabsetPanel(
                    tabPanel("Scatterplot", plotOutput("plot2d", height = 480)),
                    tabPanel("Transformare", plotOutput("plotZ", height = 420)),
                    tabPanel("Statistici", tableOutput("stats2d"), verbatimTextOutput("note2d"))
                  )
                )
              )
            )
          )
        )
      ),
      tabPanel(
        title = "Documentație",
        value = "doc",
        fluidPage(
          div(
            class = "page-content",
            div(
              class = "hero-card text-center",
              h2(class = "section-title", "Documentație"),
              p(class = "small-note", "Instrucțiuni rapide și descrierea funcționalităților."),
              tags$ul(style = "display:inline-block; text-align:left; margin-top:12px;",
                      tags$li("Generează variabile aleatoare 1D pentru distribuții normale, exponențiale, uniforme și Gamma."),
                      tags$li("Aplică transformări precum x^2, |x|, log(x), exp(x) și sigmoid."),
                      tags$li("Generează o normală bivariată și calculează covarianța și corelația empirică."),
                      tags$li("Afișează grafice și tabele cu statistici descriptive."),
                      tags$li("Toată interfața și logica principală sunt concentrate în app.R, folosind funcțiile din helpers.R.")
              )
            )
          )
        )
      )
    ),
    div(
      class = "footer-wrap",
      tags$footer(
        class = "footer",
        div(
          class = "footer-bar",
          div(
            class = "footer-inner",
            div(HTML(paste0("&copy; ", format(Sys.Date(), "%Y"), " ProiectTPSM - Flintasu Bogdan Ionut, Bunea George, Mihailescu David, Tiganila Stefania"))),
            div(HTML("Coordonator: <strong>Cojocea Simona</strong>"))
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  # Dashboard navigation buttons
  observeEvent(input$goto_1d, {
    updateNavbarPage(session, "main_nav", selected = "var1d")
  })
  observeEvent(input$goto_2d, {
    updateNavbarPage(session, "main_nav", selected = "var2d")
  })
  observeEvent(input$goto_doc, {
    updateNavbarPage(session, "main_nav", selected = "doc")
  })
  sample1d <- eventReactive(input$generate1d, {
    params <- switch(
      input$dist1d,
      "Normala" = list(mu = input$mu, sigma = input$sigma),
      "Exponentiala" = list(lambda = input$lambda),
      "Uniforma" = list(a = input$a, b = input$b),
      "Gamma" = list(shape = input$shape, scale = input$scale)
    )

    generate_distribution_1d(
      dist = input$dist1d,
      n = input$n1d,
      params = params
    )
  }, ignoreInit = FALSE)

  transformed1d <- reactive({
    x <- sample1d()
    if (identical(input$transform1d, "none")) {
      x
    } else {
      transform_1d(x, input$transform1d)
    }
  })

  output$plot1d <- renderPlot({
    # Deprecated: kept for compatibility but we now render separate ggplots
    x <- sample1d(); y <- transformed1d()
    df1 <- data.frame(value = x)
    df2 <- data.frame(value = y)
    p1 <- ggplot(df1, aes(x = value)) +
      geom_histogram(bins = 30, fill = "#4c9ad4", color = "white") +
      labs(title = paste("Eșantion 1D -", input$dist1d), x = NULL, y = "Count") +
      theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold"))
    print(p1)
  })

  output$plot1d_orig <- renderPlot({
    x <- sample1d()
    df1 <- data.frame(value = x)
    ggplot(df1, aes(x = value)) +
      geom_histogram(bins = 30, fill = "#4c9ad4", color = "white") +
      labs(title = paste("Eșantion 1D -", input$dist1d), x = NULL, y = "Count") +
      theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold"))
  })

  output$plot1d_trans <- renderPlot({
    y <- transformed1d()
    df2 <- data.frame(value = y)
    ggplot(na.omit(df2), aes(x = value)) +
      geom_histogram(bins = 30, fill = "#7ccba2", color = "white") +
      labs(title = paste("Transformare -", input$transform1d), x = NULL, y = "Count") +
      theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold"))
  })

  output$stats1d <- renderTable({
    x <- sample1d()
    y <- transformed1d()

    rbind(
      format_stats_df(compute_stats_1d(x), "Originală"),
      format_stats_df(compute_stats_1d(y), "Transformată")
    )
  }, striped = TRUE, spacing = "s")

  output$note1d <- renderText({
    y <- transformed1d()
    na_count <- sum(is.na(y))
    if (na_count > 0) {
      paste0("Transformarea curentă a introdus ", na_count, " valori NA, care au fost ignorate la calcule.")
    } else {
      "Nu există valori NA în seria curentă."
    }
  })

  output$head1d <- renderTable({
    data.frame(
      X = head(sample1d(), 10),
      Z = head(transformed1d(), 10)
    )
  }, striped = TRUE, spacing = "s")

  sample2d <- eventReactive(input$generate2d, {
    generate_bivariate_normal(
      n = input$n2d,
      mux = input$mux,
      muy = input$muy,
      sigx = input$sigx,
      sigy = input$sigy,
      rho = input$rho
    )
  }, ignoreInit = FALSE)

  transformed2d <- reactive({
    data <- sample2d()
    transform_2d(data$X, data$Y, input$transform2d)
  })

  output$plot2d <- renderPlot({
    data <- sample2d()
    df <- data.frame(X = data$X, Y = data$Y)
    ggplot(df, aes(x = X, y = Y)) +
      geom_point(alpha = 0.55, color = "#0f3b5a", size = 1.8) +
      geom_smooth(method = "lm", se = FALSE, color = "#f28e6b", linetype = "dashed") +
      labs(title = "Normală bivariată", x = "X", y = "Y") +
      theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold"))
  })

  output$plotZ <- renderPlot({
    z <- transformed2d()
    dfz <- data.frame(Z = z)
    ggplot(na.omit(dfz), aes(x = Z)) +
      geom_histogram(bins = 30, fill = "#f28e6b", color = "white") +
      labs(title = paste("Transformare 2D -", input$transform2d), x = NULL, y = "Count") +
      theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold"))
  })

  output$stats2d <- renderTable({
    data <- sample2d()
    z <- transformed2d()
    biv_stats <- compute_bivariate_stats(data$X, data$Y)

    data.frame(
      Indicator = c("Media X", "Media Y", "Covarianță X,Y", "Corelație X,Y", "Media Z", "Varianța Z", "Deviația standard Z"),
      Valoare = c(
        mean(data$X),
        mean(data$Y),
        biv_stats$cov_xy,
        biv_stats$cor_xy,
        mean(z),
        var(z),
        sd(z)
      ),
      check.names = FALSE,
      row.names = NULL
    )
  }, striped = TRUE, spacing = "s")

  output$note2d <- renderText({
    biv_stats <- compute_bivariate_stats(sample2d()$X, sample2d()$Y)
    paste0(
      "Covarianța și corelația sunt calculate pe eșantionul curent. Corelația empirică obținută este ",
      round(biv_stats$cor_xy, 4),
      "."
    )
  })
}

shinyApp(ui, server)
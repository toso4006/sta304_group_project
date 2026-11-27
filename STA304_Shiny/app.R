# STA304: Daily caffeinated drinks and lecture concentration
# Run this file with RStudio's Run App button, or shiny::runApp().
# All analyses use the same filtered data; axis zoom never removes observations.
library(shiny)
library(bslib)
library(ggplot2)
library(DT)

survey <- read.csv("survey_clean.csv", check.names = FALSE)
drink_vars <- c("Coffee", "Tea", "Energy_drink", "Other_beverage")
numeric_vars <- c(drink_vars, "Caffeine_consumption", "Concentration",
                  "Sleeping_hour", "Stress_level", "Lecture_attended")
stopifnot(nrow(survey) == 64L, identical(names(survey), c("Section", numeric_vars)),
          !anyNA(survey), all(vapply(survey, is.numeric, logical(1))),
          all(vapply(survey, function(x) all(is.finite(x)), logical(1))),
          all(survey$Section %in% 1:2), all(as.matrix(survey[drink_vars]) >= 0),
          all(abs(rowSums(survey[drink_vars]) - survey$Caffeine_consumption) < 1e-8),
          all(survey$Concentration >= 0 & survey$Concentration <= 10),
          all(survey$Stress_level >= 0 & survey$Stress_level <= 10),
          all(survey$Sleeping_hour >= 0 & survey$Sleeping_hour <= 24),
          all(survey$Lecture_attended >= 0),
          all(survey$Lecture_attended == floor(survey$Lecture_attended)))
survey$Section <- factor(survey$Section, levels = 1:2, labels = c("LEC0101", "LEC0102"))
variable_labels <- c(Coffee = "Coffee (servings/day)", Tea = "Tea (servings/day)",
  Energy_drink = "Energy drinks (servings/day)",
  Other_beverage = "Other caffeinated drinks (servings/day)",
  Caffeine_consumption = "Total caffeinated drinks (servings/day)",
  Concentration = "Lecture concentration (0-10)", Sleeping_hour = "Sleep (hours/day)",
  Stress_level = "Stress (0-10)", Lecture_attended = "Lectures attended (past 7 days)")
variable_choices <- setNames(names(variable_labels), unname(variable_labels))
palettes <- list(ocean = c("#236B79", "#B35535"),
                 accessible = c("#0072B2", "#D55E00"),
                 plum = c("#765782", "#3C7D65"))
fmt <- function(x, digits = 2) ifelse(is.finite(x), formatC(x, digits = digits, format = "f"), "Unavailable")
p_fmt <- function(x) if (!is.finite(x)) "Unavailable" else if (x < 0.001) "<0.001" else fmt(x, 3)
label <- function(v) unname(variable_labels[[v]])

# Separate small analysis functions make sparse, constant and empty subsets safe.
filter_survey <- function(sections, sleep, stress, omit_max = FALSE) {
  d <- survey[survey$Section %in% sections &
    survey$Sleeping_hour >= sleep[1] & survey$Sleeping_hour <= sleep[2] &
    survey$Stress_level >= stress[1] & survey$Stress_level <= stress[2], , drop = FALSE]
  if (isTRUE(omit_max)) d <- d[d$Caffeine_consumption < max(survey$Caffeine_consumption), , drop = FALSE]
  d
}
pearson_result <- function(d, x, y) {
  if (x == y) return(list(ok = FALSE, message = "Choose two different variables to explore a relationship."))
  if (nrow(d) < 4L) return(list(ok = FALSE, message = "Select at least four responses to show Pearson correlation with a confidence interval."))
  if (sd(d[[x]]) == 0 || sd(d[[y]]) == 0)
    return(list(ok = FALSE, message = "Both variables must vary in the selected responses to calculate correlation."))
  test <- cor.test(d[[x]], d[[y]], method = "pearson")
  list(ok = TRUE, test = test, r = unname(test$estimate), n = nrow(d))
}
regression_result <- function(d) {
  if (nrow(d) < 6L) return(list(ok = FALSE, message = "Select at least six responses to fit the three-predictor model."))
  if (sd(d$Concentration) == 0)
    return(list(ok = FALSE, message = "Concentration must vary in the selected responses to fit this model."))
  form <- Concentration ~ Caffeine_consumption + Sleeping_hour + Stress_level
  design <- model.matrix(form, d)
  if (qr(design)$rank < ncol(design))
    return(list(ok = FALSE, message = "This selection cannot separate the effects of drinks, sleep and stress. Broaden the filters."))
  m <- lm(form, data = d)
  if (sum(resid(m)^2) < 1e-10)
    return(list(ok = FALSE, message = "This selection has an essentially exact fit; conventional uncertainty estimates are not reliable. Broaden the filters."))
  s <- summary(m)
  list(ok = TRUE, model = m, summary = s, ci = confint(m), n = nrow(d))
}
summary_data <- function(d) {
  rows <- lapply(numeric_vars, function(v) {
    x <- d[[v]]
    data.frame(Variable = label(v), n = length(x),
      Mean = if (length(x)) mean(x) else NA_real_,
      Median = if (length(x)) median(x) else NA_real_,
      SD = if (length(x) > 1) sd(x) else NA_real_,
      IQR = if (length(x)) IQR(x, type = 7) else NA_real_,
      Minimum = if (length(x)) min(x) else NA_real_,
      Maximum = if (length(x)) max(x) else NA_real_, check.names = FALSE)
  })
  do.call(rbind, rows)
}
plot_theme <- function() {
  theme_minimal(base_size = 13) + theme(
    panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold", colour = "#192F3A", size = 15),
    plot.subtitle = element_text(colour = "#576A73", margin = margin(b = 12)),
    axis.title = element_text(colour = "#293F48"), legend.position = "bottom",
    plot.margin = margin(18, 20, 10, 12), plot.background = element_rect(fill = "white", colour = NA))
}
empty_plot <- function(message) {
  ggplot() + annotate("text", x = 0, y = 0, label = message, size = 4, colour = "#576A73") + theme_void()
}
panel <- function(title, ..., class = NULL) {
  tags$section(class = paste("app-panel", class), tags$h3(title), ...)
}
note <- function(...) tags$div(class = "reading-note", ...)

css <- "
:root{--ink:#192f3a;--muted:#586b73;--teal:#236b79;--paper:#f5f3ed;--line:#dfe5e3}
body{background:var(--paper);color:var(--ink);font-family:system-ui,-apple-system,BlinkMacSystemFont,'Segoe UI',sans-serif;font-size:15px}
.container-fluid{max-width:1510px;padding:0 30px 30px}.masthead{display:flex;align-items:center;justify-content:space-between;padding:24px 0;border-bottom:1px solid #d8dfdc;gap:20px}
.brand{font-size:19px;font-weight:750;letter-spacing:-.6px}.brand-mark{display:inline-block;background:var(--teal);color:#fff;border-radius:9px;padding:7px 10px;margin-right:9px;font-size:14px;letter-spacing:0}
.eyebrow{text-transform:uppercase;letter-spacing:1.8px;font-size:11px;font-weight:700;color:var(--teal)}
.course-tag{color:var(--muted);font-size:12px}.hero{padding:31px 0 24px;max-width:920px}.hero h1{font-size:clamp(30px,3.1vw,43px);font-weight:700;letter-spacing:-1.4px;line-height:1.12;margin:8px 0 12px}.hero p{color:var(--muted);font-size:16px;line-height:1.6;max-width:780px}
.shiny-input-container:not(.shiny-input-container-inline){width:100%}.sidebar-box{background:#eaf0ed;border:1px solid #dbe3df;border-radius:15px;padding:22px 20px;margin-bottom:20px}.sidebar-box h2{font-size:17px;margin:0 0 7px;font-weight:700}.sidebar-box .help-block{font-size:12px;color:#52666e;line-height:1.6}.sidebar-box .form-group{margin-bottom:23px}.sidebar-box label{font-size:13px;font-weight:600}.sidebar-box hr{border-color:#b6c7c0;margin:22px 0}.sidebar-box .btn{width:100%;font-size:13px}.side-small{font-size:12px;color:#52666e;line-height:1.65}.app-panel{background:white;border:1px solid var(--line);border-radius:14px;padding:23px 24px;margin-bottom:18px;box-shadow:0 2px 3px #192f3a03}.app-panel h3{font-size:19px;font-weight:650;margin:0 0 17px;letter-spacing:-.3px}.app-panel h4{font-size:15px;font-weight:650;margin-top:20px}.app-panel p{line-height:1.7}.metrics{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:14px;margin:0 0 20px}.metric{background:white;border:1px solid var(--line);border-radius:12px;padding:16px 20px}.metric-label{font-size:11px;text-transform:uppercase;letter-spacing:1px;color:var(--muted)}.metric-value{font-size:29px;line-height:1.3;font-weight:650;letter-spacing:-.8px;margin:4px 0}.metric-detail{font-size:12px;color:var(--muted)}.nav-tabs{border-bottom:1px solid #ccd6d1;margin-bottom:20px;gap:5px}.nav-tabs .nav-link{color:#52666e;border:0;padding:12px 15px;font-size:14px;background:transparent}.nav-tabs .nav-link.active{border-bottom:3px solid var(--teal);background:transparent;color:var(--teal);font-weight:650}.reading-note{background:#edf4f3;border-left:3px solid #39818b;padding:14px 17px;border-radius:0 7px 7px 0;font-size:14px;line-height:1.75;margin-top:10px}.reading-note p:last-child{margin-bottom:0}.control-row{background:#f7f9f8;padding:14px 15px 0;border-radius:9px;margin:0 0 9px}.subtle{font-size:12px;color:var(--muted);line-height:1.65}.filter-status{font-size:12px;color:var(--muted);margin:0 0 13px}.empty-selection{padding:10px 14px;background:#fff1e8;border-radius:8px;margin-bottom:14px;color:#844527}.about-list dt{font-size:13px;color:var(--teal);margin-top:14px}.about-list dd{line-height:1.7;margin-top:3px}.table{font-size:13px}.table th{font-weight:650;color:#37535b}.btn-default,.btn-light{background:#fff;border-color:#b8c9c3}.footer{font-size:11px;color:var(--muted);border-top:1px solid #d8dfdc;padding-top:17px;margin-top:20px}.shiny-output-error-validation{color:#6c6245;background:#faf6ed;padding:20px;border-radius:8px}.irs--shiny .irs-bar,.irs--shiny .irs-single,.irs--shiny .irs-from,.irs--shiny .irs-to{background:var(--teal);border-color:var(--teal)}
@media(max-width:767px){.container-fluid{padding:0 16px 24px}.masthead{padding:17px 0}.course-tag{display:none}.hero{padding-top:22px}.hero h1{letter-spacing:-1px}.metrics{gap:8px}.metric{padding:12px}.metric-value{font-size:24px}.app-panel{padding:17px 14px}.nav-tabs .nav-link{padding:10px;font-size:12px}.sidebar-box{padding:17px}.plot-controls{margin-top:12px}}
"

ui <- fluidPage(
  theme = bs_theme(version = 5, bg = "#f5f3ed", fg = "#192f3a", primary = "#236b79",
                   base_font = font_collection("system-ui", "sans-serif")),
  title = "Caffeinated Drinks & Lecture Concentration | STA304",
  tags$head(tags$style(HTML(css)), tags$meta(name = "description",
    content = "Explore 64 STA304H5 student responses on daily caffeinated drink consumption and self-reported lecture concentration, including analyses adjusted for sleep and stress.")),
  tags$header(class = "masthead", tags$div(class = "brand", tags$span(class = "brand-mark", "STA304"), "Interactive survey results"),
    tags$div(class = "course-tag", "University of Toronto / Fall 2026")),
  tags$section(class = "hero",
    tags$h1("Daily Caffeinated Drinks and Lecture Concentration"),
    tags$p("Is daily caffeinated drink consumption associated with self-reported lecture concentration? Explore this relationship, then see the results after accounting for sleep duration and stress."),
    tags$p(class = "subtle", "All measures refer to the previous seven days. One drink serving is 250 mL. Use the filters and tabs below to explore the data and analysis.")),
  fluidRow(
    column(3, tags$aside(class = "sidebar-box", tags$h2("Choose your sample"),
      tags$p(class = "side-small", "These filters update every chart, result and data table."),
      checkboxGroupInput("sections", "Lecture section", choices = levels(survey$Section), selected = levels(survey$Section)),
      sliderInput("sleep_filter", "Sleep (hours/day)", min = min(survey$Sleeping_hour), max = max(survey$Sleeping_hour),
        value = range(survey$Sleeping_hour), step = 0.1, ticks = FALSE),
      sliderInput("stress_filter", "Stress (0-10)", min = 0, max = 10, value = c(0, 10), step = 1, ticks = FALSE),
      checkboxInput("omit_max", "Exclude the 20-serving response", FALSE),
      tags$p(class = "side-small", "Optional sensitivity check. The default includes all responses."),
      actionButton("reset_filters", "Reset sample filters", class = "btn-default"),
      tags$hr(), tags$h2("Chart appearance"),
      selectInput("palette", "Colour palette", choices = c("Coastal teal & clay" = "ocean",
        "Colour-blind-friendly blue & orange" = "accessible", "Plum & forest" = "plum")),
      tags$p(class = "side-small", "Change variables and axis ranges within each chart. Axis ranges only zoom the view; they do not change the analysis sample."),
      tags$hr(), tags$div(class = "eyebrow", "Read the units"),
      tags$p(class = "side-small", "1 serving = 250 mL. Drinks measure beverage volume, not caffeine dose in milligrams. Responses describe the previous seven days."))),
    column(9,
      uiOutput("sample_warning"), uiOutput("metrics"), textOutput("filter_status", container = function(...) tags$p(class = "filter-status", ...)),
      tabsetPanel(id = "view", type = "tabs",
        tabPanel("Distributions", value = "distributions",
          panel("01 / What does the sample look like?",
            tags$div(class = "control-row", fluidRow(
              column(7, selectInput("dist_var", "Variable", variable_choices, selected = "Caffeine_consumption")),
              column(5, selectInput("dist_type", "Display", c("Histogram" = "hist", "Compare lecture sections" = "section"))))),
            conditionalPanel("input.dist_type == 'hist'", sliderInput("bins", "Number of histogram bins", 4, 24, 12, step = 1)),
            plotOutput("distribution_plot", height = "350px"),
            uiOutput("dist_axis"), note(uiOutput("distribution_reading"))),
          panel("Summary of the selected responses", tags$p(class = "subtle", "SD describes spread around the mean. IQR covers the middle half of responses. All values use the current sample filters."),
            DTOutput("summary_table")),
          panel("Lecture-section composition", tableOutput("section_table"), uiOutput("section_reading"))),
        tabPanel("Relationships", value = "relationships",
          panel("02 / What moves with concentration?",
            tags$p(class = "subtle", "Start with total caffeinated drinks and concentration, or choose another pair to explore."),
            tags$div(class = "control-row", fluidRow(
              column(6, selectInput("x_var", "Horizontal variable", variable_choices, "Caffeine_consumption")),
              column(6, selectInput("y_var", "Vertical variable", variable_choices, "Concentration")))),
            checkboxInput("show_fit", "Show the unadjusted fitted line", TRUE),
            plotOutput("relationship_plot", height = "380px"),
            uiOutput("relationship_axes"), note(uiOutput("pearson_reading")),
            tags$details(tags$summary("How to read this chart and test"),
              tags$p("Each circle marks an observed pair of responses. Circle area represents the number of students at that exact pair. The line summarises an unadjusted straight-line relationship; it does not account for sleep or stress."),
              tags$p("Pearson r measures the direction and strength of a linear relationship, from -1 to +1. The conventional test and confidence interval use a bivariate-normal model. Total drinks have a long right tail and concentration is discrete and bounded, so that assumption is questionable. The reported inference is approximate; selected subgroups can depart further from it.")))),
        tabPanel("Adjusted model", value = "model",
          panel("03 / Does the relationship remain after adjustment?",
            tags$p("This model compares concentration with daily caffeinated drinks while accounting for sleep duration and stress. All three predictors stay in the model."),
            tags$p(class = "subtle", "Concentration = intercept + drinks + sleep + stress. Recalculated for the current sample filters."),
            note(uiOutput("model_reading")), tableOutput("model_table"),
            selectInput("model_view", "Model chart", choices = c("Predictor estimates & 95% intervals" = "coefficients",
              "Residuals versus fitted" = "residuals", "Normal Q-Q" = "qq", "Scale-location" = "scale", "Residuals versus leverage" = "leverage")),
            plotOutput("model_plot", height = "350px"),
            uiOutput("diagnostic_reading"),
            tags$p(class = "subtle", "The optional exclusion in the sidebar removes only the original 20-serving response. It is a sensitivity comparison, not an automatic data-cleaning rule."))),
        tabPanel("Data", value = "data",
          panel("Explore the selected responses", tags$p("Search a value or sort a column to inspect the current sample. Course-specific student IDs are excluded."),
            tags$p(class = "subtle", "Table search only changes the rows displayed here. Use the sidebar to change the sample used in charts and tests."),
            DTOutput("response_table"), downloadButton("download_data", "Download selected responses", class = "btn-default"))),
        tabPanel("About", value = "about",
          panel("About this study",
            tags$dl(class = "about-list",
              tags$dt("Research questions"), tags$dd("Is daily caffeinated drink consumption associated with self-reported lecture concentration? What is the association after accounting for sleep duration and stress?"),
              tags$dt("Participants and collection"), tags$dd("The supplied dataset contains 64 STA304H5 student responses from Fall 2026, across LEC0101 and LEC0102. The questionnaire asked about the previous seven days. The target population in our proposal was Fall 2026 STA304H5 students."),
              tags$dt("Sampling context"), tags$dd("Our proposal planned stratification by lecture section and a Google Form shared through Piazza with voluntary participation. The supplied response file alone does not verify that the planned random selection was carried out. These displays are unweighted summaries of respondents, rather than design-weighted population estimates."),
              tags$dt("What was measured"), tags$dd("Coffee, tea, energy drinks and other caffeinated drinks are daily averages in 250 mL servings. Their sum is total caffeinated drinks. Concentration runs from 0 (not able to concentrate) to 10 (fully able); stress runs from 0 (no stress) to 10 (extreme stress). Sleep is hours/day. Lectures attended is a count over seven days."),
              tags$dt("Data preparation"), tags$dd("The total agrees with the sum of the four drink components in all 64 records. Analytic values are complete; no values were imputed or edited. All records are included by default. Student IDs were removed from the website's CSV before packaging."),
              tags$dt("Analysis and interpretation"), tags$dd("The app retains the EDA's Pearson correlation and multiple linear regression with drinks, sleep and stress. Filters define a new analysis subset; all estimates and interpretations are recomputed. Zooming an axis only changes the view. Repeated exploratory filtering is not a prespecified confirmatory test."),
              tags$dt("Limits"), tags$dd("Drink volume does not identify caffeine dose: equal servings can contain different amounts of caffeine. Concentration and stress are self-reported ratings, treated as approximately interval-scaled. Model diagnostics in the Adjusted model tab help assess linearity, equal variance and residual normality. These observational responses describe associations and do not establish effects of changing caffeine intake."),
              tags$dt("Group members"), tags$dd("Hao Chen, Haojie Wang, Qianshu Wang, Zhiyi Song")),
            tags$p(class = "subtle", "Definitions follow our survey codebook. Methods and starting analyses follow our revised STA304 EDA.")))
      ),
      tags$footer(class = "footer", "Contributed by Hao Chen, Haojie Wang, Qianshu Wang, Zhiyi Song")
    )
  )
)

server <- function(input, output, session) {
  filtered <- reactive({
    req(input$sleep_filter, input$stress_filter)
    filter_survey(input$sections, input$sleep_filter, input$stress_filter, input$omit_max)
  })
  colours <- reactive({ req(input$palette); palettes[[input$palette]] })
  correlation <- reactive({ req(input$x_var, input$y_var); pearson_result(filtered(), input$x_var, input$y_var) })
  adjusted <- reactive(regression_result(filtered()))
  summaries <- reactive(summary_data(filtered()))
  observeEvent(input$reset_filters, {
    updateCheckboxGroupInput(session, "sections", selected = levels(survey$Section))
    updateSliderInput(session, "sleep_filter", value = range(survey$Sleeping_hour))
    updateSliderInput(session, "stress_filter", value = c(0, 10))
    updateCheckboxInput(session, "omit_max", value = FALSE)
  })
  output$sample_warning <- renderUI({
    if (nrow(filtered()) == 0L) tags$div(class = "empty-selection", "No responses match these filters. Broaden a range or select a lecture section.")
  })
  output$filter_status <- renderText({
    paste0("Current sample: ", paste(input$sections, collapse = " + "), " | Sleep ",
      fmt(input$sleep_filter[1], 1), "-", fmt(input$sleep_filter[2], 1), " hours/day | Stress ",
      paste(input$stress_filter, collapse = "-"),
      if (isTRUE(input$omit_max)) " | 20-serving response excluded" else " | All consumption values retained")
  })
  output$metrics <- renderUI({
    d <- filtered()
    metric <- function(title, value, detail) tags$div(class = "metric", tags$div(class = "metric-label", title),
      tags$div(class = "metric-value", value), tags$div(class = "metric-detail", detail))
    tags$div(class = "metrics",
      metric("Selected responses", nrow(d), paste0("of ", nrow(survey), " collected")),
      metric("Average caffeinated drinks", if (nrow(d)) fmt(mean(d$Caffeine_consumption)) else "--", "250 mL servings / day"),
      metric("Average lecture concentration", if (nrow(d)) fmt(mean(d$Concentration)) else "--", "self-reported / 10"))
  })
  output$dist_axis <- renderUI({
    req(input$dist_var)
    r <- range(survey[[input$dist_var]])
    sliderInput("dist_xlim", "Displayed value range (zoom only)", min = r[1], max = r[2], value = r,
      step = if (input$dist_var %in% c("Concentration", "Stress_level", "Lecture_attended")) 1 else 0.1)
  })
  output$distribution_plot <- renderPlot({
    d <- filtered(); req(input$dist_var, input$dist_type)
    if (!nrow(d)) return(print(empty_plot("No responses match these filters.")))
    d$Value <- d[[input$dist_var]]
    r <- input$dist_xlim
    if (length(r) != 2 || r[1] >= r[2]) r <- range(survey[[input$dist_var]])
    if (input$dist_type == "hist") {
      # Explicit full-data endpoints keep both zeros and the maximum inside
      # visible bins. Fixed breaks also make filtered histograms comparable.
      breaks <- seq(min(survey[[input$dist_var]]), max(survey[[input$dist_var]]),
                    length.out = (input$bins %||% 12) + 1L)
      p <- ggplot(d, aes(x = Value)) +
        geom_histogram(breaks = breaks, closed = "right", fill = colours()[1], colour = "white", linewidth = 0.7) +
        labs(x = label(input$dist_var), y = "Number of students") + coord_cartesian(xlim = r)
    } else {
      p <- ggplot(d, aes(x = Section, y = Value, fill = Section)) +
        geom_boxplot(width = 0.45, outlier.shape = NA, alpha = 0.35) +
        geom_point(aes(colour = Section), position = position_jitter(width = 0.12, height = 0, seed = 304), size = 2, alpha = 0.7) +
        scale_fill_manual(values = setNames(colours(), levels(survey$Section)), drop = FALSE) +
        scale_colour_manual(values = setNames(colours(), levels(survey$Section)), drop = FALSE) +
        labs(x = "Lecture section", y = label(input$dist_var), fill = "Lecture section", colour = "Lecture section") +
        coord_cartesian(ylim = r)
    }
    print(p + labs(title = label(input$dist_var), subtitle = paste(nrow(d), "selected responses")) + plot_theme())
  }, res = 110, alt = "Distribution of the selected survey variable, updated for the current sample filters.")
  output$distribution_reading <- renderUI({
    d <- filtered(); req(input$dist_var)
    if (!nrow(d)) return(tags$p("No responses are selected."))
    x <- d[[input$dist_var]]
    tags$div(tags$strong("What this shows"), tags$p(paste0("Among these ", nrow(d), " students, ",
      tolower(label(input$dist_var)), " has a mean of ", fmt(mean(x)), " and a median of ", fmt(median(x)),
      ". Responses range from ", fmt(min(x)), " to ", fmt(max(x)), ".")),
      if (input$dist_type == "hist") tags$p("Taller bars contain more students. Changing the number of bins changes how values are grouped, while the summaries use the same responses.")
      else tags$p("Each dot is one student. The box covers the middle half of responses; the line inside is the median. Differences shown here describe the selected section groups."))
  })
  output$summary_table <- renderDT({
    display <- summaries()
    # Match R's display rounding in the EDA, including the 1.625 sleep IQR.
    display[3:8] <- lapply(display[3:8], function(x) ifelse(is.na(x), "--", fmt(x)))
    datatable(display, rownames = FALSE, options = list(dom = "t", paging = FALSE, ordering = TRUE, order = list(), scrollX = TRUE),
      caption = "All nine quantitative variables in the selected sample")
  }, server = FALSE)
  output$section_table <- renderTable({
    counts <- as.integer(table(filtered()$Section))
    data.frame("Lecture section" = levels(survey$Section), Responses = counts,
      Percentage = if (sum(counts)) paste0(fmt(100 * counts / sum(counts), 1), "%") else rep("--", 2), check.names = FALSE)
  }, striped = TRUE, bordered = FALSE)
  output$section_reading <- renderUI({
    d <- filtered(); if (!nrow(d)) return(tags$p("No responses are selected."))
    counts <- table(d$Section)
    tags$p(class = "subtle", paste0("Of the ", nrow(d), " selected responses, ", counts[1],
      " are from LEC0101 and ", counts[2], " from LEC0102. Percentages use the selected responses as the denominator."))
  })
  output$relationship_axes <- renderUI({
    req(input$x_var, input$y_var)
    xr <- range(survey[[input$x_var]]); yr <- range(survey[[input$y_var]])
    fluidRow(column(6, sliderInput("rel_xlim", "Horizontal range (zoom only)", min = xr[1], max = xr[2], value = xr, step = 0.1)),
             column(6, sliderInput("rel_ylim", "Vertical range (zoom only)", min = yr[1], max = yr[2], value = yr, step = 0.1)))
  })
  output$relationship_plot <- renderPlot({
    req(input$x_var, input$y_var)
    d <- filtered()
    if (!nrow(d)) return(print(empty_plot("No responses match these filters.")))
    pairs <- aggregate(rep(1, nrow(d)), list(X = d[[input$x_var]], Y = d[[input$y_var]]), sum)
    names(pairs)[3] <- "Students"
    p <- ggplot(pairs, aes(x = X, y = Y)) + geom_point(aes(size = Students), shape = 21,
      fill = colours()[1], colour = colours()[1], alpha = 0.65) +
      scale_size_area(max_size = 9, breaks = sort(unique(pairs$Students)), name = "Students at this point")
    if (isTRUE(input$show_fit) && nrow(d) >= 3 && sd(d[[input$x_var]]) > 0) {
      line_data <- data.frame(X = d[[input$x_var]], Y = d[[input$y_var]])
      p <- p + geom_smooth(data = line_data, method = "lm", formula = y ~ x,
        se = FALSE, colour = colours()[2], linewidth = 0.9)
    }
    xr <- input$rel_xlim; yr <- input$rel_ylim
    if (length(xr) != 2 || xr[1] >= xr[2]) xr <- range(survey[[input$x_var]])
    if (length(yr) != 2 || yr[1] >= yr[2]) yr <- range(survey[[input$y_var]])
    print(p + coord_cartesian(xlim = xr, ylim = yr) +
      labs(title = "Explore a pair of variables", subtitle = paste(nrow(d), "selected responses; points are not jittered"),
        x = label(input$x_var), y = label(input$y_var)) + plot_theme())
  }, res = 110, alt = "Scatterplot of the selected pair of variables. Larger circles represent repeated responses.")
  output$pearson_reading <- renderUI({
    r <- correlation()
    if (!r$ok) return(tags$p(r$message))
    direction <- if (abs(r$r) < 0.1) "The straight-line association is close to zero." else if (r$r > 0)
      "Higher values of the horizontal variable tend to go with higher values of the vertical variable." else
      "Higher values of the horizontal variable tend to go with lower values of the vertical variable."
    tags$div(tags$strong("Reading the relationship"), tags$p(direction),
      tags$p(paste0("Pearson r = ", fmt(r$r, 3), "; 95% interval [", fmt(r$test$conf.int[1], 3),
        ", ", fmt(r$test$conf.int[2], 3), "]; p ", if (r$test$p.value < 0.001) "< " else "= ",
        if (r$test$p.value < 0.001) "0.001" else p_fmt(r$test$p.value), "; n = ", r$n, ".")),
      tags$p(if (r$test$p.value < 0.05) "Under the conventional test, these selected responses provide evidence of a linear association at the 5% level." else
        "Under the conventional test, these selected responses do not provide clear evidence of a linear association at the 5% level."))
  })
  output$model_reading <- renderUI({
    r <- adjusted(); if (!r$ok) return(tags$p(r$message))
    b <- coef(r$model)[2]; ci <- r$ci[2, ]; p <- r$summary$coefficients[2, 4]
    tags$div(tags$strong("Drinks, accounting for sleep and stress"),
      tags$p(paste0("For one additional 250 mL serving per day, the model estimates a ", fmt(abs(b), 3),
        "-point ", if (b < 0) "decrease" else "increase", " in concentration, holding sleep and stress constant. ",
        "The 95% interval for the change is [", fmt(ci[1], 3), ", ", fmt(ci[2], 3), "].")),
      tags$p(if (p >= 0.05) "The interval includes zero: this sample does not give clear evidence of an adjusted linear association." else
        "The interval excludes zero: this sample gives evidence of an adjusted linear association under the conventional model."),
      tags$p(paste0("The model accounts for ", fmt(100 * r$summary$r.squared), "% of concentration variation among these ", r$n, " students. The estimates use conventional OLS intervals and tests; inspect the diagnostics below.")))
  })
  output$model_table <- renderTable({
    r <- adjusted(); validate(need(r$ok, r$message %||% "Model unavailable."))
    cc <- r$summary$coefficients
    data.frame(Predictor = c("Intercept", "Caffeinated drinks (per serving/day)", "Sleep (per hour/day)", "Stress (per point)"),
      Estimate = fmt(cc[, 1], 3), SE = fmt(cc[, 2], 3),
      "95% interval" = paste0("[", fmt(r$ci[, 1], 3), ", ", fmt(r$ci[, 2], 3), "]"),
      "p-value" = vapply(cc[, 4], p_fmt, character(1)), check.names = FALSE)
  }, striped = TRUE, bordered = FALSE, spacing = "s")
  output$model_plot <- renderPlot({
    r <- adjusted(); req(input$model_view)
    if (!r$ok) return(print(empty_plot("Broaden the filters to view model results.")))
    if (input$model_view == "coefficients") {
      q <- data.frame(Predictor = factor(c("Caffeinated drinks\n(per serving/day)", "Sleep\n(per hour/day)", "Stress\n(per point)"),
        levels = c("Stress\n(per point)", "Sleep\n(per hour/day)", "Caffeinated drinks\n(per serving/day)")),
        Estimate = coef(r$model)[-1], Lower = r$ci[-1, 1], Upper = r$ci[-1, 2])
      p <- ggplot(q, aes(x = Estimate, y = Predictor)) + geom_vline(xintercept = 0, linetype = 2, colour = "#7B898E") +
        geom_segment(aes(x = Lower, xend = Upper, yend = Predictor), colour = colours()[1], linewidth = 1.2) +
        geom_point(colour = colours()[2], size = 3) + labs(title = "Adjusted predictor estimates",
          subtitle = "Dots: estimates | Lines: 95% intervals | Dashed line: zero", x = "Change in concentration points per stated predictor unit", y = NULL)
    } else {
      m <- r$model
      q <- data.frame(Fitted = fitted(m), Residual = resid(m), Standardised = rstandard(m),
        Leverage = hatvalues(m), Cook = cooks.distance(m))
      if (input$model_view == "qq") {
        p <- ggplot(q, aes(sample = Standardised)) + stat_qq(colour = colours()[1], size = 2) +
          stat_qq_line(colour = colours()[2]) + labs(title = "Residual normality: Q-Q plot", x = "Theoretical normal quantile", y = "Standardised residual")
      } else if (input$model_view == "scale") {
        p <- ggplot(q, aes(x = Fitted, y = sqrt(abs(Standardised)))) +
          geom_point(colour = colours()[1], alpha = 0.7) + geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = colours()[2]) +
          labs(title = "Residual spread: scale-location", x = "Fitted concentration", y = "Square root of absolute standardised residual")
      } else if (input$model_view == "leverage") {
        p <- ggplot(q, aes(x = Leverage, y = Standardised, size = Cook)) +
          geom_hline(yintercept = 0, colour = "#BBC5C5") + geom_point(colour = colours()[1], alpha = 0.7) +
          scale_size_area(max_size = 10) + labs(title = "Residuals versus leverage", x = "Leverage", y = "Standardised residual", size = "Cook's distance")
      } else {
        p <- ggplot(q, aes(x = Fitted, y = Residual)) + geom_hline(yintercept = 0, colour = "#BBC5C5") +
          geom_point(colour = colours()[1], alpha = 0.7) + geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = colours()[2]) +
          labs(title = "Linearity and spread: residuals versus fitted", x = "Fitted concentration", y = "Residual concentration")
      }
    }
    print(p + plot_theme())
  }, res = 110, alt = "Selected regression coefficient or assumption diagnostic plot for the current sample.")
  output$diagnostic_reading <- renderUI({
    r <- adjusted(); if (!r$ok) return(NULL)
    w <- shapiro.test(resid(r$model)); cooks <- cooks.distance(r$model)
    text <- switch(input$model_view,
      coefficients = "Each interval shows uncertainty about one predictor's slope, accounting for the other two. An interval crossing zero does not give clear evidence of a nonzero slope. Units differ across predictors, so coefficient magnitudes should not be compared directly as measures of importance.",
      residuals = "Residuals are observed minus fitted concentration. Look for a roughly horizontal smooth and similar vertical spread across the chart. Curvature raises questions about a straight-line mean; changing spread raises questions about equal error variance.",
      qq = "Points should follow the reference line if the model errors are approximately normal. Departures in the tails are a reason to treat conventional model intervals and tests cautiously.",
      scale = "A roughly horizontal smooth is consistent with similar residual spread. A rising or falling smooth suggests unequal error variance, which can affect conventional intervals and tests.",
      leverage = "Leverage describes how unusual a student's predictor values are. Larger circles indicate greater Cook's distance, meaning more potential influence on the fitted model. This flags observations for review; it is not a deletion rule.")
    note(tags$p(text), tags$p(paste0("Current model: residual normality check (Shapiro-Wilk) p ",
      if (w$p.value < 0.0001) "< 0.0001" else paste0("= ", fmt(w$p.value, 4)), ". ",
      if (w$p.value < 0.05) "The check indicates a departure from normality." else "The check does not detect a departure at 5%; examine the Q-Q plot as well.",
      " Cook's distance exceeds 4/n in ", sum(cooks > 4 / r$n), " responses (threshold ", fmt(4 / r$n, 4), ").")))
  })
  public_data <- reactive({
    d <- filtered()
    names(d) <- c("Lecture section", unname(variable_labels[numeric_vars]))
    d
  })
  output$response_table <- renderDT({
    datatable(public_data(), rownames = FALSE, options = list(pageLength = 8, lengthMenu = c(8, 16, 32, 64),
      scrollX = TRUE, order = list()), filter = "none")
  }, server = FALSE)
  output$download_data <- downloadHandler(filename = function() "STA304_selected_responses.csv",
    content = function(file) write.csv(public_data(), file, row.names = FALSE, na = ""))
}

# Explicit local helper avoids relying on unexported package operators.
`%||%` <- function(x, y) if (is.null(x)) y else x
shinyApp(ui = ui, server = server)

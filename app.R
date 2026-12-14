library(shiny)
library(bslib)
library(bsicons)
library(ggplot2)
library(hdnom)
library(markdown)

source("R/translations.R", local = TRUE)
source("R/model_utils.R", local = TRUE)

clinical_bundle <- load_nomogram_bundle("clinical", base_dir = ".")
paraclinical_bundle <- load_nomogram_bundle("paraclinical", base_dir = ".")

tip_icon <- function(tip_key, initial_lang = "en") {
  tags$span(
    class = "ms-1 text-muted tip-trigger",
    `data-tip-key` = tip_key,
    `data-bs-toggle` = "tooltip",
    `data-bs-placement` = "top",
    onclick = "event.preventDefault(); event.stopPropagation();",
    title = tr(tip_key, initial_lang),
    bs_icon("info-circle")
  )
}

lbl <- function(label_key, tip_key, initial_lang = "en") {
  tags$span(
    tags$span(`data-lbl-key` = label_key, tr(label_key, initial_lang)),
    tip_icon(tip_key, initial_lang)
  )
}

ui <- page_navbar(
  id = "main_nav",
  title = tags$span(
    bs_icon("heart-pulse-fill", class = "me-2"),
    tags$span(`data-lbl-key` = "app_title", tr("app_title", "en"))
  ),
  window_title = "Severe Mastitis Survival Nomogram — UdeM",
  theme = bs_theme(
    version = 5,
    bg = "#ffffff",
    fg = "#0B113A",
    primary = "#0057AC",
    secondary = "#0B113A",
    base_font = font_google("Figtree")
  ),
  header = tags$head(
    tags$style(HTML("
      .navbar { background-color: #0B113A !important; }
      .navbar .navbar-brand, .navbar .nav-link { color: #ffffff !important; }
      .navbar .nav-link.active { border-bottom: 2px solid #ffffff; font-weight: 600; }
      .kpi-value { font-size: 2.6rem; font-weight: 700; line-height: 1.1; }
      .lang-pill .shiny-input-radiogroup { margin-bottom: 0; }
      .lang-pill .radio-inline { color: rgba(255,255,255,0.95); font-weight: 600; margin-right: 8px; }
      .tip-trigger { cursor: help; }
      .sticky-pred { position: sticky; top: 1rem; }
    ")),
    tags$script(HTML("
      $(document).on('shiny:connected', function() {
        document.querySelectorAll('[data-bs-toggle=\"tooltip\"]').forEach(function(el) {
          new bootstrap.Tooltip(el);
        });
      });
      Shiny.addCustomMessageHandler('update-i18n', function(msg) {
        if (msg.labels) {
          Object.keys(msg.labels).forEach(function(key) {
            document.querySelectorAll('[data-lbl-key=\"' + key + '\"]').forEach(function(el) {
              el.textContent = msg.labels[key];
            });
          });
        }
        if (msg.tips) {
          Object.keys(msg.tips).forEach(function(key) {
            document.querySelectorAll('[data-tip-key=\"' + key + '\"]').forEach(function(el) {
              var inst = bootstrap.Tooltip.getInstance(el);
              if (inst) { inst.dispose(); }
              el.setAttribute('title', msg.tips[key]);
              el.removeAttribute('data-bs-original-title');
              new bootstrap.Tooltip(el);
            });
          });
        }
      });
    "))
  ),

  nav_panel(
    title = tags$span(`data-lbl-key` = "nav_home", tr("nav_home", "en")),
    value = "home",

    div(
      class = "d-flex flex-wrap align-items-center justify-content-between gap-2 mb-3 p-3 bg-light rounded border",
      div(
        class = "d-flex align-items-center gap-3",
        input_switch(
          id = "paraclinical_mode",
          label = lbl("model_switch_label", "model_switch_help", "en"),
          value = FALSE
        )
      ),
      div(
        class = "d-flex align-items-center gap-2",
        uiOutput("model_badge", inline = TRUE),
        actionButton(
          "reset_btn",
          label = tags$span(`data-lbl-key` = "btn_reset", tr("btn_reset", "en")),
          icon = icon("rotate-left"),
          class = "btn-outline-secondary btn-sm"
        )
      )
    ),

    layout_columns(
      col_widths = c(7, 5),

      # Left column: Clinical & Paraclinical Inputs
      div(
        card(
          class = "mb-3",
          card_header(tags$strong(tags$span(`data-lbl-key` = "sec_history", tr("sec_history", "en")))),
          layout_columns(
            col_widths = c(6, 6),
            numericInput("days_in_milk", lbl("days_in_milk_label", "days_in_milk_help"), value = DEFAULTS$days_in_milk, min = 0, max = 1000, step = 1),
            numericInput("lactation_number", lbl("lactation_number_label", "lactation_number_help"), value = DEFAULTS$lactation_number, min = 1, max = 20, step = 1)
          )
        ),

        card(
          class = "mb-3",
          card_header(tags$strong(tags$span(`data-lbl-key` = "sec_clinical", tr("sec_clinical", "en")))),
          layout_columns(
            col_widths = c(6, 6),
            selectInput("general_state", lbl("general_state_label", "general_state_help"), choices = tr_choices("general_state_choices", "en"), selected = DEFAULTS$general_state),
            selectInput("appetite", lbl("appetite_label", "appetite_help"), choices = tr_choices("appetite_choices", "en"), selected = DEFAULTS$appetite),
            numericInput("temperature", lbl("temperature_label", "temperature_help"), value = DEFAULTS$temperature, min = 30, max = 45, step = 0.1),
            numericInput("heart_rate", lbl("heart_rate_label", "heart_rate_help"), value = DEFAULTS$heart_rate, min = 20, max = 220, step = 1),
            numericInput("respiratory_rate", lbl("respiratory_rate_label", "respiratory_rate_help"), value = DEFAULTS$respiratory_rate, min = 5, max = 160, step = 1),
            selectInput("crt", lbl("crt_label", "crt_help"), choices = tr_choices("crt_choices", "en"), selected = DEFAULTS$crt),
            numericInput("ruminal_frequency", lbl("ruminal_frequency_label", "ruminal_frequency_help"), value = DEFAULTS$ruminal_frequency, min = 0, max = 10, step = 1),
            selectInput("dehydration", lbl("dehydration_label", "dehydration_help"), choices = tr_choices("dehydration_choices", "en"), selected = DEFAULTS$dehydration),
            div(class = "pt-2", input_switch("downer_cow", lbl("downer_cow_label", "downer_cow_help"), value = DEFAULTS$downer_cow)),
            div(class = "pt-2", input_switch("diarrhea", lbl("diarrhea_label", "diarrhea_help"), value = DEFAULTS$diarrhea))
          )
        ),

        card(
          class = "mb-3",
          card_header(tags$strong(tags$span(`data-lbl-key` = "sec_mammary", tr("sec_mammary", "en")))),
          input_switch("several_quarters", lbl("several_quarters_label", "several_quarters_help"), value = DEFAULTS$several_quarters)
        ),

        conditionalPanel(
          condition = "input.paraclinical_mode == true",
          card(
            class = "mb-3 border-primary",
            card_header(
              class = "bg-primary text-white",
              tags$strong(tags$span(`data-lbl-key` = "sec_paraclinical", tr("sec_paraclinical", "en")))
            ),
            layout_columns(
              col_widths = c(6, 6),
              numericInput("lactate", lbl("lactate_label", "lactate_help"), value = DEFAULTS$lactate, min = 0, max = 30, step = 0.1),
              numericInput("hematocrit", lbl("hematocrit_label", "hematocrit_help"), value = DEFAULTS$hematocrit, min = 5, max = 75, step = 1),
              numericInput("troponin", lbl("troponin_label", "troponin_help"), value = DEFAULTS$troponin, min = 0, max = 100, step = 0.01),
              numericInput("fibrinogen", lbl("fibrinogen_label", "fibrinogen_help"), value = DEFAULTS$fibrinogen, min = 0, max = 30, step = 0.5),
              numericInput("leucocytes", lbl("leucocytes_label", "leucocytes_help"), value = DEFAULTS$leucocytes, min = 0, max = 100, step = 0.1),
              numericInput("neutrophils", lbl("neutrophils_label", "neutrophils_help"), value = DEFAULTS$neutrophils, min = 0, max = 100, step = 0.1),
              numericInput("band_neutrophils", lbl("band_neutrophils_label", "band_neutrophils_help"), value = DEFAULTS$band_neutrophils, min = 0, max = 50, step = 0.01),
              numericInput("monocytes", lbl("monocytes_label", "monocytes_help"), value = DEFAULTS$monocytes, min = 0, max = 20, step = 0.01),
              numericInput("platelets", lbl("platelets_label", "platelets_help"), value = DEFAULTS$platelets, min = 0, max = 1500, step = 5),
              selectInput("bacteriology", lbl("bacteriology_label", "bacteriology_help"), choices = tr_choices("bacteriology_choices", "en"), selected = DEFAULTS$bacteriology),
              div(class = "pt-2", input_switch("toxic_neutrophils", lbl("toxic_neutrophils_label", "toxic_neutrophils_help"), value = DEFAULTS$toxic_neutrophils))
            )
          )
        )
      ),

      # Right column: Prediction & Survival Curve
      div(
        class = "sticky-pred",
        card(
          card_header(tags$strong(tags$span(`data-lbl-key` = "sec_prediction", tr("sec_prediction", "en")))),
          sliderInput("pred_at", lbl("pred_at_label", "pred_at_help"), min = 0, max = 60, value = 60, step = 1),
          actionButton(
            "calc_pred_btn",
            label = tags$span(`data-lbl-key` = "btn_predict", tr("btn_predict", "en")),
            icon = icon("calculator"),
            class = "btn-primary w-100 mb-3"
          ),
          uiOutput("prediction_kpi"),
          plotOutput("survival_plot", height = "270px")
        )
      )
    )
  ),

  nav_panel(
    title = tags$span(`data-lbl-key` = "nav_about", tr("nav_about", "en")),
    value = "about",
    card(
      class = "mt-2",
      uiOutput("about_content")
    )
  ),

  nav_spacer(),
  nav_item(
    div(
      class = "lang-pill d-flex align-items-center",
      radioButtons("lang", label = NULL, choices = c("EN" = "en", "FR" = "fr"), selected = "en", inline = TRUE)
    )
  )
)

server <- function(input, output, session) {
  current_lang <- reactive({
    if (is.null(input$lang) || !(input$lang %in% c("fr", "en"))) "en" else input$lang
  })

  current_mode <- reactive({
    if (isTRUE(input$paraclinical_mode)) "paraclinical" else "clinical"
  })

  output$model_badge <- renderUI({
    lang <- current_lang()
    if (current_mode() == "paraclinical") {
      tags$span(class = "badge bg-primary", tr("badge_paraclinical", lang))
    } else {
      tags$span(class = "badge bg-secondary", tr("badge_clinical", lang))
    }
  })

  # Update labels, tooltips, and select choices on language change without resetting values
  observeEvent(input$lang, {
    lang <- current_lang()
    dict <- TRANSLATIONS[[lang]]

    label_keys <- grep("(_label|_title|^nav_|^sec_|^btn_|^out_|^plot_)", names(dict), value = TRUE)
    tip_keys <- grep("_help$", names(dict), value = TRUE)

    session$sendCustomMessage("update-i18n", list(
      labels = dict[label_keys],
      tips = dict[tip_keys]
    ))

    updateSelectInput(session, "general_state", choices = tr_choices("general_state_choices", lang), selected = isolate(input$general_state))
    updateSelectInput(session, "appetite", choices = tr_choices("appetite_choices", lang), selected = isolate(input$appetite))
    updateSelectInput(session, "crt", choices = tr_choices("crt_choices", lang), selected = isolate(input$crt))
    updateSelectInput(session, "dehydration", choices = tr_choices("dehydration_choices", lang), selected = isolate(input$dehydration))
    updateSelectInput(session, "bacteriology", choices = tr_choices("bacteriology_choices", lang), selected = isolate(input$bacteriology))
  }, ignoreInit = TRUE)

  # Reset all inputs to cohort medians
  observeEvent(input$reset_btn, {
    updateNumericInput(session, "days_in_milk", value = DEFAULTS$days_in_milk)
    updateNumericInput(session, "lactation_number", value = DEFAULTS$lactation_number)
    update_switch("downer_cow", value = DEFAULTS$downer_cow, session = session)
    updateSelectInput(session, "general_state", selected = DEFAULTS$general_state)
    updateSelectInput(session, "appetite", selected = DEFAULTS$appetite)
    updateNumericInput(session, "temperature", value = DEFAULTS$temperature)
    updateNumericInput(session, "heart_rate", value = DEFAULTS$heart_rate)
    updateNumericInput(session, "respiratory_rate", value = DEFAULTS$respiratory_rate)
    updateSelectInput(session, "crt", selected = DEFAULTS$crt)
    updateNumericInput(session, "ruminal_frequency", value = DEFAULTS$ruminal_frequency)
    updateSelectInput(session, "dehydration", selected = DEFAULTS$dehydration)
    update_switch("diarrhea", value = DEFAULTS$diarrhea, session = session)
    update_switch("several_quarters", value = DEFAULTS$several_quarters, session = session)

    updateNumericInput(session, "troponin", value = DEFAULTS$troponin)
    updateNumericInput(session, "lactate", value = DEFAULTS$lactate)
    updateNumericInput(session, "hematocrit", value = DEFAULTS$hematocrit)
    updateNumericInput(session, "platelets", value = DEFAULTS$platelets)
    updateNumericInput(session, "leucocytes", value = DEFAULTS$leucocytes)
    updateNumericInput(session, "neutrophils", value = DEFAULTS$neutrophils)
    updateNumericInput(session, "band_neutrophils", value = DEFAULTS$band_neutrophils)
    update_switch("toxic_neutrophils", value = DEFAULTS$toxic_neutrophils, session = session)
    updateNumericInput(session, "monocytes", value = DEFAULTS$monocytes)
    updateNumericInput(session, "fibrinogen", value = DEFAULTS$fibrinogen)
    updateSelectInput(session, "bacteriology", selected = DEFAULTS$bacteriology)
    updateSliderInput(session, "pred_at", value = 60)

    mode <- current_mode()
    bundle <- if (mode == "paraclinical") paraclinical_bundle else clinical_bundle
    newx <- build_newx(DEFAULTS, mode = mode, target_cols = bundle$cols)
    prob <- predict_survival_point(bundle, newx, pred_at = 60)
    curve <- predict_survival_curve(bundle, newx, times = seq(0, 60, by = 5))
    prediction_result(list(prob = prob, pred_at = 60, curve = curve))
  })

  collect_inputs <- reactive({
    list(
      days_in_milk = input$days_in_milk,
      lactation_number = input$lactation_number,
      downer_cow = input$downer_cow,
      general_state = input$general_state,
      appetite = input$appetite,
      temperature = input$temperature,
      heart_rate = input$heart_rate,
      respiratory_rate = input$respiratory_rate,
      crt = input$crt,
      ruminal_frequency = input$ruminal_frequency,
      dehydration = input$dehydration,
      diarrhea = input$diarrhea,
      several_quarters = input$several_quarters,
      troponin = input$troponin,
      lactate = input$lactate,
      hematocrit = input$hematocrit,
      platelets = input$platelets,
      leucocytes = input$leucocytes,
      neutrophils = input$neutrophils,
      band_neutrophils = input$band_neutrophils,
      toxic_neutrophils = input$toxic_neutrophils,
      monocytes = input$monocytes,
      fibrinogen = input$fibrinogen,
      bacteriology = input$bacteriology
    )
  })

  prediction_result <- reactiveVal(NULL)

  observeEvent(list(input$calc_pred_btn, input$paraclinical_mode), {
    mode <- current_mode()
    bundle <- if (mode == "paraclinical") paraclinical_bundle else clinical_bundle
    newx <- build_newx(collect_inputs(), mode = mode, target_cols = bundle$cols)
    pred_at <- if (is.null(input$pred_at) || is.na(input$pred_at)) 60 else input$pred_at
    prob <- predict_survival_point(bundle, newx, pred_at = pred_at)
    curve <- predict_survival_curve(bundle, newx, times = seq(0, 60, by = 5))
    prediction_result(list(prob = prob, pred_at = pred_at, curve = curve))
  }, ignoreNULL = FALSE)

  output$prediction_kpi <- renderUI({
    res <- prediction_result()
    lang <- current_lang()
    pct <- round(res$prob * 100, 1)
    risk_pct <- round((1 - res$prob) * 100, 1)
    bar_class <- if (pct >= 70) "bg-success" else if (pct >= 40) "bg-warning" else "bg-danger"

    div(
      class = "p-3 mb-3 rounded bg-light border text-center",
      div(class = "text-muted small mb-1", paste(tr("out_prob_title", lang), tr("out_horizon_prefix", lang), res$pred_at)),
      div(class = "kpi-value text-primary mb-2", paste0(pct, " %")),
      div(
        class = "progress mb-2", style = "height: 10px;",
        div(class = paste("progress-bar", bar_class), role = "progressbar", style = paste0("width: ", pct, "%;"))
      ),
      div(class = "small text-muted", paste0(tr("out_cull_risk", lang), " : ", risk_pct, " %"))
    )
  })

  output$survival_plot <- renderPlot({
    res <- prediction_result()
    lang <- current_lang()
    df <- res$curve

    ggplot(df, aes(x = time, y = survival)) +
      geom_ribbon(aes(ymin = 0, ymax = survival), fill = "#0057AC", alpha = 0.12) +
      geom_line(color = "#0057AC", linewidth = 1.2) +
      geom_point(data = data.frame(time = res$pred_at, survival = res$prob), color = "#d9534f", size = 3.5) +
      geom_vline(xintercept = res$pred_at, linetype = "dashed", color = "#d9534f", alpha = 0.7) +
      scale_y_continuous(limits = c(0, 1), labels = function(x) paste0(round(x * 100), "%")) +
      scale_x_continuous(breaks = seq(0, 60, by = 10)) +
      labs(
        title = tr("plot_title", lang),
        x = tr("plot_xlab", lang),
        y = tr("plot_ylab", lang)
      ) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold", size = 12))
  })

  output$about_content <- renderUI({
    file <- if (current_lang() == "fr") "about_fr.md" else "about_en.md"
    includeMarkdown(file)
  })
}

shinyApp(ui = ui, server = server)

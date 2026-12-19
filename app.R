suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(plotly)
  library(dplyr)
  library(htmltools)
  library(stringr)
})

# Ensure UTF-8 for Portuguese characters regardless of system locale
suppressWarnings(Sys.setlocale("LC_CTYPE", "UTF-8"))
suppressWarnings(Sys.setlocale("LC_COLLATE", "UTF-8"))

# Photos are uploaded per session and cropped to circles on the fly
# (see resolve_uploaded_images in R/uploaded_images.R) — nothing is pre-generated
# or served as a static file.

# Texto da UI fixa: sai em inglês (o idioma padrão) e www/i18n.js troca pelo
# idioma escolhido a partir da chave `data-i18n` (ver R/i18n.R).
i18n_span <- function(key) tags$span(`data-i18n` = key, tr(key, "en"))

ui <- bslib::page_navbar(
  title = i18n_span("app.title"),
  window_title = "Family Tree Lite",
  bg = "#1E5A3A",
  # Só a árvore estica para caber na janela; a aba de análises rola como página.
  fillable = "tree",
  header = tags$head(
    tags$script(src = "tree_scale.js"),
    tags$script(src = "i18n.js")
  ),
  theme = bslib::bs_add_rules(
    bslib::bs_theme(
      version = 5,
      bootswatch = "flatly",
      primary = "#7D3C98"
    ),
    c(
      ".navbar .nav-link, .navbar .nav-link.active { color: #F5EFE0 !important; }",
      # O cartão da barra lateral é clicável por inteiro (ver R/person_card.R):
      # precisa parecer clicável.
      ".person-card { cursor: pointer; transition: box-shadow .15s ease; }",
      ".person-card:hover { box-shadow: 0 2px 10px rgba(0,0,0,.14); }",
      ".person-card:focus-visible { outline: 2px solid #7D3C98; outline-offset: 2px; }",
      ".person-card:hover .person-card-cta { filter: brightness(1.12); }",
      ".lang-toggle .btn { padding: .1rem .5rem; font-size: .75rem; font-weight: 600; }"
    )
  ),

  bslib::nav_panel(
    title = i18n_span("nav.tree"),
    value = "tree",
    # CSV e fotos entram só pelo modal (R/help_modal.R); a barra lateral fica
    # para os aniversariantes, a busca e o cartão da pessoa.
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 380,
        uiOutput("birthday_card"),
        selectizeInput(
          inputId = "name",
          label = i18n_span("search.label"),
          choices = NULL,
          selected = NULL,
          multiple = FALSE
        ),
        uiOutput("person_card")
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(textOutput("csv_status", inline = TRUE)),
        plotlyOutput("csv_plot", height = "780px")
      )
    )
  ),

  bslib::nav_panel(
    title = i18n_span("nav.stats"),
    value = "stats",
    uiOutput("stats_panel")
  ),

  bslib::nav_panel(
    title = i18n_span("nav.kin"),
    value = "kin",
    # As caixas ficam fixas na página (e não dentro de um renderUI) para o
    # updateSelectizeInput do CSV encontrá-las mesmo com a aba fechada.
    bslib::card(
      class = "mb-3 h-100",
      bslib::card_body(
        bslib::layout_columns(
          col_widths = c(5, 2, 5),
          fill = FALSE,
          selectizeInput(
            "kin_a",
            i18n_span("kin.person1"),
            choices = NULL,
            width = "100%",
            options = list(placeholder = tr("kin.placeholder", "en"))
          ),
          tags$div(
            class = "d-flex justify-content-center align-items-end h-100 pb-3",
            actionButton(
              "kin_swap",
              NULL,
              icon = icon("right-left"),
              class = "btn-outline-secondary",
              title = tr("kin.swap", "en"),
              `data-i18n-title` = "kin.swap"
            )
          ),
          selectizeInput(
            "kin_b",
            i18n_span("kin.person2"),
            choices = NULL,
            width = "100%",
            options = list(placeholder = tr("kin.placeholder", "en"))
          )
        )
      )
    ),
    uiOutput("kinship_result")
  ),

  # Depois do painel e do espaçador: a aba fica à esquerda e o atalho para o
  # modal de instruções (R/help_modal.R) encosta na direita da barra.
  bslib::nav_spacer(),
  bslib::nav_item(
    actionLink(
      "open_start",
      i18n_span("nav.load"),
      icon = icon("upload"),
      class = "nav-link"
    )
  ),
  bslib::nav_item(
    actionLink("show_help", i18n_span("nav.help"), class = "nav-link")
  ),
  # Idioma: www/i18n.js marca o botão ativo e manda `input$lang`.
  bslib::nav_item(
    tags$div(
      class = "btn-group lang-toggle ms-lg-2 my-1",
      role = "group",
      `aria-label` = "Language / Idioma",
      tags$button(type = "button", class = "btn btn-outline-light", `data-lang` = "en", "EN"),
      tags$button(type = "button", class = "btn btn-outline-light", `data-lang` = "pt", "PT")
    )
  )
)

server <- function(input, output, session) {
  focus_name <- reactiveVal(NULL)

  # --- Idioma ---
  # `input$lang` vem de www/i18n.js (localStorage, padrão "en"). reactiveVal só
  # invalida quando o valor muda, então mandar o mesmo idioma não redesenha nada.
  lang <- reactiveVal("en")
  observeEvent(input$lang, lang(valid_lang(input$lang)))
  observe(session$sendCustomMessage("i18n", i18n_static(lang())))

  # Qual modal foi aberto por último, para reabri-lo no idioma novo se ele
  # estiver na tela quando o idioma mudar.
  current_modal <- reactiveVal(NULL)
  open_modal <- function(which) {
    current_modal(which)
    showModal(switch(
      which,
      welcome = welcome_modal(lang()),
      help = help_modal(lang()),
      focused = focused_modal()
    ))
  }
  observeEvent(lang(), ignoreInit = TRUE, {
    if (isTRUE(input$modal_open) && !is.null(current_modal())) {
      open_modal(current_modal())
    }
  })

  # Abre pedindo o CSV (ou o exemplo); as instruções ficam a um clique, no
  # próprio modal ou no link "Como usar". Espera o primeiro `input$lang` para
  # já abrir no idioma guardado.
  observeEvent(input$lang, once = TRUE, {
    lang(valid_lang(input$lang))
    open_modal("welcome")
  })
  observeEvent(input$show_help, open_modal("help"))
  observeEvent(input$show_help_start, open_modal("help"))
  observeEvent(input$back_to_start, open_modal("welcome"))
  observeEvent(input$open_start, open_modal("welcome"))

  # Per-session scratch folder for cropped photos; removed when the session ends.
  work_dir <- tempfile("photos_")
  dir.create(work_dir)
  session$onSessionEnded(function() unlink(work_dir, recursive = TRUE))

  # --- Aba da árvore ---
  csv_family <- reactiveVal(NULL)
  csv_error <- reactiveVal(NULL)
  # O input de fotos mora no modal e some com ele: guarda-se o upload aqui.
  photo_uploads <- reactiveVal(NULL)
  observeEvent(input$photos, photo_uploads(input$photos))

  # Family data with uploaded photos resolved to embedded (base64) images.
  family_resolved <- reactive({
    fam <- csv_family()
    req(fam)
    resolve_uploaded_images(fam, photo_uploads(), work_dir)
  })

  focused_modal <- function() {
    modalDialog(
      title = NULL,
      plotlyOutput("focused_plot", height = "520px"),
      footer = modalButton(tr("modal.close", lang())),
      size = "l",
      easyClose = TRUE
    )
  }

  error_text <- function(err) {
    if (is.null(err$key)) err$text else do.call(tr, c(list(err$key, lang()), err$args))
  }

  # Mesmo caminho para o CSV enviado e para o exemplo embutido.
  load_csv_path <- function(path) {
    tryCatch(
      {
        fam <- load_family_csv(path)
        csv_family(fam)
        csv_error(NULL)
      },
      error = function(e) {
        # Erros do load_family_csv trazem a chave do dicionário: a mensagem é
        # montada na hora de mostrar, no idioma do momento.
        err <- if (inherits(e, "i18n_error")) {
          list(key = e$key, args = e$args)
        } else {
          list(text = conditionMessage(e))
        }
        csv_family(NULL)
        csv_error(err)
        showNotification(
          tr("load.error_notification", lang(), msg = error_text(err)),
          type = "error",
          duration = 10
        )
      }
    )
  }

  # O modal continua aberto depois do CSV, para dar tempo de escolher as fotos.
  observeEvent(input$csv_upload, load_csv_path(input$csv_upload$datapath))

  # Exemplo para quem quer ver o app funcionando sem preparar um CSV.
  observeEvent(input$use_example, {
    load_csv_path("tests/fixtures/family_sample.csv")
    removeModal()
  })

  output$load_status <- renderUI({
    err <- csv_error()
    fam <- csv_family()
    n_photos <- NROW(photo_uploads())
    if (!is.null(err)) {
      return(tags$div(
        class = "text-danger small",
        icon("circle-xmark"),
        " ",
        error_text(err)
      ))
    }
    if (is.null(fam) && n_photos == 0) {
      return(NULL)
    }
    tags$div(
      class = "small",
      style = "color:#1E5A3A;",
      if (!is.null(fam)) {
        tags$div(
          icon("circle-check"),
          " ",
          tr_n("load.people", sum(!fam$is_placeholder), lang())
        )
      },
      generation_status_ui(attr(fam, "generation_report"), lang()),
      if (n_photos > 0) {
        tags$div(
          icon("circle-check"),
          " ",
          tr_n("load.photos", n_photos, lang())
        )
      }
    )
  })

  # Placeholders existem só para nenhum ramo ficar solto no desenho (ver
  # R/placeholders.R): não são gente que se busque, se conte ou em que se clique.
  searchable_names <- function(fam) sort(fam$name[!fam$is_placeholder])
  is_placeholder_name <- function(fam, nm) {
    isTRUE(fam$is_placeholder[match(nm, fam$name)])
  }

  observeEvent(csv_family(), {
    fam <- csv_family()
    if (!is.null(fam)) {
      updateSelectizeInput(
        session,
        "name",
        choices = c("", searchable_names(fam)),
        server = TRUE
      )
    } else {
      updateSelectizeInput(session, "name", choices = NULL)
    }
    # Na aba de parentesco as opções vão todas para o navegador: o selectize
    # filtra enquanto se digita, inclusive sem acento.
    for (id in c("kin_a", "kin_b")) {
      updateSelectizeInput(
        session,
        id,
        choices = if (is.null(fam)) {
          character(0)
        } else {
          c("", searchable_names(fam))
        },
        selected = "",
        # Trocar as opções recria o selectize com o placeholder da UI (em
        # inglês): repete aqui o do idioma atual.
        options = list(placeholder = tr("kin.placeholder", lang()))
      )
    }
  })

  # Buscar pelo nome e clicar numa bola da árvore fazem a mesma coisa: preencher
  # o cartão da barra lateral. A árvore focada só abre pelo clique no cartão —
  # abrindo-a junto, como antes, o modal tapava o próprio cartão que a pessoa
  # tinha acabado de pedir.
  observeEvent(input$name, {
    if (!is.null(input$name) && nzchar(input$name)) {
      focus_name(input$name)
    }
  })

  observeEvent(input$show_tree, {
    req(focus_name())
    open_modal("focused")
  })

  # Preenche o cartão e faz a caixa de busca acompanhar.
  select_person <- function(nm) {
    fam <- csv_family()
    if (is.null(nm) || is.null(fam) || is_placeholder_name(fam, nm)) {
      return()
    }
    focus_name(nm)
    # Com selectize servido pelo servidor, `selected` sozinho não pega: a opção
    # precisa vir junto para a caixa de busca acompanhar a bola clicada.
    updateSelectizeInput(
      session,
      "name",
      choices = c("", searchable_names(fam)),
      selected = nm,
      server = TRUE
    )
  }

  observeEvent(plotly::event_data("plotly_click", source = "overview"), {
    select_person(
      plotly::event_data("plotly_click", source = "overview")$customdata
    )
  })
  observeEvent(input$birthday_pick, select_person(input$birthday_pick))

  # Aniversariantes do mês: fixado no topo da barra lateral até a pessoa
  # remover; aí some pelo resto da sessão.
  birthdays_hidden <- reactiveVal(FALSE)
  observeEvent(input$hide_birthdays, birthdays_hidden(TRUE))
  # Quantos meses à frente (ou atrás, se negativo) do mês atual o cartão mostra.
  birthday_offset <- reactiveVal(0L)
  observeEvent(input$birthday_nav, {
    step <- as.integer(input$birthday_nav$step)
    birthday_offset(if (step == 0L) 0L else birthday_offset() + step)
  })
  output$birthday_card <- renderUI({
    fam <- csv_family()
    if (is.null(fam) || birthdays_hidden()) {
      return(NULL)
    }
    today <- Sys.Date()
    first_of_month <- as.Date(format(today, "%Y-%m-01"))
    view <- if (birthday_offset() == 0L) {
      first_of_month
    } else {
      seq(
        first_of_month,
        by = paste(birthday_offset(), "months"),
        length.out = 2
      )[2]
    }
    birthday_card_ui(fam, view = view, today = today, lang = lang())
  })

  observeEvent(plotly::event_data("plotly_click", source = "focused"), {
    click <- plotly::event_data("plotly_click", source = "focused")
    fam <- csv_family()
    nm <- click$customdata
    if (is.null(nm) || is.null(fam) || is_placeholder_name(fam, nm)) {
      return()
    }
    focus_name(nm)
  })

  output$person_card <- renderUI({
    fam <- csv_family()
    nm <- focus_name()
    if (is.null(fam) || is.null(nm)) {
      return(NULL)
    }
    person_card_ui(family_resolved(), nm, lang())
  })

  output$csv_status <- renderText({
    err <- csv_error()
    if (!is.null(err)) {
      return(tr("status.error", lang(), msg = error_text(err)))
    }
    fam <- csv_family()
    if (is.null(fam)) {
      return(tr("status.empty", lang()))
    }
    n_real <- sum(!fam$is_placeholder)
    n_pending <- sum(fam$is_placeholder)
    if (n_pending > 0) {
      tr("status.loaded_pending", lang(), n = n_real, k = n_pending)
    } else {
      tr_n("status.loaded", n_real, lang())
    }
  })

  output$csv_plot <- renderPlotly({
    fam <- csv_family()
    if (is.null(fam)) {
      return(
        plotly::plot_ly() |>
          plotly::layout(
            xaxis = list(visible = FALSE),
            yaxis = list(visible = FALSE),
            annotations = list(list(
              text = tr("tree.empty", lang()),
              x = 0.5,
              y = 0.5,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 14, color = "#7F8C8D")
            )),
            plot_bgcolor = "#FAFAFA",
            paper_bgcolor = "#FAFAFA"
          )
      )
    }
    render_overview(family_resolved(), lang())
  })

  output$focused_plot <- renderPlotly({
    fn <- focus_name()
    req(fn, csv_family())
    render_focused(family_resolved(), fn, lang())
  })

  # --- Aba de análises ---
  stats <- reactive({
    fam <- csv_family()
    req(fam)
    family_stats(fam, lang = lang())
  })

  # Um gráfico dentro de uma seção: título pequeno, sem moldura própria — a
  # moldura é a da seção.
  stats_chart <- function(title, output_id, height = "340px") {
    tags$div(
      tags$h6(class = "mb-2", style = "color:#566573;font-weight:600;", title),
      plotlyOutput(output_id, height = height)
    )
  }

  # Seção que agrupa gráficos do mesmo tema num retângulo maior.
  stats_section <- function(title, icon_name, ...) {
    bslib::card(
      class = "mb-3",
      bslib::card_header(
        class = "fs-5 fw-semibold",
        style = "color:#1E5A3A;",
        icon(icon_name, class = "me-2"),
        title
      ),
      bslib::card_body(...)
    )
  }

  # Aviso das abas que dependem do CSV, enquanto nada foi carregado.
  empty_panel <- function() {
    bslib::card(
      bslib::card_body(
        class = "text-center text-muted py-5",
        tr_html("panel.empty", lang())
      )
    )
  }

  output$stats_panel <- renderUI({
    if (is.null(csv_family())) {
      return(empty_panel())
    }
    l <- lang()
    st <- stats()
    o <- st$overview
    # Gráficos com uma barra por núcleo crescem com o número de núcleos.
    n_nuclei <- nrow(st$by_nucleus)
    nucleus_height <- paste0(max(260, 60 + 42 * n_nuclei), "px")
    top_height <- paste0(max(340, 90 + 42 * (n_nuclei + 1)), "px")

    age_detail <- tr("stats.age_detail", l, n = o$n_age_alive)
    if (o$n_age_death > 0) {
      age_detail <- paste0(
        age_detail,
        tr(
          "stats.age_death",
          l,
          age = format_num(o$mean_age_death, 0, l),
          n = o$n_age_death
        )
      )
    }

    sex_icon <- function(name, sex) {
      icon(name, style = paste0("color: ", SEX_COLORS[[sex]], ";"))
    }

    tagList(
      bslib::layout_column_wrap(
        width = "200px",
        fill = FALSE,
        bslib::value_box(
          title = tr("stats.people", l),
          value = o$n,
          showcase = icon("users"),
          tr_n("stats.nuclei", o$n_nuclei, l)
        ),
        bslib::value_box(
          title = tr("stats.generations", l),
          value = o$n_generations,
          showcase = icon("layer-group"),
          tr("stats.alive_deceased", l, alive = o$n_alive, dead = o$n_deceased)
        ),
        bslib::value_box(
          title = tr("stats.mean_age", l),
          value = tr("stats.years", l, n = format_num(o$mean_age_alive, 0, l)),
          showcase = icon("cake-candles"),
          age_detail
        ),
        bslib::value_box(
          title = tr("stats.women", l),
          value = format_pct(o$n_f, o$n, lang = l),
          showcase = sex_icon("venus", "F"),
          tr_n("stats.women_n", o$n_f, l)
        ),
        bslib::value_box(
          title = tr("stats.men", l),
          value = format_pct(o$n_m, o$n, lang = l),
          showcase = sex_icon("mars", "M"),
          tr_n("stats.men_n", o$n_m, l),
          if (o$n_sex_unknown > 0) {
            tags$div(class = "small", tr("stats.sex_unknown_n", l, n = o$n_sex_unknown))
          }
        )
      ),
      stats_section(
        tr("stats.sec_gender", l),
        "venus-mars",
        bslib::layout_column_wrap(
          width = 1 / 2,
          fill = FALSE,
          gap = "2rem",
          stats_chart(tr("stats.chart_by_gen", l), "stats_by_generation", top_height),
          stats_chart(
            tr("stats.chart_sex_nucleus", l),
            "stats_sex_by_nucleus",
            top_height
          )
        )
      ),
      stats_section(
        tr("stats.sec_generation", l),
        "layer-group",
        bslib::layout_column_wrap(
          width = 1 / 2,
          fill = FALSE,
          gap = "2rem",
          stats_chart(tr("stats.chart_by_nucleus", l), "stats_by_nucleus", nucleus_height),
          stats_chart(
            tr("stats.chart_gens_nucleus", l),
            "stats_generations_by_nucleus",
            nucleus_height
          )
        ),
        stats_chart(
          tr("stats.chart_age_nucleus", l),
          "stats_age_by_nucleus",
          paste0(max(280, 110 + 70 * n_nuclei), "px")
        )
      ),
      helpText(class = "mb-4", tr_html("stats.footnote", l))
    )
  })

  # --- Aba de parentesco ---
  observeEvent(input$kin_swap, {
    a <- input$kin_a
    b <- input$kin_b
    updateSelectizeInput(session, "kin_a", selected = b)
    updateSelectizeInput(session, "kin_b", selected = a)
  })

  output$kinship_result <- renderUI({
    fam <- csv_family()
    if (is.null(fam)) {
      return(empty_panel())
    }
    a <- input$kin_a
    b <- input$kin_b
    if (is.null(a) || !nzchar(a) || is.null(b) || !nzchar(b)) {
      return(bslib::card(
        bslib::card_body(
          class = "text-center text-muted py-4",
          tr("kin.choose_two", lang())
        )
      ))
    }
    kinship_card_ui(fam, a, b, lang())
  })

  output$stats_by_generation <- renderPlotly(plot_people_by_generation(stats(), lang()))
  output$stats_sex_by_nucleus <- renderPlotly(plot_sex_by_nucleus(stats(), lang()))
  output$stats_by_nucleus <- renderPlotly(plot_people_by_nucleus(stats(), lang()))
  output$stats_generations_by_nucleus <- renderPlotly(plot_generations_by_nucleus(stats(), lang()))
  output$stats_age_by_nucleus <- renderPlotly(plot_age_by_nucleus(stats(), lang()))
}

shinyApp(ui, server)

# Modais de entrada: welcome_modal() é o que abre com o app e o ÚNICO lugar
# onde se carrega o CSV, as fotos ou o exemplo (reaberto pelo link "Carregar
# dados" da barra superior); help_modal() explica o formato do CSV e o das
# fotos, aberto pelo botão do welcome_modal ou pelo link "Como usar". As specs
# das colunas moravam na barra lateral; saíram de lá para o cartão de busca
# ocupar o espaço (todo/features.md, item 5) e é aqui que elas passaram a viver.

# Uma linha da tabela de colunas.
help_col_row <- function(col, required, lang = "pt") {
  desc <- tr_html(paste0("help.col.", col), lang)
  tags$tr(
    tags$td(
      style = "white-space:nowrap;padding:5px 10px 5px 0;vertical-align:top;",
      tags$code(col)
    ),
    tags$td(
      style = "padding:5px 10px 5px 0;vertical-align:top;",
      if (required) {
        tags$span(
          style = paste0(
            "display:inline-block;padding:0 7px;border-radius:9px;",
            "font-size:0.68rem;color:#FFF;background:#7D3C98;"
          ),
          tr("help.required", lang)
        )
      } else {
        tags$span(
          style = paste0(
            "display:inline-block;padding:0 7px;border-radius:9px;",
            "font-size:0.68rem;color:#566573;background:#ECEFF1;"
          ),
          tr("help.optional", lang)
        )
      }
    ),
    tags$td(
      style = "padding:5px 0;vertical-align:top;color:#566573;",
      desc
    )
  )
}

help_section_title <- function(...) {
  tags$div(
    style = paste0(
      "font-weight:600;color:#1E5A3A;font-size:0.95rem;",
      "margin:18px 0 8px;"
    ),
    ...
  )
}

HELP_CSV_EXAMPLE <- paste(
  "name,sex,generation,nucleus,birth_date,short_name,death_date,mother_name,father_name,partner_name,image_file",
  "Maria Cavalcante,F,1,Fundadores,12/03/1940,Maria,,,,Fulano da Silva,maria.jpg",
  "Fulano da Silva,M,1,Fundadores,1938,Fulano,21/08/2010,,,Maria Cavalcante,fulano.jpg",
  "Ana da Silva,F,2,Ramo Ana,09/07/1965,Ana,,Maria Cavalcante,Fulano da Silva,,ana.png",
  sep = "\n"
)

# Atributos do seletor de pasta do navegador no <input type="file">, para a
# pessoa escolher a pasta inteira de fotos de uma vez. Percorre a árvore de tags
# atrás do único input de arquivo, o que funciona em qualquer versão do Shiny
# (tagQuery não tem seletor por atributo).
add_dir_attrs <- function(tag) {
  if (inherits(tag, "shiny.tag")) {
    if (identical(tag$name, "input") && identical(tag$attribs$type, "file")) {
      tag$attribs$webkitdirectory <- ""
      tag$attribs$directory <- ""
      tag$attribs$mozdirectory <- ""
    }
    tag$children <- lapply(tag$children, add_dir_attrs)
  } else if (is.list(tag)) {
    tag <- lapply(tag, add_dir_attrs)
  }
  tag
}

folder_input <- function(id, label, lang = "pt") {
  add_dir_attrs(fileInput(
    id,
    label,
    multiple = TRUE,
    buttonLabel = tr("welcome.choose_folder", lang),
    accept = c("image/png", "image/jpeg"),
    placeholder = tr("welcome.no_folder", lang),
    width = "100%"
  ))
}

# O CSV carrega assim que é escolhido, mas o modal só fecha no "Ver árvore":
# assim dá tempo de escolher as fotos também. `load_status` (no servidor) diz o
# que já foi carregado.
welcome_modal <- function(lang = "pt") {
  modalDialog(
    title = tr("app.title", lang),
    easyClose = TRUE,
    footer = tagList(
      actionLink(
        "show_help_start",
        tr("welcome.format", lang),
        icon = icon("circle-info"),
        class = "me-auto"
      ),
      tags$button(
        type = "button",
        class = "btn btn-primary",
        `data-bs-dismiss` = "modal",
        tr("welcome.view", lang)
      )
    ),
    fileInput(
      "csv_upload",
      tr("welcome.csv_label", lang),
      accept = c(".csv", "text/csv"),
      buttonLabel = tr("welcome.browse", lang),
      placeholder = tr("welcome.no_file", lang),
      width = "100%"
    ),
    folder_input("photos", tr("welcome.photos_label", lang), lang),
    tags$div(
      class = "form-text",
      style = "margin-top:-8px;margin-bottom:10px;",
      tr_html("welcome.photos_hint", lang)
    ),
    uiOutput("load_status"),
    tags$div(
      style = "display:flex;align-items:center;gap:10px;margin:14px 0 4px;color:#95A5A6;font-size:0.8rem;",
      tags$hr(style = "flex:1;margin:0;"),
      tr("welcome.or", lang),
      tags$hr(style = "flex:1;margin:0;")
    ),
    actionButton(
      "use_example",
      tr("welcome.example", lang),
      icon = icon("wand-magic-sparkles"),
      class = "btn-outline-primary w-100"
    )
  )
}

help_modal <- function(lang = "pt") {
  muted_list <- function(...) {
    tags$ul(style = "color:#566573;font-size:0.88rem;padding-left:18px;", ...)
  }
  modalDialog(
    title = tr("help.title", lang),
    size = "l",
    easyClose = TRUE,
    footer = tagList(
      actionButton("back_to_start", tr("help.back", lang)),
      modalButton(tr("modal.close", lang))
    ),

    # As entradas vêm com HTML do dicionário: tr_html() em vez de tags$strong()
    # solto, porque o htmltools separa filhos com quebra de linha e o espaço
    # resultante antes do ":" aparece no texto renderizado.
    tags$p(style = "color:#566573;", tr_html("help.intro", lang)),

    help_section_title(tr("help.sec_csv", lang)),
    tags$p(
      style = "color:#566573;font-size:0.88rem;margin-bottom:8px;",
      tr("help.csv_intro", lang)
    ),
    tags$table(
      style = "width:100%;font-size:0.85rem;border-collapse:collapse;",
      tags$tbody(
        help_col_row("name", TRUE, lang),
        help_col_row("sex", TRUE, lang),
        help_col_row("generation", FALSE, lang),
        help_col_row("nucleus", TRUE, lang),
        help_col_row("birth_date", TRUE, lang),
        help_col_row("short_name", FALSE, lang),
        help_col_row("death_date", FALSE, lang),
        help_col_row("mother_name", FALSE, lang),
        help_col_row("father_name", FALSE, lang),
        help_col_row("partner_name", FALSE, lang),
        help_col_row("image_file", FALSE, lang)
      )
    ),
    tags$p(
      style = "color:#566573;font-size:0.85rem;margin-top:12px;",
      tr_html("help.csv_notes", lang)
    ),

    help_section_title(tr("help.sec_example", lang)),
    tags$pre(
      style = paste0(
        "background:#F7F7F5;border:1px solid #E5E8EA;border-radius:6px;",
        "padding:10px;font-size:0.72rem;overflow-x:auto;margin:0;"
      ),
      HELP_CSV_EXAMPLE
    ),

    help_section_title(tr("help.sec_photos", lang)),
    muted_list(lapply(
      paste0("help.photos_", 1:5),
      function(k) tags$li(tr_html(k, lang))
    )),

    help_section_title(tr("help.sec_nav", lang)),
    tags$ul(
      style = "color:#566573;font-size:0.88rem;padding-left:18px;margin-bottom:0;",
      tags$li(tr("help.nav_1", lang)),
      tags$li(tr("help.nav_2", lang))
    )
  )
}

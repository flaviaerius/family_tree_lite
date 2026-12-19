# Cartão de resultado da aba "Parentesco": a frase nos dois sentidos, e embaixo
# o ancestral comum, o grau civil e o caminho de uma pessoa até a outra. O
# cálculo mora em R/kinship.R.

# Placeholder anônimo não tem nome para mostrar.
kin_display_name <- function(name, lang = "pt") {
  if (is_anonymous_placeholder(name)) tr("kin.no_record", lang) else name
}

join_names <- function(x, lang = "pt") {
  if (length(x) <= 1) {
    return(paste(x, collapse = ""))
  }
  paste(paste(x[-length(x)], collapse = ", "), tr("kin.and", lang), x[length(x)])
}

# `side` vem de relationship() como "mother"/"father" (ou, na versão antiga,
# "mãe"/"pai"): só aqui vira texto.
kin_side_text <- function(side, lang = "pt") {
  if (is.na(side)) {
    return("")
  }
  key <- switch(side, "mãe" = , mother = "mother", "pai" = , father = "father", NA)
  if (is.na(key)) "" else tr(paste0("kin.side.", key), lang)
}

# "Maria é tia-avó de João, por parte de pai." / "Maria is João's great-aunt,
# on the father's side." O termo vai na cor do sexo de A.
kinship_sentence <- function(family, a, b, rel, class = NULL, lang = "pt") {
  color <- SEX_COLORS[[if (kin_sex(family, a) %in% c("F", "M")) kin_sex(family, a) else "unknown"]]
  # tr_tags monta uma string só: sem isso o htmltools quebra a linha entre o
  # nome e a pontuação, e o navegador mostra "João ." com espaço.
  if (rel$kind == "none") {
    return(tags$p(class = class, tr_tags("kin.none", lang, a = tags$b(a), b = tags$b(b))))
  }
  tags$p(
    class = class,
    tr_tags(
      "kin.sentence",
      lang,
      a = tags$b(a),
      term = tags$span(style = paste0("color:", color, ";font-weight:700;"), rel$term),
      b = tags$b(b),
      side = kin_side_text(rel$side, lang)
    )
  )
}

KIN_EDGE_ICONS <- list(up = "arrow-up", down = "arrow-down", spouse = "ring")

kinship_path_ui <- function(path, lang = "pt") {
  if (is.null(path) || nrow(path) < 2) {
    return(NULL)
  }
  items <- list()
  for (i in seq_len(nrow(path))) {
    if (!is.na(path$edge[i])) {
      edge <- path$edge[i]
      items[[length(items) + 1]] <- tags$span(
        class = "text-muted",
        title = tr(paste0("kin.edge.", edge), lang),
        icon(KIN_EDGE_ICONS[[edge]])
      )
    }
    items[[length(items) + 1]] <- tags$span(
      class = "badge rounded-pill text-bg-light border fw-normal",
      style = "font-size:.9rem;",
      kin_display_name(path$name[i], lang)
    )
  }
  tags$div(class = "d-flex flex-wrap align-items-center gap-2", items)
}

kinship_card_ui <- function(family, a, b, lang = "pt") {
  if (identical(a, b)) {
    return(bslib::card(bslib::card_body(
      class = "text-center text-muted py-4",
      tr("kin.same", lang)
    )))
  }
  ab <- relationship(family, a, b)
  ba <- relationship(family, b, a)

  details <- list()
  if (length(ab$common) > 0) {
    details[[length(details) + 1]] <- tags$div(
      tags$span(class = "text-muted", tr("kin.common", lang)),
      join_names(
        unique(vapply(ab$common, kin_display_name, character(1), lang = lang)),
        lang
      )
    )
  }
  if (!is.na(ab$degree)) {
    details[[length(details) + 1]] <- tags$div(
      tags$span(class = "text-muted", tr("kin.civil", lang)),
      tr("kin.degree", lang, degree = ab$degree)
    )
  }
  if (ab$kind == "affinity") {
    details[[length(details) + 1]] <- tags$div(
      class = "text-muted",
      tr("kin.affinity", lang)
    )
  }

  bslib::card(
    bslib::card_body(
      kinship_sentence(family, a, b, ab, class = "fs-4 mb-1", lang = lang),
      if (ba$kind != "none") {
        kinship_sentence(family, b, a, ba, class = "fs-6 text-muted mb-2", lang = lang)
      },
      if (length(details) > 0) tags$div(class = "small d-grid gap-1 mb-2", details),
      if (!is.null(ab$path)) {
        tags$div(
          tags$h6(class = "mt-2 mb-2", style = "color:#566573;font-weight:600;", tr("kin.path", lang)),
          kinship_path_ui(ab$path, lang)
        )
      }
    )
  )
}

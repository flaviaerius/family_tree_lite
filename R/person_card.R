# Cartão da pessoa buscada, na barra lateral: foto, nome completo, aniversário e
# parentesco. Ocupa o espaço que antes era gasto documentando as colunas do CSV
# (que agora moram no modal "Como usar", em R/help_modal.R).
#
# O cartão inteiro é o botão que abre a árvore focada: clicar numa bola da
# árvore geral só traz o cartão, e o zoom em pais/cônjuge/filhos sai daqui.
# Por isso a chamada é um `div` e não um `actionButton` — o clique é capturado
# uma única vez, no cartão, em vez de disparar `show_tree` duas vezes (no botão
# e de novo ao borbulhar para o cartão).

# Como citar alguém que aparece só como parente. Um placeholder não tem ficha,
# então não adianta mostrar o nome interno ("placeholder_1") como se fosse gente.
person_ref_label <- function(row, lang = "pt") {
  if (is.null(row) || nrow(row) == 0) {
    return(character(0))
  }
  if (isTRUE(row$is_placeholder)) {
    if (is_anonymous_placeholder(row$name)) {
      if (identical(row$sex, "F")) {
        tr("card.not_recorded_f", lang)
      } else if (identical(row$sex, "M")) {
        tr("card.not_recorded_m", lang)
      } else {
        tr("card.not_recorded_x", lang)
      }
    } else {
      tr("card.no_row", lang, name = row$name)
    }
  } else {
    row$name
  }
}

person_card_ui <- function(family, name, lang = "pt") {
  person <- person_by_name(family, name)
  if (is.null(person)) {
    return(NULL)
  }

  real <- if ("is_placeholder" %in% names(family)) {
    family[!family$is_placeholder, , drop = FALSE]
  } else {
    family
  }
  accent <- nucleus_color_for(nucleus_color_map(real$nucleus), person$nucleus)

  avatar <- if (has_image(person$image_file)) {
    tags$img(
      src = person$image_file,
      alt = person$name,
      style = paste0(
        "width:76px;height:76px;border-radius:50%;object-fit:cover;",
        "flex:0 0 auto;border:3px solid ",
        accent,
        ";"
      )
    )
  } else {
    tags$div(
      style = paste0(
        "width:76px;height:76px;border-radius:50%;flex:0 0 auto;",
        "border:3px solid ",
        accent,
        ";background:#fff;color:",
        accent,
        ";display:flex;align-items:center;justify-content:center;",
        "font-size:30px;font-weight:600;"
      ),
      toupper(substr(person$short_name, 1, 1))
    )
  }

  born <- format_date(person$birth_date, person$birth_year, lang)
  died <- if (!is.na(person$death_year)) {
    tr("card.died", lang, date = format_date(person$death_date, person$death_year, lang))
  } else {
    NULL
  }

  rel_line <- function(label, value) {
    value <- value[!is.na(value) & nzchar(value)]
    if (length(value) == 0) {
      return(NULL)
    }
    tags$div(
      style = "font-size:0.8rem;color:#566573;margin-top:2px;",
      tags$strong(label),
      " ",
      paste(value, collapse = ", ")
    )
  }

  kids <- children_of(family, name)
  kid_names <- if (nrow(kids) > 0) {
    kids$short_name[order(kids$birth_year, kids$name, na.last = TRUE)]
  } else {
    character(0)
  }

  tags$div(
    class = "person-card",
    role = "button",
    tabindex = "0",
    title = tr("card.open_title", lang),
    onclick = "Shiny.setInputValue('show_tree', Date.now(), {priority: 'event'});",
    onkeydown = paste0(
      "if (event.key === 'Enter' || event.key === ' ') { ",
      "event.preventDefault(); ",
      "Shiny.setInputValue('show_tree', Date.now(), {priority: 'event'}); }"
    ),
    style = paste0(
      "border:1px solid #E5E8EA;border-left:4px solid ",
      accent,
      ";border-radius:6px;padding:12px;background:#FFF;margin-bottom:8px;"
    ),
    tags$div(
      style = "display:flex;gap:12px;align-items:center;",
      avatar,
      tags$div(
        style = "min-width:0;",
        tags$div(
          style = "font-weight:600;font-size:0.95rem;line-height:1.2;color:#2C3E50;",
          person$name
        ),
        if (nzchar(born)) {
          tags$div(
            style = "font-size:0.82rem;color:#566573;margin-top:3px;",
            tr("card.born", lang, date = born)
          )
        },
        if (!is.null(died)) {
          tags$div(style = "font-size:0.82rem;color:#566573;", died)
        },
        tags$div(
          style = paste0(
            "display:inline-block;margin-top:5px;padding:1px 8px;",
            "border-radius:10px;font-size:0.72rem;color:#FFF;background:",
            accent,
            ";"
          ),
          tr(
            "card.nucleus_gen",
            lang,
            nucleus = if (is.na(person$nucleus)) tr("tree.family", lang) else person$nucleus,
            gen = person$generation
          )
        )
      )
    ),
    tags$div(
      style = "margin-top:10px;",
      rel_line(tr("card.mother", lang), person_ref_label(mother_of(family, name), lang)),
      rel_line(tr("card.father", lang), person_ref_label(father_of(family, name), lang)),
      rel_line(tr("card.partner", lang), person_ref_label(partner_of(family, name), lang)),
      rel_line(tr("card.children", lang), kid_names)
    ),
    tags$div(
      class = "person-card-cta",
      style = paste0(
        "margin-top:10px;padding:5px 8px;border-radius:4px;text-align:center;",
        "font-size:0.78rem;font-weight:600;color:#FFF;background:",
        accent,
        ";"
      ),
      tr("card.cta", lang)
    )
  )
}

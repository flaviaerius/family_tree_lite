format_dates <- function(birth_year, death_year) {
  parts <- character(0)
  if (!is.na(birth_year)) {
    parts <- c(parts, paste0("* ", birth_year)) # * = nascimento
  }
  if (!is.na(death_year)) {
    parts <- c(parts, paste0("† ", death_year)) # † = falecimento
  }
  if (length(parts) == 0) {
    return("")
  }
  paste(parts, collapse = " — ")
}

format_dates_vec <- function(birth_year, death_year) {
  mapply(format_dates, birth_year, death_year, USE.NAMES = FALSE)
}

format_dates_short <- function(birth_year, death_year, lang = "pt") {
  if (is.na(birth_year) && is.na(death_year)) {
    return("")
  }
  b <- if (is.na(birth_year)) "?" else as.character(birth_year)
  d <- if (is.na(death_year)) tr("dates.present", lang) else as.character(death_year)
  paste0(b, " - ", d)
}

format_dates_short_vec <- function(birth_year, death_year, lang = "pt") {
  mapply(format_dates_short, birth_year, death_year, MoreArgs = list(lang = lang), USE.NAMES = FALSE)
}

person_label <- function(person, with_dates = TRUE, html = TRUE) {
  name <- person$name
  if (html) {
    name <- paste0("<b>", name, "</b>")
  }
  if (!with_dates) {
    return(name)
  }
  dates <- format_dates(person$birth_year, person$death_year)
  if (nchar(dates) == 0) {
    return(name)
  }
  paste0(name, "<br>", dates)
}

role_label <- function(role, sex = NA_character_, lang = "pt") {
  child_label <- if (!is.na(sex) && sex == "M") {
    tr("role.son", lang)
  } else if (!is.na(sex) && sex == "F") {
    tr("role.daughter", lang)
  } else {
    tr("role.child", lang)
  }
  switch(
    role,
    focus = "",
    partner = tr("role.partner", lang),
    mother = tr("role.mother", lang),
    father = tr("role.father", lang),
    child = child_label,
    child_former = child_label,
    partner_former = tr("role.partner_former", lang)
  )
}

# "14 de março de 1992" / "March 14, 1992" quando há data completa; cai para
# "1992" quando só o ano foi preenchido, e para "" quando não há nem um nem
# outro. Serve tanto ao nascimento quanto ao falecimento. Os meses vêm de
# MONTHS (R/i18n.R).
format_date <- function(date, year, lang = "pt") {
  if (length(date) == 1L && !is.na(date)) {
    d <- as.Date(date)
    day <- as.integer(format(d, "%d"))
    month <- MONTHS[[valid_lang(lang)]][as.integer(format(d, "%m"))]
    if (valid_lang(lang) == "pt") {
      return(paste0(day, " de ", month, " de ", format(d, "%Y")))
    }
    return(paste0(month, " ", day, ", ", format(d, "%Y")))
  }
  if (length(year) == 1L && !is.na(year)) {
    return(as.character(year))
  }
  ""
}

format_date_pt <- function(date, year) format_date(date, year, "pt")

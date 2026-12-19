# Termos de parentesco em inglês, na convenção inglesa (não tradução literal):
# great-grandmother, great-aunt, grandnephew, "second cousin once removed",
# stepmother, brother-in-law... O cálculo (quem é ancestral de quem, a que
# distância) é o mesmo de R/kinship.R; aqui só se escolhem as palavras.
#
# Sem sexo conhecido usa a palavra neutra que o inglês tem (parent, child,
# sibling, cousin, spouse); para tio/tia e sobrinho/sobrinha, que não têm forma
# neutra comum, mostra as duas ("uncle / aunt").

EN_ORDINAL_WORDS <- c(
  "first", "second", "third", "fourth", "fifth",
  "sixth", "seventh", "eighth", "ninth", "tenth"
)

en_ordinal_word <- function(n) {
  if (n >= 1 && n <= length(EN_ORDINAL_WORDS)) EN_ORDINAL_WORDS[n] else ordinal(n, "en")
}

en_pick <- function(sex, m, f, neutral) {
  if (identical(sex, "F")) f else if (identical(sex, "M")) m else neutral
}

en_known_sex <- function(sex) identical(sex, "F") || identical(sex, "M")

en_spouse_word <- function(sex) en_pick(sex, "husband", "wife", "spouse")

# `n` gerações acima: father, grandfather, great-grandfather, great-great-...
en_ancestor_word <- function(n, sex) {
  base <- en_pick(sex, "father", "mother", "parent")
  if (n == 1) base else paste0(strrep("great-", n - 2), "grand", base)
}

# `n` gerações abaixo: son, grandson, great-grandson...
en_descendant_word <- function(n, sex) {
  base <- en_pick(sex, "son", "daughter", "child")
  if (n == 1) base else paste0(strrep("great-", n - 2), "grand", base)
}

# Irmão de um ancestral `n` gerações acima: uncle, great-uncle, great-great-uncle...
en_uncle_word <- function(n, sex) {
  if (!en_known_sex(sex)) {
    return(paste(en_uncle_word(n, "M"), en_uncle_word(n, "F"), sep = " / "))
  }
  paste0(strrep("great-", n - 1), en_pick(sex, "uncle", "aunt", NA))
}

# Descendente de um irmão, `n` gerações abaixo: nephew, grandnephew,
# great-grandnephew...
en_nephew_word <- function(n, sex) {
  if (!en_known_sex(sex)) {
    return(paste(en_nephew_word(n, "M"), en_nephew_word(n, "F"), sep = " / "))
  }
  base <- en_pick(sex, "nephew", "niece", NA)
  if (n == 1) base else paste0(strrep("great-", n - 2), "grand", base)
}

en_removed <- function(k) {
  if (k == 0) {
    ""
  } else if (k == 1) {
    " once removed"
  } else if (k == 2) {
    " twice removed"
  } else {
    paste0(" ", k, " times removed")
  }
}

# O que A é de B, com A a `da` gerações do ancestral comum e B a `db`.
# Primos: o grau é o do mais próximo do ancestral (min - 1), e a diferença de
# gerações vira "removed".
kinship_term_en <- function(da, db, sex) {
  if (da == 0) {
    return(en_ancestor_word(db, sex))
  }
  if (db == 0) {
    return(en_descendant_word(da, sex))
  }
  if (da == 1 && db == 1) {
    return(en_pick(sex, "brother", "sister", "sibling"))
  }
  if (da == 1) {
    return(en_uncle_word(db - 1, sex))
  }
  if (db == 1) {
    return(en_nephew_word(da - 1, sex))
  }
  paste0(en_ordinal_word(min(da, db) - 1), " cousin", en_removed(abs(da - db)))
}

en_half_sibling <- function(sex) en_pick(sex, "half-brother", "half-sister", "half-sibling")

# "lineal, 3rd degree" / "collateral, 4th degree"
en_degree <- function(da, db) {
  paste0(if (da == 0 || db == 0) "lineal" else "collateral", ", ", ordinal(da + db, "en"), " degree")
}

# Frases por afinidade, no possessivo a partir de B ("Maria is João's
# wife's first cousin"), para caber em kin.sentence: "{a} is {b}'s {term}".
en_possessive <- function(...) {
  x <- c(...)
  n <- length(x)
  paste(c(paste0(x[-n], "'s"), x[n]), collapse = " ")
}

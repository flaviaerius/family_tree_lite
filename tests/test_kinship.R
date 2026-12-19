library(testthat)
suppressWarnings(suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
}))

for (f in list.files(file.path("..", "R"), full.names = TRUE)) source(f)

family <- load_family_csv(file.path("fixtures", "family_sample.csv"))
term <- function(a, b) relationship(family, a, b)$term

test_that("ancestrais e descendentes seguem o uso popular", {
  expect_equal(kinship_term(0, 1, "F"), "mãe")
  expect_equal(kinship_term(0, 4, "F"), "tataravó (trisavó)")
  expect_equal(kinship_term(0, 5, "F"), "tatataravó (tetravó)")
  expect_equal(kinship_term(0, 6, "M"), "tatatataravô (pentavô)")
  expect_equal(kinship_term(4, 0, "M"), "tataraneto (trineto)")
  expect_equal(kinship_term(5, 0, "F"), "tatataraneta (tetraneta)")
  expect_equal(kinship_term(1, 1, NA), "irmão / irmã")
})

test_that("linha reta no fixture, inclusive pais da raiz sem ficha", {
  expect_equal(term("Raiz Um", "Neto Um"), "bisavô")
  expect_equal(term("Neto Um", "Raiz Dois"), "bisneto")
  expect_equal(term("Bisa Ausente", "Neto Um"), "tataravó (trisavó)")
  expect_equal(term("Pai Multi", "Filho Atual"), "pai")
  expect_equal(term("Filho Atual", "Pai Multi"), "filho")
  r <- relationship(family, "Raiz Um", "Neto Um")
  expect_equal(r$degree, "em linha reta de 3º grau")
  expect_equal(r$path$name, c("Raiz Um", "Pai Multi", "Filho Atual", "Neto Um"))
})

test_that("irmãos e meios-irmãos, contando placeholder_N como mãe comum", {
  expect_equal(term("Filha Ph1", "Filho Ph1"), "irmã")
  r <- relationship(family, "Filha Ph2", "Filha Ph1")
  expect_equal(r$term, "meia-irmã")
  expect_equal(r$side, "father")
})

test_that("tios, primos e o grau popular entre gerações diferentes", {
  expect_equal(term("Mae Nomeada", "Neto Um"), "tia-avó")
  expect_equal(term("Neto Um", "Mae Nomeada"), "sobrinho-neto")
  r <- relationship(family, "Filho Nomeado", "Filha Solteiro")
  expect_equal(r$term, "primo de primeiro grau")
  expect_equal(sort(r$common), c("Raiz Dois", "Raiz Um"))
  expect_equal(r$degree, "colateral de 4º grau")
  expect_equal(term("Neto Um", "Filho Nomeado"), "sobrinho de segundo grau")
  expect_equal(term("Filho Nomeado", "Neto Um"), "tio de segundo grau")
  expect_equal(kinship_term(2, 4, "F"), "tia-avó de segundo grau")
  expect_equal(kinship_term(3, 3, "M"), "primo de segundo grau")
})

test_that("cônjuges e parentes por afinidade", {
  expect_equal(term("Esposa Atual", "Pai Multi"), "esposa")
  expect_equal(term("Pai Multi", "Esposa Atual"), "marido")
  expect_equal(term("Esposa Atual", "Filha Ph1"), "madrasta")
  expect_equal(term("Filha Ph1", "Esposa Atual"), "enteada")
  expect_equal(term("Esposa Atual", "Nora"), "sogra")
  expect_equal(term("Nora", "Esposa Atual"), "nora")
  expect_equal(term("Fulano da Silva", "Pai Multi"), "cunhado")
  expect_equal(term("Esposa Atual", "Fulano da Silva"), "concunhada")
  expect_equal(term("Nora", "Fulano da Silva"), "esposa do sobrinho da esposa")
  expect_equal(relationship(family, "Nora", "Esposa Atual")$kind, "affinity")
})

test_that("ex, filho do padrasto e gente sem ligação", {
  fam <- data.frame(
    name = c("Ana", "Bruno", "Caio", "Duda", "Edu", "Fabi", "Gil"),
    sex = c("F", "M", "M", "F", "M", "F", "M"),
    mother_name = c(NA, NA, "Ana", NA, NA, "Duda", "Duda"),
    father_name = c(NA, NA, "Bruno", NA, NA, "Edu", "Bruno"),
    partner_name = c("Edu", NA, NA, NA, "Ana", NA, NA),
    is_placeholder = FALSE,
    stringsAsFactors = FALSE
  )
  expect_equal(relationship(fam, "Ana", "Bruno")$term, "ex-companheira")
  # Caio é filho de Ana; Ana é casada com Edu, que é pai de Fabi.
  expect_equal(relationship(fam, "Caio", "Fabi")$term, "filho da madrasta")
  expect_equal(relationship(fam, "Edu", "Caio")$term, "padrasto")
  expect_equal(relationship(fam, "Ana", "Ana")$kind, "self")
  lonely <- rbind(fam, data.frame(
    name = "Zé", sex = "M", mother_name = NA, father_name = NA,
    partner_name = NA, is_placeholder = FALSE
  ))
  expect_equal(relationship(lonely, "Zé", "Ana")$kind, "none")
})

# Inglês ------------------------------------------------------------------

term_en <- function(a, b, fam = family) relationship(fam, a, b, "en")$term

test_that("EN: linha reta com great-/grand-", {
  expect_equal(kinship_term_en(0, 1, "F"), "mother")
  expect_equal(kinship_term_en(0, 2, NA), "grandparent")
  expect_equal(kinship_term_en(0, 4, "F"), "great-great-grandmother")
  expect_equal(kinship_term_en(0, 6, "M"), "great-great-great-great-grandfather")
  expect_equal(kinship_term_en(4, 0, "M"), "great-great-grandson")
  expect_equal(kinship_term_en(1, 0, NA), "child")
  expect_equal(term_en("Raiz Um", "Neto Um"), "great-grandfather")
  expect_equal(term_en("Neto Um", "Raiz Dois"), "great-grandson")
  expect_equal(term_en("Bisa Ausente", "Neto Um"), "great-great-grandmother")
  expect_equal(term_en("Pai Multi", "Filho Atual"), "father")
  expect_equal(term_en("Filho Atual", "Pai Multi"), "son")
  expect_equal(relationship(family, "Raiz Um", "Neto Um", "en")$degree, "lineal, 3rd degree")
})

test_that("EN: irmãos, meios-irmãos, tios e sobrinhos", {
  expect_equal(term_en("Filha Ph1", "Filho Ph1"), "sister")
  expect_equal(kinship_term_en(1, 1, NA), "sibling")
  r <- relationship(family, "Filha Ph2", "Filha Ph1", "en")
  expect_equal(r$term, "half-sister")
  expect_equal(r$side, "father")
  expect_equal(term_en("Mae Nomeada", "Neto Um"), "great-aunt")
  expect_equal(term_en("Neto Um", "Mae Nomeada"), "grandnephew")
  expect_equal(kinship_term_en(1, 4, "F"), "great-great-aunt")
  expect_equal(kinship_term_en(4, 1, "M"), "great-grandnephew")
  expect_equal(kinship_term_en(1, 2, NA), "uncle / aunt")
  expect_equal(kinship_term_en(2, 1, NA), "nephew / niece")
})

test_that("EN: primos com grau e 'removed'", {
  r <- relationship(family, "Filho Nomeado", "Filha Solteiro", "en")
  expect_equal(r$term, "first cousin")
  expect_equal(r$degree, "collateral, 4th degree")
  expect_equal(term_en("Neto Um", "Filho Nomeado"), "first cousin once removed")
  expect_equal(term_en("Filho Nomeado", "Neto Um"), "first cousin once removed")
  expect_equal(kinship_term_en(2, 4, "F"), "first cousin twice removed")
  expect_equal(kinship_term_en(3, 3, "M"), "second cousin")
  expect_equal(kinship_term_en(5, 3, "M"), "second cousin twice removed")
  expect_equal(kinship_term_en(6, 2, "F"), "first cousin 4 times removed")
})

test_that("EN: cônjuges, step- e in-laws", {
  expect_equal(term_en("Esposa Atual", "Pai Multi"), "wife")
  expect_equal(term_en("Pai Multi", "Esposa Atual"), "husband")
  expect_equal(term_en("Esposa Atual", "Filha Ph1"), "stepmother")
  expect_equal(term_en("Filha Ph1", "Esposa Atual"), "stepdaughter")
  expect_equal(term_en("Esposa Atual", "Nora"), "mother-in-law")
  expect_equal(term_en("Nora", "Esposa Atual"), "daughter-in-law")
  expect_equal(term_en("Fulano da Silva", "Pai Multi"), "brother-in-law")
  expect_equal(term_en("Esposa Atual", "Fulano da Silva"), "sister-in-law")
  expect_equal(term_en("Nora", "Fulano da Silva"), "wife's nephew's wife")
})

test_that("EN: ex, stepsibling e frase do cartão", {
  fam <- data.frame(
    name = c("Ana", "Bruno", "Caio", "Duda", "Edu", "Fabi", "Gil"),
    sex = c("F", "M", "M", "F", "M", "F", "M"),
    mother_name = c(NA, NA, "Ana", NA, NA, "Duda", "Duda"),
    father_name = c(NA, NA, "Bruno", NA, NA, "Edu", "Bruno"),
    partner_name = c("Edu", NA, NA, NA, "Ana", NA, NA),
    is_placeholder = FALSE,
    stringsAsFactors = FALSE
  )
  expect_equal(term_en("Ana", "Bruno", fam), "ex-partner")
  expect_equal(term_en("Caio", "Fabi", fam), "stepbrother")
  expect_equal(term_en("Edu", "Caio", fam), "stepfather")
  suppressWarnings(suppressPackageStartupMessages(library(shiny)))
  html <- as.character(kinship_card_ui(family, "Mae Nomeada", "Neto Um", "en"))
  expect_match(html, "is <b>Neto Um</b>'s", fixed = TRUE)
  expect_match(html, "great-aunt", fixed = TRUE)
  expect_false(grepl("tia-av", html))
})

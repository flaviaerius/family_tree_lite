library(testthat)
suppressWarnings(suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(htmltools)
}))

for (f in list.files(file.path("..", "R"), full.names = TRUE)) source(f)

placeholders_of <- function(s) sort(unique(regmatches(s, gregexpr("\\{[a-z_]+\\}", s))[[1]]))

test_that("inglês e português têm as mesmas chaves", {
  expect_setequal(names(I18N$en), names(I18N$pt))
  expect_false(anyDuplicated(names(I18N$en)) > 0)
  expect_false(anyDuplicated(names(I18N$pt)) > 0)
})

test_that("os dois idiomas usam os mesmos placeholders em cada chave", {
  for (key in names(I18N$en)) {
    expect_identical(
      placeholders_of(I18N$pt[[key]]),
      placeholders_of(I18N$en[[key]]),
      info = key
    )
  }
})

test_that("chaves com plural têm as duas formas", {
  keys <- names(I18N$en)
  plural <- unique(sub("\\.(one|other)$", "", keys[grepl("\\.(one|other)$", keys)]))
  for (k in plural) {
    expect_true(all(paste0(k, c(".one", ".other")) %in% keys), info = k)
  }
})

test_that("tr interpola, vetoriza e cai para o inglês", {
  expect_equal(tr("bday.spouse_of", "pt", name = "Ana"), "cônjuge de Ana")
  expect_equal(tr("bday.spouse_of", "en", name = c("Ana", "Bia")), c("spouse of Ana", "spouse of Bia"))
  expect_equal(tr("nav.tree", "xx"), "Tree")
  # Placeholder curto não pode casar com os parâmetros de tr() (`k` ~ `key`).
  expect_equal(
    tr("status.loaded_pending", "en", n = 3, k = 2),
    "3 people loaded (2 co-parents mentioned but without a row in the sheet yet)."
  )
  expect_error(tr("nao.existe", "en"), "missing key")
  # Placeholders do plotly (%{x}) não são tocados.
  expect_equal(tr("plot.hover_gen", "en"), "<b>%{x} generation</b>")
})

test_that("tr_n escolhe singular e plural", {
  expect_equal(tr_n("load.people", c(1, 2), "en"), c("1 person loaded", "2 people loaded"))
  expect_equal(tr_n("stats.nuclei", c(1, 3), "pt"), c("1 núcleo", "3 núcleos"))
})

test_that("ordinais e números seguem o idioma", {
  expect_equal(ordinal(c(1, 2, 3, 4, 11, 12, 13, 21, 112), "en"),
               c("1st", "2nd", "3rd", "4th", "11th", "12th", "13th", "21st", "112th"))
  expect_equal(ordinal(c(1, 2), "pt"), c("1ª", "2ª"))
  expect_equal(generation_label(c(2, NA), "en"), c("2nd", "?"))
  expect_equal(format_num(3.14159, 1, "en"), "3.1")
  expect_equal(format_num(3.14159, 1, "pt"), "3,1")
  expect_equal(format_pct(1, 4, lang = "en"), "25%")
})

test_that("datas completas trocam a ordem e o nome do mês", {
  expect_equal(format_date(as.Date("1992-03-14"), 1992L, "en"), "March 14, 1992")
  expect_equal(format_date(as.Date("1992-03-14"), 1992L, "pt"), "14 de março de 1992")
  expect_equal(format_date(NA, 1992L, "en"), "1992")
})

test_that("tr_tags escapa texto solto e mantém as tags", {
  out <- as.character(tr_tags("kin.none", "en", a = tags$b("A"), b = "<B>"))
  expect_equal(out, "There is no kinship recorded in the sheet between <b>A</b> and &lt;B&gt;.")
})

test_that("erros do CSV guardam a chave para traduzir depois", {
  path <- tempfile(fileext = ".csv")
  writeLines("name,sex\nAna,F", path)
  err <- tryCatch(load_family_csv(path), error = function(e) e)
  expect_s3_class(err, "i18n_error")
  expect_equal(err$key, "err.missing_cols")
  expect_equal(
    do.call(tr, c(list(err$key, "en"), err$args)),
    "Missing required columns: nucleus, birth_date"
  )
})

test_that("os textos fixos da UI existem nos dois idiomas", {
  expect_equal(i18n_static("pt")[["nav.kin"]], "Parentesco")
  expect_equal(i18n_static("en")[["nav.kin"]], "Kinship")
})

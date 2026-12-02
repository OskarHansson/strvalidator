test_that("a named GeneMarker panel can be selected literally", {
  panel <- function(name, allele) {
    paste0(
      "<Panel><PanelName>", name, "</PanelName>",
      "<Loci><Locus><MarkerTitle>TH01</MarkerTitle><DyeIndex>1</DyeIndex>",
      "<n_NucleotideRepeats>4</n_NucleotideRepeats>",
      "<LowerBoundary>95</LowerBoundary><UpperBoundary>110</UpperBoundary>",
      '<Allele Label="', allele, '" Size="100" Left_Binning="0.5" Right_Binning="0.5" Control="0"/>',
      "</Locus></Loci></Panel>"
    )
  }
  path <- tempfile(fileext = ".xml")
  writeLines(c("<Panels>", panel("Researcher's panel", "9.3"), panel("Other", "10"), "</Panels>"), path)

  selected <- suppressMessages(read_gene_marker_kit(path, "Researcher's panel"))
  expect_identical(selected$Panel, "Researcher's panel")
  expect_identical(selected$Allele, "9.3")
  all <- suppressMessages(read_gene_marker_kit(path, "All Panels"))
  expect_setequal(all$Allele, c("9.3", "10"))
  expect_error(read_gene_marker_kit(path, "Unknown"), "was not found")
})

test_that("localized strings override GUI defaults for renamed scopes and keys", {
  calculate_at_gui <- function() get_gui_scope()
  expect_identical(calculate_at_gui(), "calculate_at_gui")
  expect_identical((function() get_gui_scope())(), "default")
  translations <- get_strings(language = "es_ES", gui = calculate_at_gui())
  labels <- update_strings_with_language_file(
    list(STR_BTN_CALCULATE = "Calculate", STR_UNUSED = "Keep"), translations$value
  )
  expect_identical(labels$STR_BTN_CALCULATE, "Calcular")
  expect_identical(labels$STR_UNUSED, "Keep")
  expect_identical(
    get_strings(language = "es_ES", gui = "calculateAT_gui", key = "strBtnCalculate"),
    "Calcular"
  )
  previous <- options(strvalidator.language = "es_ES")
  welcome <- tryCatch(get_strings(gui = "strvalidator", key = "STR_TAB_WELCOME"), finally = options(previous))
  expect_identical(welcome, "Bienvenido")
})

test_that("legacy mixture calls accept positional and named reference tables", {
  peaks <- data.frame(Sample.Name = "Z_A_1", Marker = "TH01", Allele = c("9", "10"), Height = c(90, 10))
  major <- data.frame(Sample.Name = "Z", Marker = "TH01", Allele = "9")
  minor <- data.frame(Sample.Name = "A", Marker = "TH01", Allele = "10")
  positional <- suppressWarnings(calculateMixture(peaks, major, minor, TRUE, TRUE, FALSE))
  named <- suppressWarnings(calculateMixture(data = peaks, ref1 = major, ref2 = minor))
  expect_equal(positional$Mx, 0.1)
  expect_identical(positional$Mx, named$Mx)
  expect_identical(positional$Marker, named$Marker)
})

test_that("legacy concordance accepts the originally exported delimiter spelling", {
  peaks <- data.frame(Sample.Name = "A", Marker = "TH01", Allele = c("9", "10"))
  inputs <- list(peaks, peaks)
  old <- suppressWarnings(calculateConcordance(inputs, delimeter = "|"))
  current <- calculate_concordance(inputs, delimiter = "|")
  columns <- function(result) lapply(result, function(table) lapply(table, identity))
  expect_identical(columns(old), columns(current))
})

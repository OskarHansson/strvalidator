write_genemapper_pair <- function(bins_version, panels_version = bins_version) {
  bins <- tempfile(fileext = ".bins")
  panels <- tempfile(fileext = ".panels")
  writeLines(c(
    paste("Version", bins_version, sep = "\t"),
    "BinSet Name\tSynthetic bins",
    "Panel Name\tSynthetic panel",
    "Marker Name\tTH01",
    "8.3\t120.2\t0.4\t0.5\tvirtual",
    "9.3\t120.2\t0.4\t0.5\t",
    "10\t121.2\t0.5\t0.5",
    "",
    "Marker Name\tAMEL",
    "X\t100\t0.5\t0.5"
  ), bins)
  writeLines(c(
    paste("Version", panels_version, sep = "\t"),
    "Kit type:\tMICROSATELLITE",
    "Panel\tSynthetic panel\tnone",
    "TH01\tGreen\t110\t135\t9.3,10\t4\t0.10\tnone",
    "# A comment between markers",
    "AMEL\tBlue\t95\t110\tX,Y\t9\t0.00\tnone"
  ), panels)
  list(bins = bins, panels = panels)
}

for (version in c("GMID", "GMID-X")) {
  test_that(paste(version, "kit imports report physical and virtual bins and panel data"), {
    pair <- if (version == "GMID") {
      write_genemapper_pair("\tGM v3.0")
    } else {
      write_genemapper_pair("GMID-X v 1.2", "GMID-X v 1.4")
    }
    bins <- read_gene_mapper_kit(bin_files = pair$bins)
    panels <- read_gene_mapper_kit(panel_files = pair$panels)
    kit <- read_gene_mapper_kit(pair$bins, pair$panels)

    expect_equal(bins$Size.Min, c(119.8, 119.8, 120.7, 99.5))
    expect_equal(bins$Size.Max, c(120.7, 120.7, 121.7, 100.5))
    expect_equal(panels$Repeat, c(4, 9))
    expect_identical(kit$Marker, c(rep("TH01", 3), "AMEL"))
    expect_identical(kit$Allele, c("8.3", "9.3", "10", "X"))
    expect_identical(kit$Virtual, c(1L, 0L, 0L, 0L))
    expect_identical(kit$Color, c(rep("green", 3), "blue"))
    expect_equal(kit$Offset, c(81, 81, 81, NA_real_))
    expect_identical(attr(kit, "GeneMapperVersion"), version)
    expect_identical(attr(kit, "SourceFiles"), pair)
  })
}

test_that("GeneMapper kit import rejects mixed formats and mismatched markers", {
  mixed <- write_genemapper_pair("GM v3.0", "GMID-X v 1.4")
  expect_error(read_gene_mapper_kit(mixed$bins, mixed$panels), "different GeneMapper versions")

  pair <- write_genemapper_pair("GMID-X v 1.0")
  writeLines(sub("^AMEL\t", "AM\t", readLines(pair$panels)), pair$panels)
  expect_error(read_gene_mapper_kit(pair$bins, pair$panels), "marker 'AMEL'.*found 0")
})

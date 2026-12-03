for (instrument in c("ABI3500", "ABI3130")) {
  test_that(paste(instrument, "capillary balance maps injection wells and excludes non-ILS peaks"), {
    second_injection <- if (instrument == "ABI3500") "04" else "03"
    second_capillary <- if (instrument == "ABI3500") 4 else 3
    samples <- data.frame(Sample.File = c("cap1_inj1", "cap1_inj2", "cap2_inj1"),
      Sample.Name = "control", Size.Standard = "CC5_ILS_500_IDX", Instrument.Type = instrument,
      Instrument.ID = "instrument", Cap = c(1, 1, second_capillary),
      Well = c("A01", paste0("A", second_injection), "B01"), SQ = c(1, 1, 0.4))
    peaks <- data.frame(Sample.File.Name = rep(samples$Sample.File, each = 3),
      Size = c(60, 65, 66), Height = c(100, 300, 1000))

    result <- calculate_capillary(samples, peaks, sq = 0.5)
    expect_equal(result$Injection, c(1, 2, 1, 2))
    expect_identical(result$Well, c(samples$Well, paste0("B", second_injection)))
    expect_equal(result$Mean.Height, c(200, 200, NA_real_, NA_real_))
    expect_identical(result$Comment, c(NA_character_, NA_character_, "SQ < 0.5", "Missing"))
    expect_error(calculate_capillary(transform(samples, Instrument.Type = "SeqStudio"), peaks),
      "not available for instrument of type: SeqStudio")
  })
}

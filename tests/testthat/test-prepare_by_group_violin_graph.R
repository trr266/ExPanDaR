if (!exists("prepare_by_group_violin_graph", mode = "function")) {
  source(testthat::test_path("..", "..", "R", "prepare_by_group_violin_graph.R"))
}

test_that("prepare_by_group_violin_graph suppresses fill guide without guides() deprecation warning", {
  df <- data.frame(
    sector = rep(c("A", "B", "C"), each = 10),
    nioa = seq_len(30)
  )

  warnings_seen <- character()
  p <- withCallingHandlers(
    prepare_by_group_violin_graph(df, "sector", "nioa"),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_s3_class(p, "ggplot")
  expect_false(any(grepl("guides\\(\\)", warnings_seen)))

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  grob <- ggplot2::ggplotGrob(p)
  guide_grobs <- grob$grobs[grepl("^guide-box", grob$layout$name)]
  expect_true(all(vapply(guide_grobs, inherits, logical(1), "zeroGrob")))
})

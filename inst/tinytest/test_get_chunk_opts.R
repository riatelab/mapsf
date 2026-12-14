
str1 <- c("```{r}", "#| fig-width: 7", "#| fig-height: 8.512",
          "mf_map(..., extent = mtq)",
          "```")
str2 <- c("```{r}", "#| fig-width: 6", "#| fig-height: 5.193",
          "library(mapsf)",
          "mf_theme(\"base\")",
          "mf_map(..., extent = mtq, expandBB = c(0, 0.5, 0, 0))",
          "```")
expect_equal(
  capture.output(
    suppressMessages(
      mf_get_chunk_opts(x = mtq)
    )
  ),
  str1
)

expect_equal(
  capture.output(
    suppressMessages(
      mf_get_chunk_opts(
        x = mtq,
        width = 6,
        expandBB = c(0, 0.5, 0, 0),
        theme = "base",
        include_theme = TRUE,
        include_lib = TRUE
      )
    )
  ),
  str2
)


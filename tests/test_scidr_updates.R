# Run from the BHP Utilities project root with Rscript tests/test_scidr_updates.R
library(testthat)
source(file.path("R", "CheckScidRUpdates_Dec2026.R"))

ReviewText <- function(lines, ext = ".R") {
  fn_Source <- tempfile(fileext = ext)
  writeLines(lines, fn_Source)
  CheckScidRUpdates_Dec2026(fn_Source, Open = FALSE)
}

test_that("multiline calls preserve comments, spacing and source lines", {
  df_Review <- ReviewText(c(
    "Prose mentions CreatePCATable(df).",
    "```{r}",
    "#| label: Biomarkers",
    "tbl <- SciDataReportR::MakeComparisonTable(",
    "  df_All, # CompVariable",
    "  CompVariable = 'Diagnosis',",
    "  Variables = vars_Biomarkers, Covariates = 'age')",
    "```",
    "```{python}", "AnalysisDiagnostics(x)", "```",
    "```{r Survival, echo=FALSE}",
    "MakeCoxRegressionTable(df, time_var='t', ReturnModels=TRUE)",
    "```"
  ), ".qmd")
  expect_identical(df_Review$Severity, c("Deprecated", "Review results", "Deprecated"))
  expect_equal(df_Review$Line, c(4, 4, 13))
  expect_equal(df_Review$EndLine, c(7, 7, 13))
  expect_identical(df_Review$Chunk, c("Biomarkers", "Biomarkers", "Survival"))
  expect_identical(df_Review$SuggestedCode[1], paste(
    "SciDataReportR::MakeComparisonTable(", "  df_All, # CompVariable",
    "  group_var = 'Diagnosis',", "  variables = vars_Biomarkers, covariates = 'age')", sep = "\n"))
  expect_match(df_Review$Explanation[2], "HC3")
  expect_identical(df_Review$SuggestedCode[3],
                   'Survival_Analyze(method = "cox", df, time_var=\'t\', return_models=TRUE)')
  expect_true(attr(df_Review, "ReviewComplete"))
})

test_that("quoted code, comments, non-R fences and other packages are skipped", {
  df_Review <- ReviewText(c(
    "````markdown", "```{r}", "CreatePCATable(df)", "```", "````",
    "~~~{r, label='Models'}",
    "# AnalysisDiagnostics(fit)", "other::CreatePCATable(df)",
    "quote(MakeCoxRegressionTable(x))", "obj$CreatePCATable(df)",
    "print('FitFeatureRegressions(d)')", "DeriveFreesurferVolumes(df)",
    "SciDataReportR::DeriveFreesurferVolumes(df)", "~~~"
  ), ".Rmd")
  expect_equal(nrow(df_Review), 1L)
  expect_equal(df_Review$Line, 13L)
  expect_identical(df_Review$Chunk, "Models")
  expect_identical(df_Review$SuggestedCode, "DeriveFreesurferVolumes(df)")
})

test_that("one failed chunk does not hide issues in the next one", {
  df_Review <- ReviewText(c(
    "```{r}", "#| label: Broken", "x <- )", "```",
    "```{r}", "#| label: CheckModel", "AnalysisDiagnostics(fit)", "```",
    "```{r}", "#| label: Truncated", "a <- 2"
  ), ".QMD")
  expect_false(attr(df_Review, "ReviewComplete"))
  expect_equal(df_Review$Line, c(3, 7, 9))
  expect_equal(df_Review$Issue[c(1, 3)], rep("Incomplete review", 2))
  expect_identical(df_Review$SuggestedCode[2], "fit$Diagnostics")
  expect_false(attr(ReviewText("Only prose.", ".rmd"), "ReviewComplete"))
  expect_false(attr(ReviewText("a <- ("), "ReviewComplete"))
})

test_that("only unambiguous replacements have copyable code", {
  df_Review <- ReviewText(c(
    "FitFeatureRegressions(df)",
    "Dataset_PlotComparison(comparison)",
    "MakeComparisonTable(df, CompVariable = 'a', group_var = 'b', Parametric = FALSE)",
    "MCA_CreateObject(df, minThresh = threshold)", "MCA_CreateObject(df, minThresh = 75)",
    "CreateSummaryTable(df, MissingThreshold = 90)",
    "plotPCA(fit, t = 'Factor', Components = 1:2)",
    "plotPCA(fit, t = which_type)", "MCA_CreateObject(df, scale = TRUE)"
  ))
  expect_equal(df_Review$Severity[1:3], rep("Required change", 3))
  expect_match(df_Review$Explanation[1], "fdr_scope")
  expect_match(df_Review$Explanation[2], "$Plots", fixed = TRUE)
  expect_true(all(is.na(df_Review$SuggestedCode[c(1:4, 8, 9)])))
  expect_match(df_Review$SuggestedCode[5], "variance_threshold = 0.75", fixed = TRUE)
  expect_match(df_Review$SuggestedCode[6], "max_missing = 0.1", fixed = TRUE)
  expect_identical(df_Review$SuggestedCode[7], 'PCA_Plot(fit, ColorType = "factor", component_indices = 1:2)')
})

test_that("pipes, nested calls, operator tokens, tabs and UTF-8 preserve expressions", {
  df_Review <- ReviewText(c(
    "df_All %>% CreatePCATable(VarsToReduce = vars_Biomarkers, numComponents = 3)",
    "a <- 'β';\tCalcZScore(df = RevalueData(DatatoRevalue = df, VarTypes = cb))",
    "x %!in% c('a', 'b')", "GetBinaryVars(x, Revalued = FALSE)",
    "GetBinaryVars(x, Revalued = FALSE, count_missing = TRUE)"
  ), ".r")
  expect_identical(df_Review$SuggestedCode[1], "PCA_CreateObject(variables = vars_Biomarkers, n_components = 3)")
  expect_identical(df_Review$SuggestedCode[3], "ZScore_CreateObject(data = RevalueData(data = df, codebook = cb))")
  expect_equal(df_Review$Column[3], 17L)
  expect_identical(df_Review$SuggestedCode[df_Review$Line == 3], "x %notin% c('a', 'b')")
  expect_true(4L %in% df_Review$Line)
  expect_false(5L %in% df_Review$Line)
})

test_that("the report opens locally and input code is displayed without executing it", {
  fn_Source <- tempfile(fileext = ".R")
  fn_Marker <- tempfile()
  fn_Output <- tempfile(pattern = "report # ", fileext = ".html")
  writeLines(c(sprintf('file.create("%s")', fn_Marker),
               'CreatePCATable(df, VarsToReduce = "</pre><script>stop()</script>")'), fn_Source)
  before <- tools::md5sum(fn_Source)
  browser <- new.env()
  withr::local_options(list(browser = function(url) browser$url <- url))
  df_Review <- CheckScidRUpdates_Dec2026(fn_Source, OutputFile = fn_Output)
  expect_identical(tools::md5sum(fn_Source), before)
  expect_false(file.exists(fn_Marker))
  expect_match(browser$url, "^file://")
  expect_match(browser$url, "%23", fixed = TRUE)
  expect_identical(attr(df_Review, "ReportFile"), normalizePath(fn_Output, winslash = "/"))
  html <- paste(readLines(fn_Output, encoding = "UTF-8"), collapse = "\n")
  expect_match(html, "&lt;script&gt;stop()", fixed = TRUE)
  expect_false(grepl("<script>stop()", html, fixed = TRUE))
  expect_match(html, "Copy code", fixed = TRUE)
  expect_error(CheckScidRUpdates_Dec2026(fn_Source, fn_Output), "already exists")
  expect_error(CheckScidRUpdates_Dec2026(fn_Source, fn_Source), "HTML filename")
  expect_error(CheckScidRUpdates_Dec2026(rep(fn_Source, 2)), "one existing")
  expect_error(CheckScidRUpdates_Dec2026(tempdir()), "one existing")
  expect_error(CheckScidRUpdates_Dec2026(fn_Output), "one existing")
  df_Clean <- ReviewText("x <- 1")
  expect_equal(nrow(df_Clean), 0)
  expect_true(attr(df_Clean, "ReviewComplete"))
  expect_true(file.exists(attr(df_Clean, "ReportFile")))
})


test_that("positional calls and current arguments can be checked without named arguments", {
  df_Review <- ReviewText(c(
    "MakeComparisonTable(df, 'Diagnosis', vars_Biomarkers)",
    "GetBinaryVars(df)", "Biomarker_EvaluatePerformance(df, 'y', 'x')",
    "MakeComparisonTable(df, group_var = 'Group', anova_method = 'classical')"
  ))
  expect_equal(df_Review$Line, c(1, 3))
  expect_true(all(df_Review$Severity == "Review results"))
  expect_true(all(is.na(df_Review$SuggestedCode)))
})

test_that("all December migration names and argument spellings are recognized", {
  rules <- environment(CheckScidRUpdates_Dec2026)
  vars_Fns <- setdiff(names(c(rules$Deprecated, rules$Renamed, rules$Removed)), "%!in%")
  calls <- paste0("SciDataReportR::", vars_Fns, "(df)")
  arguments <- unlist(lapply(names(rules$Arguments), function(n) {
    keys <- names(rules$Arguments[[n]])
    paste0(n, "(", keys, ifelse(keys == "t", ' = "Factor")', ' = 1)'))
  }))
  df_Review <- ReviewText(c(calls, arguments))
  df_Syntax <- subset(df_Review, Severity != "Review results")
  expect_equal(df_Syntax$Line, seq_len(length(calls) + length(arguments)))
  expect_false(anyNA(df_Syntax$SuggestedCode[seq_along(arguments) + length(calls)]))
  expect_true(all(df_Syntax$Severity[df_Syntax$Function %in% names(rules$Renamed)] == "Required change"))
  expect_true(all(df_Syntax$Severity[df_Syntax$Function %in% names(rules$Deprecated)] == "Deprecated"))
})


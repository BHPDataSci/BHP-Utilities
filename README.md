# BHP Utilities

Source the loader and load the current utilities with:

```r
source(
  "https://raw.githubusercontent.com/BHPDataSci/BHP-Utilities/main/load_BHP_utilities.R"
)
LoadBHPUtilities()
```

## Check an older analysis against SciDataReportR 23.0.0

Run `CheckScidRUpdates_Dec2026()` on one `.R`, `.Rmd` or `.qmd` file.
The report opens in your browser. Select a severity or search by function,
chunk or line. Expand a finding to see the original call and, when the
replacement is clear, copy the suggested code. The check never runs or
edits your analysis.

```r
df_Review <- CheckScidRUpdates_Dec2026(
  File = here::here("BiomarkerAnalysis.qmd")
)

subset(df_Review, Severity == "Required change")
```

- **Required change** flags calls that need updating, conflicting arguments
  and sections that could not be checked.
- **Review results** points to a change that could affect the analysis.
  For example, check the ANCOVA method and confidence intervals when
  rerunning an adjusted group comparison. This is a prompt to compare
  results, even if the current code runs.
- **Deprecated** identifies older names and arguments that still work.

One call can have both a code change and a result to review. Use the line
numbers to locate it in the original document. Check
`attr(df_Review, "ReviewComplete")` before relying on an empty result.

To keep a standalone HTML copy, supply a new filename. Set `Open = FALSE`
to skip opening the browser. The report includes code excerpts, so check
for identifiers and private paths before sharing it.

```r
df_Review <- CheckScidRUpdates_Dec2026(
  File = here::here("BiomarkerAnalysis.qmd"),
  OutputFile = here::here("BiomarkerAnalysis_Review.html"),
  Open = FALSE
)
```

The rules are fixed to version 23.0.0 and work without SciDataReportR
installed. The checker reads UTF-8 scripts and fenced R chunks, including
chunks marked `eval: false`. It assumes unqualified names belong to
SciDataReportR. It skips calls qualified with another package, inline R,
dynamic calls and code in other files. Use `attr(df_Review, "ReportFile")`
to locate the report. Without `OutputFile`, the copy is temporary.

## RxMap medication workflow

Create one deduplicated medication list from unordered wide medication
columns. The original text is deliberately left unchanged for RxMap.

```r
df_RxMapInput <- CreateRxMapInput(
  data = df_Raw,
  MedicationPrefix = "other_name",
  OutputFile = "RxMap_Input.csv"
)
```

Run that CSV through RxMap outside R. After downloading the RxMap workbook,
read the mappings and inspect the automated QC and review tables.

```r
Mappings <- ReadRxMapMappings(
  RxMapFile = "automatic_mappings.xlsx"
)

SummarizeRxMapQC(Mappings)
GetRxMapReviewCases(Mappings)
```

Create row-level drug, ingredient, and ATC features. `.RxMapRowID` is the
merge key and remains unique even when `record_id` repeats across visits.

```r
RxMapResult <- ApplyRxMapMappings(
  data = df_Raw,
  Mappings = Mappings,
  KeepIDColumns = c("record_id", "redcap_event_name"),
  ReturnDetails = TRUE
)

df_RxMapFeatures <- RxMapResult$Features
SummarizeRxMapQC(RxMapResult)

df_Merged <- df_Raw %>%
  dplyr::mutate(.RxMapRowID = dplyr::row_number()) %>%
  dplyr::left_join(
    df_RxMapFeatures %>%
      dplyr::select(-dplyr::any_of(c("record_id", "redcap_event_name"))),
    by = ".RxMapRowID"
  )
```

The `DrugLevel_*` and `IngredientLevel_*` columns are binary `0/1`
indicators. `ATC1_*` through `ATC4_*` count distinct mapped ingredients by
default, and `TotalMedicationCount` counts distinct drug-level concepts.
LLM-derived mappings are included but remain explicitly identified in the QC
and review outputs.

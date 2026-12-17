#' Score COMPASS-31 questionnaire responses
#'
#' @description
#' Recalculates COMPASS-31 item, domain, and total scores from raw
#' questionnaire responses using the scoring logic developed by
#' Aparna for the Johns Hopkins COVID-BRAIN study.
#'
#' The function removes legacy REDCap calculated variables and
#' preserves the original questionnaire responses.
#'
#' @details
#' Both standard and strict scoring methods are calculated.
#'
#' Standard scoring follows the original questionnaire responses.
#'
#' Strict scoring additionally:
#' * Assigns a vasomotor score of zero when color changes are
#'   reported but neither hand nor foot is explicitly selected.
#' * Disregards reported pupillomotor symptoms when item 31
#'   explicitly indicates no history of these symptoms.
#'
#' Missing required responses remain NA. Questions intentionally
#' skipped according to questionnaire branching logic do not
#' contribute to the domain score.
#'
#' Exact weighting fractions are used without rounding.
#'
#' @param data A data frame containing raw COMPASS-31 responses.
#' @param columns Optional named character vector mapping default
#'   COMPASS variable names to alternative input column names.
#'   Unspecified mappings retain their default names.
#' @param include_item_scores Logical. Retain recalculated
#'   intermediate item scores. Defaults to FALSE.
#' @param include_flags Logical. Retain response consistency
#'   and quality control flags. Defaults to TRUE.
#' @param add_variable_labels Logical. Add descriptive labels
#'   to derived variables. Defaults to TRUE.
#' @param relocate_scores Logical. Place derived variables
#'   immediately after the last original COMPASS response.
#'   Defaults to TRUE.
#' @param legacy_columns Optional additional legacy calculated
#'   variable names to remove.
#'
#' @return The original data frame with legacy calculated scores
#'   removed and recalculated COMPASS-31 scores added.
#'
#' @references
#' Sletten DM, Suarez GA, Low PA, Mandrekar J, Singer W.
#' COMPASS 31: A refined and abbreviated Composite Autonomic
#' Symptom Score. Mayo Clinic Proceedings.
#' 2012;87(12):1196-1201.
#' doi:10.1016/j.mayocp.2012.10.013
#'
#' @examples
#' \dontrun{
#' df_Scored <- ScoreCOMPASS31(data = df_Raw)
#'
#' df_Scored <- ScoreCOMPASS31(
#'   data = df_Raw,
#'   include_item_scores = TRUE,
#'   include_flags = TRUE
#' )
#' }
#'
#' @export

ScoreCOMPASS31 <- function(
    data,
    columns = NULL,
    include_item_scores = FALSE,
    include_flags = TRUE,
    add_variable_labels = TRUE,
    relocate_scores = TRUE,
    legacy_columns = NULL
) {

  # Input validation

  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  if (anyDuplicated(names(data))) {
    stop("`data` contains duplicate column names.", call. = FALSE)
  }

  vars_COMPASSRaw <- c(
    "compass1",
    "compass2",
    "compass3",
    "compass4raw",
    "compass5",
    "compass6cat___1",
    "compass6cat___2",
    "compass7raw",
    "compass8raw",
    "compass9",
    "compass10",
    "compass11raw",
    "compass12raw",
    "compass13",
    "compass14",
    "compass15",
    "compass16",
    "compass17",
    "compass18",
    "compass19raw",
    "compass20",
    "compass21",
    "compass22",
    "compass23raw",
    "compass24",
    "compass25",
    "compass26",
    "compass27",
    "compass28",
    "compass29",
    "compass30",
    "compass31raw"
  )

  column_map <- stats::setNames(
    vars_COMPASSRaw,
    vars_COMPASSRaw
  )

  if (!is.null(columns)) {

    if (
      !is.character(columns) ||
      is.null(names(columns)) ||
      anyNA(columns) ||
      any(columns == "") ||
      anyDuplicated(names(columns))
    ) {
      stop(
        "`columns` must be a uniquely named character vector.",
        call. = FALSE
      )
    }

    unknown_columns <- setdiff(
      names(columns),
      vars_COMPASSRaw
    )

    if (length(unknown_columns) > 0L) {
      stop(
        "Unrecognized COMPASS mappings: ",
        paste(unknown_columns, collapse = ", "),
        call. = FALSE
      )
    }

    column_map[names(columns)] <- columns
  }

  if (anyDuplicated(unname(column_map))) {
    stop(
      "Multiple COMPASS items map to the same input column.",
      call. = FALSE
    )
  }

  missing_columns <- setdiff(
    unname(column_map),
    names(data)
  )

  if (length(missing_columns) > 0L) {
    stop(
      "Required COMPASS columns are missing: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }


  # Read raw responses without modifying the source data

  ReadNumeric <- function(column_name) {

    x <- data[[column_name]]

    if (is.numeric(x)) {
      return(as.numeric(x))
    }

    x_character <- trimws(as.character(x))

    x_character[
      !is.na(x_character) &
        x_character == ""
    ] <- NA_character_

    x_numeric <- suppressWarnings(
      as.numeric(x_character)
    )

    failed_conversion <-
      !is.na(x_character) &
      is.na(x_numeric)

    if (any(failed_conversion)) {

      stop(
        "Column `", column_name,
        "` contains nonnumeric responses. ",
        "Use raw response codes before scoring. Examples: ",
        paste(
          utils::head(
            unique(x_character[failed_conversion]),
            5L
          ),
          collapse = ", "
        ),
        call. = FALSE
      )
    }

    x_numeric
  }

  df_COMPASS <- as.data.frame(
    lapply(
      unname(column_map),
      ReadNumeric
    )
  )

  names(df_COMPASS) <- names(column_map)


  # Identify legacy calculated variables

  vars_LegacyItems <- c(
    "compass4",
    "compass6",
    "compass7",
    "compass8",
    "compass11",
    "compass12",
    "compass19",
    "compass23",
    "compass31"
  )

  vars_DomainScores <- c(
    "compass_orthstat",
    "compass_vasmot",
    "compass_secmot",
    "compass_gi",
    "compass_bladder",
    "compass_pupmot"
  )

  vars_StrictScores <- c(
    "compass_vasmot_strict",
    "compass_pupmot_strict",
    "compass_tot_strict"
  )

  vars_ItemScores <- paste0(
    vars_LegacyItems,
    "_rs"
  )

  vars_Scores <- c(
    vars_DomainScores,
    "compass_tot",
    vars_StrictScores
  )

  vars_Flags <- c(
    "flag_orthstat_followup_after_no",
    "flag_vasmot_yes_no_location",
    "flag_vasmot_both_locations",
    "flag_secmot_item11_contradicts_9_10",
    "flag_gi_diarrhea_followup_after_no",
    "flag_gi_constipation_followup_after_no",
    "flag_gi_yes_yes_branch",
    "flag_pupmot_item28_after_never",
    "flag_pupmot_item30_after_never",
    "flag_pupmot_no_symptoms_contradicts",
    "flag_pupmot_history_but_both_never",
    "flag_any_compass_issue",
    "flag_vasmot_missing_location",
    "flag_compass_missing_required"
  )

  vars_Remove <- unique(
    c(
      vars_LegacyItems,
      vars_ItemScores,
      vars_Scores,
      vars_StrictScores,
      vars_Flags,
      paste0(vars_DomainScores, "_recalc"),
      "compass_tot_recalc",
      "compass_vasmot_recalc_strict",
      "compass_pupmot_recalc_strict",
      "compass_tot_recalc_strict",
      "compass5_strict",
      "compass27_strict",
      "compass29_strict",
      "compass_data_available_yn",
      "compass_score_complete_yn",
      legacy_columns
    )
  )

  # Protect mapped raw response columns from removal.

  vars_Remove <- setdiff(
    vars_Remove,
    unname(column_map)
  )


  # Flag response inconsistencies
  #
  # Retain Aparna's original flags, including valid response
  # combinations relevant to the historical REDCap scoring errors.

  df_COMPASS <- dplyr::mutate(
    df_COMPASS,

    flag_orthstat_followup_after_no =
      !is.na(compass1) &
      compass1 == 0 &
      (
        !is.na(compass2) |
        !is.na(compass3) |
        !is.na(compass4raw)
      ),

    flag_vasmot_yes_no_location =
      !is.na(compass5) &
      compass5 == 1 &
      (
        is.na(compass6cat___1) |
        compass6cat___1 != 1
      ) &
      (
        is.na(compass6cat___2) |
        compass6cat___2 != 1
      ),

    flag_vasmot_both_locations =
      !is.na(compass6cat___1) &
      compass6cat___1 == 1 &
      !is.na(compass6cat___2) &
      compass6cat___2 == 1,

    flag_secmot_item11_contradicts_9_10 =
      !is.na(compass11raw) &
      compass11raw == 1 &
      (
        (!is.na(compass9) & compass9 == 1) |
        (!is.na(compass10) & compass10 == 1)
      ),

    flag_gi_diarrhea_followup_after_no =
      !is.na(compass16) &
      compass16 == 0 &
      (
        !is.na(compass17) |
        !is.na(compass18) |
        !is.na(compass19raw)
      ),

    flag_gi_constipation_followup_after_no =
      !is.na(compass20) &
      compass20 == 0 &
      (
        !is.na(compass21) |
        !is.na(compass22) |
        !is.na(compass23raw)
      ),

    flag_gi_yes_yes_branch =
      !is.na(compass16) &
      compass16 == 1 &
      !is.na(compass20) &
      compass20 == 1,

    flag_pupmot_item28_after_never =
      !is.na(compass27) &
      compass27 == 0 &
      !is.na(compass28),

    flag_pupmot_item30_after_never =
      !is.na(compass29) &
      compass29 == 0 &
      !is.na(compass30),

    flag_pupmot_no_symptoms_contradicts =
      !is.na(compass31raw) &
      compass31raw == 1 &
      (
        (!is.na(compass27) & compass27 > 0) |
        (!is.na(compass29) & compass29 > 0)
      ),

    flag_pupmot_history_but_both_never =
      !is.na(compass31raw) &
      compass31raw >= 2 &
      !is.na(compass27) &
      compass27 == 0 &
      !is.na(compass29) &
      compass29 == 0,

    # Distinguish missing checkbox responses from explicit
    # responses indicating neither location was selected.

    flag_vasmot_missing_location =
      !is.na(compass5) &
      compass5 == 1 &
      (
        is.na(compass6cat___1) |
        is.na(compass6cat___2)
      ),

    flag_any_compass_issue =
      flag_orthstat_followup_after_no |
      flag_vasmot_yes_no_location |
      flag_vasmot_both_locations |
      flag_secmot_item11_contradicts_9_10 |
      flag_gi_diarrhea_followup_after_no |
      flag_gi_constipation_followup_after_no |
      flag_gi_yes_yes_branch |
      flag_pupmot_item28_after_never |
      flag_pupmot_item30_after_never |
      flag_pupmot_no_symptoms_contradicts |
      flag_pupmot_history_but_both_never |
      flag_vasmot_missing_location
  )


  # Rescore items from raw questionnaire responses

  df_COMPASS <- dplyr::mutate(
    df_COMPASS,

    compass4_rs = dplyr::case_when(
      compass4raw == 1 ~ 3,
      compass4raw == 2 ~ 2,
      compass4raw == 3 ~ 1,
      compass4raw %in% 4:6 ~ 0,
      TRUE ~ NA_real_
    ),

    # Missing checkbox values are not assumed to be zero.

    compass6_rs = dplyr::case_when(
      compass5 == 0 ~ NA_real_,
      compass5 == 1 &
        compass6cat___1 %in% 0:1 &
        compass6cat___2 %in% 0:1 ~
        compass6cat___1 + compass6cat___2,
      TRUE ~ NA_real_
    ),

    compass7_rs = dplyr::case_when(
      compass7raw == 1 ~ 3,
      compass7raw == 2 ~ 2,
      compass7raw == 3 ~ 1,
      compass7raw %in% 4:6 ~ 0,
      TRUE ~ NA_real_
    ),

    compass8_rs = dplyr::case_when(
      compass8raw == 1 ~ 1,
      compass8raw %in% 2:3 ~ 0,
      compass8raw == 4 ~ 1,
      compass8raw == 5 ~ 2,
      TRUE ~ NA_real_
    ),

    compass11_rs = dplyr::case_when(
      compass11raw == 1 ~ 0,
      compass11raw == 2 ~ 3,
      compass11raw == 3 ~ 2,
      compass11raw == 4 ~ 1,
      compass11raw %in% 5:7 ~ 0,
      TRUE ~ NA_real_
    ),

    compass12_rs = dplyr::case_when(
      compass12raw == 1 ~ 2,
      compass12raw == 2 ~ 1,
      compass12raw %in% 3:5 ~ 0,
      TRUE ~ NA_real_
    ),

    compass19_rs = dplyr::case_when(
      compass19raw == 1 ~ 3,
      compass19raw == 2 ~ 2,
      compass19raw == 3 ~ 1,
      compass19raw %in% 4:6 ~ 0,
      TRUE ~ NA_real_
    ),

    compass23_rs = dplyr::case_when(
      compass23raw == 1 ~ 3,
      compass23raw == 2 ~ 2,
      compass23raw == 3 ~ 1,
      compass23raw %in% 4:6 ~ 0,
      TRUE ~ NA_real_
    ),

    compass31_rs = dplyr::case_when(
      compass31raw == 1 ~ 0,
      compass31raw == 2 ~ 3,
      compass31raw == 3 ~ 2,
      compass31raw == 4 ~ 1,
      compass31raw %in% 5:7 ~ 0,
      TRUE ~ NA_real_
    )
  )


  # Calculate weighted domain scores
  #
  # Use exact weighting fractions to avoid rounding errors.
  # Required missing responses propagate to the domain score.

  df_COMPASS <- dplyr::mutate(
    df_COMPASS,

    # Orthostatic intolerance

    compass_orthstat = dplyr::case_when(
      compass1 == 0 ~ 0,

      compass1 >= 1 ~
        (
          compass1 +
          compass2 +
          compass3 +
          compass4_rs
        ) * (40 / 10),

      TRUE ~ NA_real_
    ),


    # Vasomotor: standard scoring

    compass_vasmot = dplyr::case_when(
      compass5 == 0 ~ 0,

      compass5 == 1 ~
        (
          compass5 +
          compass6_rs +
          compass7_rs
        ) * (5 / 6),

      TRUE ~ NA_real_
    ),


    # Vasomotor: strict scoring
    #
    # Only override item 5 when both locations are explicitly
    # unselected. Missing checkbox responses remain missing.

    compass5_strict = dplyr::case_when(
      compass5 == 1 &
        compass6cat___1 == 0 &
        compass6cat___2 == 0 ~ 0,

      TRUE ~ compass5
    ),

    compass_vasmot_strict = dplyr::case_when(
      compass5_strict == 0 ~ 0,

      compass5_strict == 1 ~
        (
          compass5_strict +
          compass6_rs +
          compass7_rs
        ) * (5 / 6),

      TRUE ~ NA_real_
    ),


    # Secretomotor

    compass_secmot =
      (
        compass8_rs +
        compass9 +
        compass10 +
        compass11_rs
      ) * (15 / 7),


    # Gastrointestinal
    #
    # Explicitly retain all four diarrhea and constipation
    # branching combinations.

    compass_gi = dplyr::case_when(

      compass16 == 0 &
        compass20 == 0 ~
        (
          compass12_rs +
          compass13 +
          compass14 +
          compass15 +
          compass16 +
          compass20
        ) * (25 / 28),

      compass16 == 1 &
        compass20 == 0 ~
        (
          compass12_rs +
          compass13 +
          compass14 +
          compass15 +
          compass16 +
          compass17 +
          compass18 +
          compass19_rs +
          compass20
        ) * (25 / 28),

      compass16 == 0 &
        compass20 == 1 ~
        (
          compass12_rs +
          compass13 +
          compass14 +
          compass15 +
          compass16 +
          compass20 +
          compass21 +
          compass22 +
          compass23_rs
        ) * (25 / 28),

      compass16 == 1 &
        compass20 == 1 ~
        (
          compass12_rs +
          compass13 +
          compass14 +
          compass15 +
          compass16 +
          compass17 +
          compass18 +
          compass19_rs +
          compass20 +
          compass21 +
          compass22 +
          compass23_rs
        ) * (25 / 28),

      TRUE ~ NA_real_
    ),


    # Bladder

    compass_bladder =
      (
        compass24 +
        compass25 +
        compass26
      ) * (10 / 9),


    # Pupillomotor: standard scoring

    compass_pupmot = dplyr::case_when(

      compass27 == 0 &
        compass29 == 0 ~
        (
          compass27 +
          compass29 +
          compass31_rs
        ) * (5 / 15),

      compass27 >= 1 &
        compass29 == 0 ~
        (
          compass27 +
          compass28 +
          compass29 +
          compass31_rs
        ) * (5 / 15),

      compass27 == 0 &
        compass29 >= 1 ~
        (
          compass27 +
          compass29 +
          compass30 +
          compass31_rs
        ) * (5 / 15),

      compass27 >= 1 &
        compass29 >= 1 ~
        (
          compass27 +
          compass28 +
          compass29 +
          compass30 +
          compass31_rs
        ) * (5 / 15),

      TRUE ~ NA_real_
    ),


    # Pupillomotor: strict scoring
    #
    # Retain Aparna's contradiction-resolution logic without
    # converting genuinely missing screening responses to zero.

    compass27_strict = dplyr::case_when(
      flag_pupmot_no_symptoms_contradicts &
        !is.na(compass27) ~ 0,

      TRUE ~ compass27
    ),

    compass29_strict = dplyr::case_when(
      flag_pupmot_no_symptoms_contradicts &
        !is.na(compass29) ~ 0,

      TRUE ~ compass29
    ),

    compass_pupmot_strict = dplyr::case_when(

      compass27_strict == 0 &
        compass29_strict == 0 ~
        (
          compass27_strict +
          compass29_strict +
          compass31_rs
        ) * (5 / 15),

      compass27_strict >= 1 &
        compass29_strict == 0 ~
        (
          compass27_strict +
          compass28 +
          compass29_strict +
          compass31_rs
        ) * (5 / 15),

      compass27_strict == 0 &
        compass29_strict >= 1 ~
        (
          compass27_strict +
          compass29_strict +
          compass30 +
          compass31_rs
        ) * (5 / 15),

      compass27_strict >= 1 &
        compass29_strict >= 1 ~
        (
          compass27_strict +
          compass28 +
          compass29_strict +
          compass30 +
          compass31_rs
        ) * (5 / 15),

      TRUE ~ NA_real_
    ),


    # Total scores
    #
    # Do not use na.rm = TRUE because an incomplete questionnaire
    # should not produce an artificially low total score.

    compass_tot =
      compass_orthstat +
      compass_vasmot +
      compass_secmot +
      compass_gi +
      compass_bladder +
      compass_pupmot,

    compass_tot_strict =
      compass_orthstat +
      compass_vasmot_strict +
      compass_secmot +
      compass_gi +
      compass_bladder +
      compass_pupmot_strict
  )


  # Data availability and scoring completeness
  #
  # Exclude checkbox columns when determining availability
  # because REDCap may export unchecked boxes as zero even
  # when the questionnaire was not administered.

  vars_Availability <- setdiff(
    vars_COMPASSRaw,
    c(
      "compass6cat___1",
      "compass6cat___2"
    )
  )

  df_COMPASS$compass_data_available_yn <-
    as.integer(
      rowSums(
        !is.na(df_COMPASS[vars_Availability])
      ) > 0
    )

  df_COMPASS$compass_score_complete_yn <-
    dplyr::case_when(
      df_COMPASS$compass_data_available_yn == 0 ~
        NA_integer_,

      !is.na(df_COMPASS$compass_tot) ~ 1L,

      TRUE ~ 0L
    )

  df_COMPASS$flag_compass_missing_required <-
    df_COMPASS$compass_data_available_yn == 1 &
    is.na(df_COMPASS$compass_tot)

  df_COMPASS$flag_any_compass_issue <-
    df_COMPASS$flag_any_compass_issue |
    df_COMPASS$flag_compass_missing_required


  # Validate weighted score ranges

  score_maximums <- c(
    compass_orthstat = 40,
    compass_vasmot = 5,
    compass_secmot = 15,
    compass_gi = 25,
    compass_bladder = 10,
    compass_pupmot = 5,
    compass_tot = 100,
    compass_vasmot_strict = 5,
    compass_pupmot_strict = 5,
    compass_tot_strict = 100
  )

  tolerance <- 1e-8

  for (variable_name in names(score_maximums)) {

    x <- df_COMPASS[[variable_name]]

    invalid_score <-
      !is.na(x) &
      (
        x < -tolerance |
        x > score_maximums[[variable_name]] + tolerance
      )

    if (any(invalid_score)) {

      warning(
        variable_name,
        " contains ",
        sum(invalid_score),
        " scores outside its expected range of 0 to ",
        score_maximums[[variable_name]],
        ". Check raw response coding.",
        call. = FALSE
      )
    }
  }


  # Select derived variables for output

  vars_Output <- c(
    vars_Scores,
    "compass_data_available_yn",
    "compass_score_complete_yn"
  )

  if (include_item_scores) {

    vars_Output <- c(
      vars_ItemScores,
      vars_Output
    )
  }

  if (include_flags) {

    vars_Output <- c(
      vars_Output,
      vars_Flags
    )
  }

  # Prevent derived variables from overwriting mapped raw inputs.

  overlapping_columns <- intersect(
    vars_Output,
    unname(column_map)
  )

  if (length(overlapping_columns) > 0L) {

    stop(
      "Derived scores overlap with mapped raw columns: ",
      paste(overlapping_columns, collapse = ", "),
      call. = FALSE
    )
  }


  # Add variable labels

  if (add_variable_labels) {

    labels <- c(
      compass_orthstat =
        "COMPASS-31 orthostatic intolerance score (0-40)",

      compass_vasmot =
        "COMPASS-31 vasomotor score (0-5)",

      compass_secmot =
        "COMPASS-31 secretomotor score (0-15)",

      compass_gi =
        "COMPASS-31 gastrointestinal score (0-25)",

      compass_bladder =
        "COMPASS-31 bladder score (0-10)",

      compass_pupmot =
        "COMPASS-31 pupillomotor score (0-5)",

      compass_tot =
        "COMPASS-31 total score (0-100)",

      compass_vasmot_strict =
        "COMPASS-31 strict vasomotor score (0-5)",

      compass_pupmot_strict =
        "COMPASS-31 strict pupillomotor score (0-5)",

      compass_tot_strict =
        "COMPASS-31 strict total score (0-100)",

      compass_data_available_yn =
        "COMPASS-31 questionnaire responses available",

      compass_score_complete_yn =
        "COMPASS-31 standard total score calculable",

      flag_orthstat_followup_after_no =
        "COMPASS orthostatic follow-up after negative screening",

      flag_vasmot_yes_no_location =
        "COMPASS color changes without selected location",

      flag_vasmot_both_locations =
        "COMPASS color changes in both hands and feet",

      flag_secmot_item11_contradicts_9_10 =
        "COMPASS contradictory secretomotor responses",

      flag_gi_diarrhea_followup_after_no =
        "COMPASS diarrhea follow-up after negative screening",

      flag_gi_constipation_followup_after_no =
        "COMPASS constipation follow-up after negative screening",

      flag_gi_yes_yes_branch =
        "COMPASS both diarrhea and constipation reported",

      flag_pupmot_item28_after_never =
        "COMPASS light sensitivity severity after never response",

      flag_pupmot_item30_after_never =
        "COMPASS focusing severity after never response",

      flag_pupmot_no_symptoms_contradicts =
        "COMPASS contradictory pupillomotor symptom responses",

      flag_pupmot_history_but_both_never =
        "COMPASS pupillomotor symptom history despite never responses",

      flag_vasmot_missing_location =
        "COMPASS missing vasomotor location response",

      flag_compass_missing_required =
        "COMPASS required scoring responses missing",

      flag_any_compass_issue =
        "COMPASS any scoring or response QC flag"
    )

    for (variable_name in vars_ItemScores) {

      item_number <- gsub(
        "[^0-9]",
        "",
        variable_name
      )

      labels[variable_name] <- paste(
        "COMPASS-31 recalculated item",
        item_number,
        "score"
      )
    }

    for (variable_name in intersect(
      names(labels),
      vars_Output
    )) {

      attr(
        df_COMPASS[[variable_name]],
        "label"
      ) <- unname(labels[[variable_name]])
    }
  }


  # Remove legacy calculated variables and append new scores

  df_Output <- dplyr::select(
    data,
    -dplyr::any_of(vars_Remove)
  )

  df_Output <- dplyr::bind_cols(
    df_Output,
    df_COMPASS[vars_Output]
  )


  # Keep the COMPASS questionnaire and derived scores together
  # without changing the relative order of other variables.

  if (relocate_scores) {

    raw_column_positions <- match(
      unname(column_map),
      names(df_Output)
    )

    last_raw_column <- names(df_Output)[
      max(raw_column_positions)
    ]

    df_Output <- dplyr::relocate(
      df_Output,
      dplyr::all_of(vars_Output),
      .after = dplyr::all_of(last_raw_column)
    )
  }


  # Confirm that scoring did not alter the source rows
  # or original questionnaire responses.

  if (nrow(df_Output) != nrow(data)) {

    stop(
      "COMPASS scoring changed the number of rows.",
      call. = FALSE
    )
  }

  for (variable_name in unname(column_map)) {

    if (!identical(
      df_Output[[variable_name]],
      data[[variable_name]]
    )) {

      stop(
        "Raw COMPASS response was modified: ",
        variable_name,
        call. = FALSE
      )
    }
  }

  df_Output
}
#' @name statements_to_truefalse
#' @title Transform statements into a set of true-false
#' @author Nicolas Mangin
#' @description Function replacing transforming statements into a set of true-false
#' @param exercise Tibble. Exercise table in the main language.
#' @return Tibble. Translated exercise.
#' @importFrom dplyr mutate
#' @importFrom dplyr arrange
#' @importFrom dplyr case_when
#' @importFrom dplyr bind_rows
#' @importFrom dplyr select
#' @importFrom tibble rowid_to_column
#' @export


statements_to_truefalse <- function(exercise){

  category <- NULL
  letter <- NULL
  number <- NULL
  proposition <- NULL
  
  base <- exercise |>
    dplyr::mutate(
      interrogation = proposition,
      proposition = dplyr::case_when(
        value == 1 ~ "True.",
        TRUE ~ "False."
      ),
      value = 1,
      correct = 1
    )

  complement <- base |>
    dplyr::mutate(
      proposition = dplyr::case_when(proposition == "True." ~ "False", TRUE ~ "True."),
      value = 0,
      correct = 0
    )

  dplyr::bind_rows(base, complement) |>
    dplyr::arrange(letter, dplyr::desc(proposition)) |>
    dplyr::select(-number) |>
    tibble::rowid_to_column("number") |>
    dplyr::mutate(
      category = base::toupper(letter),
      letter = base::letters[number]
    ) |>
    dplyr::select(base::names(exercise), category)

}

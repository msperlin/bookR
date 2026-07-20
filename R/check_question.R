#' Checks a question
#'
#' @param f_in filename
#'
#' @return nothing
#' @export
#'
#' @examples
#' "aa"
check_question <- function(f_in) {

  options(repos = "https://cloud.r-project.org/")

  cli::cli_alert_info("Checking {basename(f_in)}")
  l_exams <- exams::xexams(f_in)$exam1$exercise1

  q_info <- parse_question_info(l_exams$metainfo$name)

  q_map <- dplyr::tibble(
    type_q = c("2choice", '5choice'),
    possible_answers = list(c("C", "E"), letters[1:5])
  )

  if (!q_info$type_q %in% q_map$type_q) {
    cli::cli_abort("{q_info$type_q} not part of [{q_map$type_q}]")
  }

  this_q <- q_map |>
    dplyr::filter(type_q == q_info$type_q)

  possible_solution <- this_q$possible_answers[[1]]

  if (!q_info$correct_choice %in% possible_solution) {
    cli::cli_abort("{q_info$type_q} solution does not match [{possible_solution}]")
  }

  n_possible <- length(possible_solution)
  if (length(l_exams$metainfo$solution) != n_possible) {
    cli::cli_abort("length of solution at {q_info$type_q} question does not match {n_possible}")
  }

  if (length(l_exams$metainfo$solution) %in% possible_solution) {
    cli::cli_abort("length of solution at {q_info$type_q} question does not match [{possible_solution}]")
  }

  this_solution <- possible_solution[l_exams$metainfo$solution]
  if (this_solution != q_info$correct_choice) {
    cli::cli_abort("solutions dont match: {this_solution} != {q_info$correct_choice}")
  }

  # check for TODO
  all_txt <- collapse_txt(readr::read_lines(f_in))

  flag <- all_txt |>
    stringr::str_detect("TODO:")

  if (flag) {
    cli::cli_warn("Found TODO: at {basename(f_in)}")
  }


  cli::cli_alert_success("\t all checks passed")

  return(TRUE)
}


#' Returns local dir of pkg
#'
#' @param sub_dir the sub dir to return path
#'
#' @return a path
#' @export
#'
#' @examples
#' get_pkg_dir("")
get_pkg_dir <- function(sub_dir) {
  my_dir <- fs::path(
    system.file("extdata", package = "qrcp"),
    sub_dir)

  if (!fs::dir_exists(my_dir)) {
    cli::cli_abort("Cant find dir {my_dir}")
  }

  return(my_dir)
}

#' Check if link exists
#'
#' @noRd
check_link <- function(link_in) {

  #cli::cli_alert_info("Checking {link_in}")

  out_get <- list()

  try({
    out_get <- httr::GET(link_in)
  })

  status_code <- out_get$status_code

  flag <- status_code == 200

  return(invisible(flag))
}

populate_q <- function(par_name, q_dir) {
  f_q <- fs::dir_ls(q_dir, glob = "*.Rmd")

  out <- tibble::tibble(par_name,
                        q_dir,
                        f_q)

  return(out)
}

get_question_template <- function() {
  f_template <- fs::path(
    get_pkg_dir('templates'),
    "question_template.txt"
  )

  return(f_template)
}

get_block_template <- function() {
  f_block <- fs::path(
    get_pkg_dir("html-resources"),
    "my_block.qmd"
  )
  return(f_block)
}

get_book_content_path <- function() {
  f_block <- get_pkg_dir("book-content")
  return(f_block)
}

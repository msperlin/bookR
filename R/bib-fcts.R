#' Builds main bib file
#'
#' @param f_required_pkgs path of required pkgs of book
#' @param f_main_bib path of main bib file
#' @param f_others_bib path of others bib to include
#'
#' @return nothing
#' @export
#'
#' @examples
#' ""
build_bib <- function(f_required_pkgs, f_main_bib, f_others_bib) {

  used_pkgs <- readr::read_lines(f_required_pkgs )

  # install req pkgs
  temp <- lapply(used_pkgs, function(pkg) {
    if (base::system.file(package = pkg) == '') utils::install.packages(pkg)
  })

  # write bib files (my own)
  text_bib <- paste0(readr::read_lines(f_others_bib),
                     collapse = "\n")

  readr::write_lines(text_bib,
                     f_main_bib,
                     append = FALSE)

  # write bib files for pkgs
  temp_bib <- fs::file_temp(ext = '.bib')
  suppressWarnings({
    knitr::write_bib(
      x = used_pkgs,
      #prefix = 'R-',
      file = temp_bib)
  })

  text_bib <- paste0(readr::read_lines(temp_bib),
                     collapse = "\n")

  readr::write_lines(text_bib,
                     f_main_bib,
                     append = TRUE)

  return(invisible(TRUE))
}


#' returns path of citations dir
#'
#' @return a path
#' @export
#'
#' @examples
#' get_path_citation_dir()
get_path_citation_dir <- function() {

  my_path <- Sys.getenv("quarto-citation-folder")

  if (my_path == "") {
    #cli::cli_warn("cant find citation folder. Creating it.")
    my_path <- set_path_citation_dir()
  }

  return(my_path)
}

#' returns path of citations dir
#'
#' @return a path
#'
#' @export
#' @examples
#' get_path_citation_dir()
set_path_citation_dir <- function() {

  temp_folder <- fs::file_temp("cit-folder")
  Sys.setenv("quarto-citation-folder" = temp_folder)

  return(invisible(temp_folder))
}

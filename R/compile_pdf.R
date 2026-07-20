#' compiles book to pdf
#'
#' @param full_book_dir path of book content
#' @param dir_output path of output
#' @param dir_compile where to compile book
#' @param book_format format ('pdf' or 'epub')
#'
#' @return nothing
#' @export
#'
#' @examples
#' 'aa'
compile_quarto_pdf_epub3 <- function(
    full_book_dir,
    dir_output = 'pdf-ebook',
    dir_compile = fs::file_temp('compile-book-site--'),
    book_format = 'pdf') {

  #full_book_dir <- get_book_content_path()
  #df_pars <- get_blueprint(full_book_dir)

  cli::cli_h1("Compiling book for {book_format}")

  cli::cli_alert('\tcopying files')

  fs::dir_create(dir_compile, recurse = TRUE)
  fs::dir_create(dir_output, recurse = TRUE)

  fs::dir_copy(
    path = full_book_dir,
    new_path = dir_compile,
    overwrite = TRUE
  )

  #populate_book(full_book_dir,
   #             df_pars,
    #            dir_compile)

  book_previous_compiled <- fs::path(dir_compile, '_book')
  if (fs::dir_exists(book_previous_compiled)) {
    fs::dir_delete(book_previous_compiled)
  }

  if (book_format == 'pdf'){
    output_format <- 'bookdown::pdf_book'
  } else if (book_format == 'epub') {
    output_format <- 'bookdown::epub_book'
  } else {
    cli::cli_abort("book_format should be: pdf | epub")
  }

  # render site
  quarto::quarto_render(dir_compile,
                        as_job = FALSE,
                        output_format = book_format)

  # copy files
  book_compiled_dir <- fs::path(dir_compile,'_book')

  if (book_format == 'pdf'){

    my_regexp <- '*.pdf'

  } else if (book_format == 'epub') {

    my_regexp <- '*.epub$'

  }

  my_files <- fs::dir_ls(book_compiled_dir,
                         regexp = my_regexp)

  fs::file_copy(my_files, dir_output, overwrite = TRUE)

  cli::cli_alert_success("Book compiled for {book_format}")
  cli::cli_h3("Available files:")
  cli::cli_alert_info("{fs::dir_ls(dir_output)}")
  return(invisible(TRUE))

}

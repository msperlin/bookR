#' compiles quarto book to html
#'
#' @inheritParams compile_quarto_pdf_epub3
#' @param files_to_redact which files to redact?
#' @param output_format which type of output to compile (html or all)
#' @param edition_str text for edition (e.g. ed01)
#'
#' @return nothing
#' @export
#'
#' @examples
#' " "
compile_quarto_html <- function(full_book_dir,
                                dir_output = 'OUTPUT-html',
                                dir_compile = fs::file_temp('book-ONLINE'),
                                files_to_redact = NULL,
                                output_format = 'html',
                                edition_str) {

  #full_book_dir <- get_book_content_path()

  cli::cli_alert_info('creating dirs')
  fs::dir_create(dir_compile, recurse = TRUE)

  if (fs::dir_exists(dir_output)) fs::dir_delete(dir_output)
  fs::dir_create(dir_output, recurse = TRUE)

  fs::dir_copy(
    path = full_book_dir,
    new_path = dir_compile,
    overwrite = TRUE
  )

  #df_pars <- get_blueprint(full_book_dir)

  # keep only 10 first exercises
  # n_to_keep <- 10
  # all_q <- fs::dir_ls(fs::path(dir_compile, 'questions'),
  #                     recurse = TRUE,
  #                     glob = "*.Rmd")
  #
  # f_to_keep <- all_q[1:10]
  # fs::file_delete(all_q[!all_q %in% f_to_keep])

  #populate_book(full_book_dir, df_pars, dir_compile)


  if (!is.null(files_to_redact)) {
    redact_chapters(full_book_dir,
                    files_to_redact,
                    edition_str,
                    dir_compile)
  }

  book_previous_compiled <- fs::path(dir_compile, '_book')
  if (fs::dir_exists(book_previous_compiled)) {
    fs::dir_delete(book_previous_compiled)
  }

  # render site to html
  quarto::quarto_render(input = dir_compile,
                        output_format = output_format,
                        as_job = FALSE)

  # copy files
  book_compiled_dir <- fs::path(dir_compile,'_book')

  fs::dir_copy(book_compiled_dir, dir_output, overwrite = TRUE)

  cli::cli_alert_success("Book compiled for HTML")
  cli::cli_h3("Available files at {dir_output}:")
  cli::cli_alert_info("{fs::dir_ls(dir_output)}")

  return(invisible(TRUE))

}

redact_chapters <- function(full_book_dir,
                            files_to_redact,
                            edition_str,
                            dir_compile) {

  temp_dir <- file.path(tempdir(), 'book-online-extras')

  book_previous_compiled <- fs::path(dir_compile, '_book')

  if (fs::dir_exists(book_previous_compiled)) {
    fs::dir_delete(book_previous_compiled)
  }

  all_qmd_files <- fs::dir_ls(full_book_dir,
                              type = 'file',
                              glob = '*.qmd')

  if (any(!files_to_redact %in% basename(all_qmd_files))) {
    cli::cli_abort("cant file files to redact..")
  }

  chapters_to_fix <- files_to_redact

  all_files <- fs::dir_ls(dir_compile)

  idx <- basename(all_files) %in% basename(chapters_to_fix)
  to_delete <- all_files[idx]
  fs::file_delete(to_delete)

  cli::cli_alert_info("fixing files {basename(chapters_to_fix)}")

  purrr::walk(chapters_to_fix,
              cut_qmd_content,
              temp_dir = temp_dir)

  fs::file_copy(path = fs::dir_ls(temp_dir),
                new_path = dir_compile,
                overwrite = TRUE)

  # fix quarto.yml
  quarto_file <- file.path(dir_compile, '_quarto.yml')
  quarto_text <- readr::read_lines(quarto_file)

  # fix subtitle
  idx <- which(stringr::str_detect(quarto_text, "  subtitle:"))
  quarto_text[idx] <- "  subtitle: \"Soluções e comentários (Versão ONLINE)\""

  # fix date
  idx <- which(stringr::str_detect(quarto_text, "  date:"))
  quarto_text[idx] <- stringr::str_glue("  date: \"{Sys.Date()}\"" )

  # fix output file
  idx <- which(stringr::str_detect(quarto_text, "  output-file:"))
  quarto_text[idx] <- stringr::str_glue("  output-file: \"QRCP_{edition_str}_ONLINE\"")

  cat(paste0(quarto_text, collapse = '\n'),
      file = quarto_file)

  # remove old epub and pdf
  compiler_dir <- fs::path(dir_compile, '_book')

  if (fs::dir_exists(compiler_dir)) fs::dir_delete(compiler_dir)

  cli::cli_alert_success("Done with redacting!")

  return(invisible(dir_compile))
}

cut_qmd_content <- function(f_in, temp_dir){

  f_out <- file.path(temp_dir,
                     basename(f_in))

  fs::dir_create(dirname(f_out), recurse = TRUE)

  f_to_read <- fs::path(
    full_book_dir,
    f_in
  )
  str_in <- readr::read_lines(f_to_read,
                              locale = readr::locale(encoding = 'UTF-8'))

  my_box <- paste0(
    readr::read_lines(get_block_template()),
    collapse = '\n'
  )

  str_out <- paste0(str_in[1], '\n\n', my_box, '\n\n')

  is_code <- FALSE
  for (i_line in seq(1, length(str_in))) {

    my_line <- str_in[i_line]

    if ((stringr::str_sub(my_line, 1, 2) == "#") & (!stringr::str_detect(my_line, '## Exercícios')) ) {
      cli::cli_alert_info('{basename(f_in)} - #{i_line}: Found Title!')

      str_out <- paste0(str_out,
                        my_line, '\n\n',
                        my_box,
                        '\n\n')

    } else if ( (stringr::str_sub(my_line, 1, 4) == "```{") ) {
      #message(str_glue('line {i_line}: Found code'))

      if (is_code) {
        is_code <- FALSE
      } else {
        is_code <- TRUE
      }

      #browser()

    }
    else {
      #message(str_glue('{basename(f_in)} - #{i_line}: Found text!'))

      #str_out[my_c] <- paste0(str_sub(my_line, 1, 50), ' FIM de amostra.\n\n')
    }

    if (stringr::str_detect(my_line, '## Exercícios')) {
      cli::cli_alert_info('Found EXERCISES')

      to_copy <- paste0(str_in[i_line:length(str_in)],
                        collapse = '\n')
      str_out <- paste0(str_out, '\n\n',
                        to_copy)
      break()
    }

  }

  cat(str_out, file = f_out)

}

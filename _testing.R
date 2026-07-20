full_book_dir <- '~/GDrive/05-books/06-QRCP/01-compile-book/00-book-content/'
df_pars <- df_pars <- dplyr::tibble(
  par_name = c("Q_BASICO",
               "Q_DATAFRAME",
               "Q_LOOPS",
               "Q_GRAFICOS",
               "Q_PACOTES"),
  q_dir = c("../../../00-book-content/questions/01-básico/",
            "../../../00-book-content/questions/02-dataframes/",
            "../../../00-book-content/questions/03-loops/",
            "../../../00-book-content/questions/04-gráficos/",
            "../../../00-book-content/questions/05-pacotes/"),
  rmd_file = "03-questoes-R.qmd"
)

dir_output = 'html-ebook'
compile_quarto_html(full_book_dir,
                    df_pars,
                    dir_output)

# this is needed for quarto to render tables with captions to word with captions
# if you don't use this, word complains about your document
# source: https://github.com/quarto-dev/quarto-cli/issues/7151#issuecomment-2618453108

# usage:
# box::use(box_modules/quarto_word_tables)
# quarto_word_tables$init_word_print_methods()
box::use(
  knitr[fig_path, include_graphics],
  rmarkdown,
  htmltools,
  ft = flextable,
  gt
)

knit_print.flextable <- function(x, ...) {
  is_bookdown <- flextable:::is_in_bookdown()
  is_quarto <- flextable:::is_in_quarto()
  x <- flextable:::knitr_update_properties(x, bookdown = is_bookdown, quarto = is_quarto)

  if (is.null(knitr::pandoc_to())) {
    str <- flextable:::to_html(x, type = "table")
    str <- knitr:::asis_output(str)
  } else if (!is.null(getOption("xaringan.page_number.offset"))) {
    str <- knit_to_html:::knit_to_html(x, bookdown = FALSE, quarto = FALSE)
    str <- knitr:::asis_output(str, meta = flextable:::html_dependencies_list(x))
  } else if (knitr:::is_html_output(excludes = "gfm")) {
    str <- knit_to_html:::knit_to_html(x, bookdown = is_bookdown, quarto = is_quarto)
    str <- knit_to_html:::raw_html(str, meta = flextable:::html_dependencies_list(x))
  } else if (knitr:::is_latex_output()) {
    str <- flextable:::knit_to_latex(x, bookdown = is_bookdown, quarto = is_quarto)
    str <- flextable:::raw_latex(
      x = str,
      meta = unname(flextable:::list_latex_dep(float = TRUE, wrapfig = TRUE))
    )
  } else if (grepl("docx", knitr::opts_knit$get("rmarkdown.pandoc.to"))) {
    if (rmarkdown::pandoc_version() < numeric_version("2")) {
      stop("pandoc version >= 2 required for printing flextable in docx", call. = FALSE)
    }
    str <- flextable:::knit_to_wml(x, bookdown = is_bookdown, quarto = is_quarto)
    str <- gsub("</w:tbl>", "</w:tbl><w:p></w:p>", str, fixed = TRUE)
    str <- knitr:::asis_output(str)
  } else if (grepl("pptx", knitr::opts_knit$get("rmarkdown.pandoc.to"))) {
    if (rmarkdown::pandoc_version() < numeric_version("2.4")) {
      stop("pandoc version >= 2.4 required for printing flextable in pptx", call. = FALSE)
    }
    str <- flextable:::knit_to_pml(x)
    str <- knitr:::asis_output(str)
  } else {
    plot_counter <- getFromNamespace("plot_counter", "knitr")
    in_base_dir <- getFromNamespace("in_base_dir", "knitr")
    tmp <- fig_path("png", number = plot_counter())
    in_base_dir({
      dir.create(dirname(tmp), showWarnings = FALSE, recursive = TRUE)
      ft$save_as_image(x, path = tmp, expand = 0)
    })
    str <- include_graphics(tmp)
  }

  str
}

knit_print.gt_tbl <- function(x, ..., inline = FALSE) {
  if (gt:::knitr_is_rtf_output()) {
    x <- gt:::as_rtf(x)
  } else if (knitr::is_latex_output()) {
    x <- gt:::as_latex(x)
  } else if (gt:::knitr_is_word_output()) {
    str <- gsub("</w:tbl>", "</w:tbl><w:p></w:p>", gt::as_word(x), fixed = TRUE)
    x <- knitr::asis_output(paste("\n\n``````{=openxml}", str, "``````\n\n", sep = "\n"))
  } else {
    x <- htmltools:::as.tags(x, ...)
  }

  knitr::knit_print(x, ..., inline = FALSE)
}

init_word_print_methods <- function() {
  registerS3method(
    "knit_print",
    "flextable",
    knit_print.flextable,
    envir = asNamespace("knitr")
  )

  registerS3method(
    "knit_print",
    "gt_tbl",
    knit_print.gt_tbl,
    envir = asNamespace("knitr")
  )

  invisible(TRUE)
}

box::export(init_word_print_methods)
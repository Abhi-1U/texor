test_that("Convert Rnw to Rmd", {
    article_dir <- system.file("examples/sweave_article", package = "texor")
    dir.create(your_article_folder <- file.path(tempdir(), "tempdir"))
    x <- file.copy(from = article_dir, to = your_article_folder,recursive = TRUE)
    your_article_path <- paste(your_article_folder, "sweave_article", "example.Rnw",sep="/")
    your_article_path <- xfun::normalize_path(your_article_path)
    expect_equal(suppressMessages(texor::rnw_to_rmd(your_article_path, output_format = "bookdown", clean_up = TRUE, autonumber_sec = FALSE)), texor::pandoc_version_check())
    # expect_equal(file.exists(
    #                 xfun::normalize_path(
    #                     paste(your_article_folder, "sweave_article", "example.Rmd", sep="/"))),
    #              TRUE)
    unlink(your_article_folder, recursive = TRUE)
})

test_that("Convert Sweave vignette from utils package", {
    skip_if_not(texor::pandoc_version_check(), "Pandoc >= 3.1 required")
    sweave_file <- system.file(file.path("doc", "Sweave.Rnw"), package = "utils")
    skip_if_not(nzchar(sweave_file), "utils Sweave.Rnw vignette not available")

    article_dir <- file.path(tempdir(), paste0("utils_sweave_", Sys.getpid()))
    dir.create(article_dir, recursive = TRUE)
    on.exit(unlink(article_dir, recursive = TRUE), add = TRUE)
    expect_true(file.copy(sweave_file, article_dir))

    rnw_path <- xfun::normalize_path(file.path(article_dir, basename(sweave_file)))
    res <- suppressMessages(texor::rnw_to_rmd(
        rnw_path,
        output_format = "bookdown",
        clean_up = TRUE,
        autonumber_eq = TRUE,
        autonumber_sec = TRUE
    ))
    expect_true(res)

    rmd_path <- file.path(article_dir, "Sweave.Rmd")
    expect_true(file.exists(rmd_path))
    rmd_lines <- readLines(rmd_path, warn = FALSE)
    expect_false(any(grepl("R_CODE_CHUNK_PLACEHOLDER", rmd_lines)))
    expect_true(any(grepl("^```\\s*\\{r", rmd_lines)))
    expect_true(any(grepl("Frequently Asked Questions", rmd_lines)))
})

test_that("rnw_to_rmd ignores Sweave syntax in verb, verbatim, and listings", {
    skip_if_not(texor::pandoc_version_check(), "Pandoc >= 3.1 required")

    article_dir <- file.path(tempdir(), paste0("sweave_verb_", Sys.getpid()))
    dir.create(article_dir, recursive = TRUE)
    on.exit(unlink(article_dir, recursive = TRUE), add = TRUE)

    rnw_lines <- c(
        "\\documentclass{article}",
        "\\usepackage{listings}",
        "\\lstset{moredelim=*[s][\\color{delim}]{<<}{>>=},}",
        "\\begin{document}",
        "\\title{Sweave Verbatim Test}",
        "\\author{Test Author}",
        "\\section{Examples}",
        "Inline syntax \\verb|<<figN, fig=TRUE, pdf=FALSE, png=TRUE>>=| here.",
        "\\begin{verbatim}",
        "<<unindented, eval=FALSE>>=",
        "plot(1:5)",
        "@",
        "\\end{verbatim}",
        "<<>>=",
        "@",
        "<<demo>>=",
        "x <- 42",
        "@",
        "\\begin{figure}",
        "\\includegraphics{missing_ext_plot}",
        "\\caption{Plot}",
        "\\end{figure}",
        "\\bibliography{nonexistent}",
        "\\end{document}"
    )
    rnw_path <- file.path(article_dir, "sample.Rnw")
    writeLines(rnw_lines, rnw_path)

    res <- suppressMessages(texor::rnw_to_rmd(
        xfun::normalize_path(rnw_path),
        output_format = "bookdown",
        clean_up = TRUE,
        autonumber_eq = TRUE,
        autonumber_sec = TRUE
    ))
    expect_true(res)

    rmd_path <- file.path(article_dir, "sample.Rmd")
    expect_true(file.exists(rmd_path))
    rmd_text <- paste(readLines(rmd_path, warn = FALSE), collapse = "\n")
    expect_false(grepl("R_CODE_CHUNK_PLACEHOLDER", rmd_text, fixed = TRUE))
    expect_true(grepl("x <- 42", rmd_text, fixed = TRUE))
    expect_true(grepl("<<figN, fig=TRUE, pdf=FALSE, png=TRUE>>=", rmd_text, fixed = TRUE))
    expect_true(grepl("<<unindented, eval=FALSE>>=", rmd_text, fixed = TRUE))
})

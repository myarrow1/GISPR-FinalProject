# Run by Quarto after rendering (see _quarto.yml). The notebook embeds its images, so
# docs/ only needs index.html; Quarto also copies folders such as outputs/*_files there.
keep <- c("index.html", ".nojekyll")
extra <- setdiff(list.files("docs", all.files = TRUE, no.. = TRUE), keep)
unlink(file.path("docs", extra), recursive = TRUE)

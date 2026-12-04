# Insert the include for _objave-uvod.qmd into the generated objave.qmd.
# Safe to run any number of times: it does nothing if the line is already there.

f   <- "objave.qmd"
inc <- "{{< include _objave-uvod.qmd >}}"

x <- readLines(f, encoding = "UTF-8")

if (!any(trimws(x) == inc)) {
  dashes <- which(trimws(x) == "---")
  # position after the closing --- of the YAML header (or top of file if none)
  pos <- if (length(dashes) >= 2 && dashes[1] == 1) dashes[2] else 0
  x <- append(x, c("", inc, ""), after = pos)
  writeLines(x, f, useBytes = TRUE)
}
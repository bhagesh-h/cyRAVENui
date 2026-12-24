# Adds the packages of the screens and reports which of cyRAVEN's own packages
# changed. The build stops if ggplot2 is one of them.
repo <- commandArgs(TRUE)[1]
options(repos = c(CRAN = repo), HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),
  paste(getRversion(), R.version$platform, R.version$arch, R.version$os)))
before <- installed.packages()[, "Version"]
want <- c("shiny", "bslib", "svglite", "commonmark", "zip")
# one after another: a parallel install needs make, which the base image has not
install.packages(want, lib = .libPaths()[1])
after <- installed.packages()[, "Version"]
both <- intersect(names(before), names(after))
changed <- both[before[both] != after[both]]
message("changed: ", paste(sprintf("%s %s -> %s", changed, before[changed], after[changed]),
                           collapse = ", "))
message("added: ", paste(setdiff(names(after), names(before)), collapse = ", "))
stopifnot(all(want %in% names(after)), !"ggplot2" %in% changed)
for (p in want) loadNamespace(p)   # fails here if a system library is missing

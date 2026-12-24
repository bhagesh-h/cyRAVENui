# Installs the mounted source over the copy in the image and starts it. The
# drawing engine comes from the image, because it is built, not written.
lib <- system.file(package = "cyRAVENui")
keep <- file.path(tempdir(), c("cell-engine.js", "run-options.json"))
file.copy(file.path(lib, c("www/cell-engine.js", "run-options.json")), keep, overwrite = TRUE)
src <- file.path(tempdir(), "src")
dir.create(src)
file.copy(file.path("/src", c("DESCRIPTION", "NAMESPACE", "R", "inst")), src, recursive = TRUE)
file.copy(keep[1], file.path(src, "inst/www/cell-engine.js"), overwrite = TRUE)
install.packages(src, repos = NULL, type = "source", quiet = TRUE, INSTALL_opts = "--no-docs")
file.copy(keep[2], file.path(system.file(package = "cyRAVENui"), "run-options.json"))
if (!length(commandArgs(TRUE))) cyRAVENui::run_app()

# Builds the app of run_app() as a website that runs in the browser, with no server. It uses shinylive, i.e., R compiled
# to WebAssembly. Run by the pkgdown workflow, after installing sced:
#   Rscript .github/build-app.R <output folder>

output <- commandArgs(trailingOnly = TRUE)[1]
stopifnot(!is.na(output))

# sced is not in the repository of packages for the browser, so shinylive warns that it cannot find it
withCallingHandlers(
  shinylive::export(system.file("apps", "sced", package = "sced", mustWork = TRUE), output,
                    template_params = list(title = "sced: analyse single case experimental designs")),
  warning = function(w) if (grepl("sced", conditionMessage(w))) invokeRestart("muffleWarning"))

# sced has no compiled code, so the installed package also works in the browser. Add it next to its dependencies.
packages <- file.path(output, "shinylive", "webr", "packages")
file <- paste0("sced_", utils::packageVersion("sced"), ".tgz")
unlink(file.path(packages, "sced"), recursive = TRUE)
dir.create(file.path(packages, "sced"))
target <- file.path(normalizePath(file.path(packages, "sced")), file)
old <- setwd(dirname(system.file(package = "sced")))
utils::tar(target, "sced", compression = "gzip", tar = "internal")
setwd(old)

metadata <- readRDS(file.path(packages, "metadata.rds"))
metadata$sced$path <- paste0("packages/sced/", file)
metadata$sced$cached <- TRUE
metadata$sced$assets <- list(list(filename = file, url = ""))
saveRDS(metadata, file.path(packages, "metadata.rds"))

absent <- names(metadata)[vapply(metadata, function(package) is.null(package$path), logical(1))]
if (length(absent) > 0) stop("Not available for the browser: ", paste(absent, collapse = ", "))

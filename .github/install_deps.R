# Installs the packages gofigR needs to build, check and test: the packages
# named in DESCRIPTION (Depends, Imports, LinkingTo, Suggests) and the hard
# dependencies beneath them. Only packages that are missing, or older than
# DESCRIPTION asks for, are installed; nothing else is upgraded.
#
#   Rscript .github/install_deps.R [--dry-run] [--upgrade] [extra packages...]
#
# --upgrade also brings every needed package up to the repository's version.
# CI uses it: its image ships packages as of the day it was built, and a newly
# installed package can require a newer version of one that is already there
# (cowplot 1.2.0 would not load against the R 4.3 image's ggplot2).
#
# Why not remotes::install_deps(dependencies = TRUE): remotes passes "Suggests"
# on to install.packages(), which then follows Suggests recursively. For
# gofigR that selects about 2,400 CRAN packages where about 150 are needed.

args <- commandArgs(trailingOnly = TRUE)
dry_run <- "--dry-run" %in% args
upgrade <- "--upgrade" %in% args
extras <- setdiff(args, c("--dry-run", "--upgrade"))

hard <- c("Depends", "Imports", "LinkingTo")

# Rscript has no CRAN mirror unless the user's profile sets one.
if (identical(unname(getOption("repos")["CRAN"]), "@CRAN@")) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

# Parses DESCRIPTION fields into a data frame of package names and the
# minimum version asked for (NA when there is none).
declared_packages <- function(fields) {
  desc <- read.dcf("DESCRIPTION", fields = fields)
  entries <- trimws(unlist(strsplit(desc[!is.na(desc)], ",")))
  entries <- entries[nzchar(entries)]
  name <- trimws(sub("[(].*$", "", entries))
  minimum <- ifelse(grepl(">=", entries, fixed = TRUE),
                    trimws(sub("[)].*$", "", sub("^.*>=", "", entries))),
                    NA_character_)
  data.frame(name = name, minimum = minimum, stringsAsFactors = FALSE)
}

declared <- declared_packages(c(hard, "Suggests"))
declared <- declared[declared$name != "R", ]
direct <- unique(c(declared$name, extras))

available <- available.packages()
unknown <- setdiff(direct, c(rownames(available), rownames(installed.packages())))
if (length(unknown) > 0) {
  stop("Not available from ", paste(getOption("repos"), collapse = ", "), ": ",
       paste(unknown, collapse = ", "))
}

needed <- unique(c(direct, unlist(tools::package_dependencies(
  direct, available, which = hard, recursive = TRUE))))

installed <- installed.packages()[, "Version"]
installed <- installed[!duplicated(names(installed))]  # first library wins
missing <- setdiff(needed, names(installed))

has_minimum <- !is.na(declared$minimum) & declared$name %in% names(installed)
outdated <- declared$name[has_minimum][
  mapply(function(name, minimum) package_version(installed[[name]]) < minimum,
         declared$name[has_minimum], declared$minimum[has_minimum])]

behind <- character(0)
if (upgrade) {
  both <- intersect(needed, intersect(names(installed), rownames(available)))
  behind <- both[package_version(available[both, "Version"]) >
                   package_version(installed[both])]
}

to_install <- intersect(unique(c(missing, outdated, behind)), rownames(available))
message(length(needed), " packages needed, ", length(to_install), " to install",
        if (length(to_install) > 0) paste0(": ", paste(sort(to_install), collapse = ", ")))

if (dry_run || length(to_install) == 0) {
  quit(status = 0)
}

install.packages(to_install, dependencies = FALSE,
                 Ncpus = getOption("Ncpus", parallel::detectCores()))

failed <- setdiff(to_install, rownames(installed.packages()))
if (length(failed) > 0) {
  stop("Failed to install: ", paste(failed, collapse = ", "))
}

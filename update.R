# Runs on GitHub every morning: refresh the data, sanity-check it, redeploy the app.
# Uses ref_pipeline.Rmd as is, so the pipeline only has to be edited in one place.

script <- tempfile(fileext = ".R")
knitr::purl("ref_pipeline.Rmd", output = script, quiet = TRUE)   # skips the eval=FALSE steps (launch, deploy)

code <- readLines(script)
folder_line <- grep("^PROJECT_DIR +<-", code)
stopifnot("PROJECT_DIR line not found in ref_pipeline.Rmd" = length(folder_line) == 1)
code[folder_line] <- "PROJECT_DIR <- getwd()"
writeLines(code, script)
source(script, echo = FALSE)

# Don't replace the live app unless every season is there
role_season <- read.csv(file.path(APP_DIR, "ref_season_roles.csv"))
syr_games   <- read.csv(file.path(APP_DIR, "ref_syr_games.csv"))
stopifnot(
  "A season is missing" = setequal(role_season$season, FIRST_SEASON:CURRENT_SEASON),
  "No Syracuse games found" = nrow(syr_games) > 0
)

# GitHub installs packages from a mirror that labels them "RSPM", which shinyapps.io can't resolve.
# Relabel them as CRAN (same packages, same versions) so it knows where to download them.
options(repos = c(CRAN = "https://cloud.r-project.org"))
for (pkg_dir in list.dirs(.libPaths(), recursive = FALSE)) {
  desc_file <- file.path(pkg_dir, "DESCRIPTION")
  meta_file <- file.path(pkg_dir, "Meta", "package.rds")
  if (!file.exists(desc_file) || !file.exists(meta_file)) next
  meta <- readRDS(meta_file)
  if (!identical(unname(meta$DESCRIPTION["Repository"]), "RSPM")) next
  meta$DESCRIPTION["Repository"] <- "CRAN"
  saveRDS(meta, meta_file)
  desc <- readLines(desc_file, warn = FALSE)
  writeLines(sub("^Repository: RSPM$", "Repository: CRAN", desc), desc_file)
}
stopifnot("Packages are still labeled RSPM" = packageDescription("shiny")$Repository == "CRAN")

if (Sys.getenv("SHINYAPPS_TOKEN") == "") stop("Add the SHINYAPPS_TOKEN and SHINYAPPS_SECRET secrets in the repo settings.")
account <- "lcthev-ayden-hagemann"
rsconnect::setAccountInfo(account, Sys.getenv("SHINYAPPS_TOKEN"), Sys.getenv("SHINYAPPS_SECRET"))

# shinyapps.io needs a web address for every package, so check before uploading
deps <- rsconnect::appDependencies(APP_DIR, appFiles = "ALL_REFS_DASHBOARD.R", appMode = "shiny")
bad <- deps[!grepl("^https?://", deps$Repository), c("Package", "Source", "Repository")]
if (nrow(bad) > 0) {
  print(bad)
  stop("These packages have no download address, so the app was not deployed.")
}

rsconnect::deployApp(
  appDir = APP_DIR,
  appPrimaryDoc = "ALL_REFS_DASHBOARD.R",
  appFiles = c("ALL_REFS_DASHBOARD.R", "ref_season_roles.csv", "ref_syr_games.csv",
               file.path("www", list.files(file.path(APP_DIR, "www")))),
  appName = "syracuse-ref-dashboard",
  account = account,
  forceUpdate = TRUE,
  launch.browser = FALSE
)

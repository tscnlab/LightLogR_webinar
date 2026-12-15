# Create the exact, selectively downloaded GLC package used by the browser lesson.
# Run from the project root: Rscript --vanilla scripts/prepare_masterclass_glc.R
validation_library <- Sys.getenv("MASTERCLASS_R_LIBRARY")
if (nzchar(validation_library)) .libPaths(c(validation_library, .libPaths()))
library(glcdp)
stopifnot(packageVersion("glcdp") == "1.3.0")
glcdp_revision <- "5f8c9b4ee34b65cfc6a63f68ee6ff114390bbc9d"

repository <- "tscnlab/melidos-iztech-glc-dataset"
revision <- "1ded4b274407dae9111f3103ae86797760bf7437"
dataset_id <- "MELIDOS_IZTECH_S011"
file_groups <- paste0(dataset_id, c(":14", ":15", ":17"))
package <- glc_open(repository, ref = revision)
staging <- tempfile("masterclass-glc-")
dir.create(staging)
download <- glc_download(
  package, dest_dir = staging, include = "all",
  dataset_id = dataset_id, file_group = file_groups
)
selected_paths <- c(
  "data/files/longitudinal-reports/IZTECH_S011_sleepdiaries.csv",
  "data/files/longitudinal-reports/IZTECH_S011_wearlog.csv",
  "data/files/sensor/IZTECH_S011_light_chest.csv"
)
stopifnot(identical(sort(download$path[grepl("^data/files/", download$path)]),
                    sort(selected_paths)))
for (name in c("LICENSE", "README.md", "CITATION.cff")) {
  download.file(paste0("https://raw.githubusercontent.com/", repository,
                       "/", revision, "/", name),
                file.path(staging, name), mode = "wb", quiet = TRUE)
}
local_package <- glc_open(staging)
print(local_package)
print(glc_files(local_package, file_group = file_groups))
stopifnot(
  identical(local_package$commit, revision),
  identical(local_package$schema_version, "4.0.0"),
  isTRUE(local_package$verified),
  identical(sort(glc_files(local_package, file_group = file_groups)$file_group_id),
            sort(file_groups))
)

sha256_file <- function(path) {
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}
expected_sha256 <- c(
  "data/files/longitudinal-reports/IZTECH_S011_sleepdiaries.csv" =
    "2d5aca5a11130629c6cdf12b7fc5024e5e7cf56fc9fadb8e395338d08b553a40",
  "data/files/longitudinal-reports/IZTECH_S011_wearlog.csv" =
    "bc0868f845bc7d953cfd38d4f79e8ccfdc4c59b57e2d62a6917bc9bd8bccd9b7",
  "data/files/sensor/IZTECH_S011_light_chest.csv" =
    "61f6bc2e10f516d6e22f8b21e77972a0aece2521dd7015bf718d99668060e4ef",
  "LICENSE" =
    "7e7170e3cebf88a9f60c7b8421418323c09304da1af4d5e90f4da1dc1c8a2661",
  "README.md" =
    "4f49fa530d73667281359c19abcbfd54db307eab1ec7f006a757bd0d28852f4d",
  "CITATION.cff" =
    "bbe8a626befde51f9b357617ea3dd95eba62e5bd5588d527df57df97c150ca31"
)
actual_sha256 <- vapply(names(expected_sha256),
                        function(path) sha256_file(file.path(staging, path)), character(1))
stopifnot(identical(unname(actual_sha256), unname(expected_sha256)))

# The ZIP is the input in both native R and webR. Preserve the upstream
# manifest (including its download timestamp), metadata, schemas and raw CSVs.
# Build a fresh archive so entries from an earlier schema cannot survive.
data_directory <- normalizePath("data/masterclass", mustWork = TRUE)
archive <- file.path(data_directory, "melidos-iztech-teaching.zip")
candidate <- tempfile("iztech-build-", tmpdir = data_directory, fileext = ".zip")
members <- list.files(staging, recursive = TRUE, all.files = TRUE)
previous_directory <- setwd(staging)
status <- tryCatch(utils::zip(candidate, members, flags = "-q"),
                   finally = setwd(previous_directory))
stopifnot(status == 0L, setequal(unzip(candidate, list = TRUE)$Name, members))
stopifnot(file.rename(candidate, archive))
dir.create("outputs/masterclass", recursive = TRUE, showWarnings = FALSE)
writeLines(trimws(c(
  "Command: Rscript --vanilla scripts/prepare_masterclass_glc.R",
  paste("Repository:", repository), paste("Commit:", revision),
  paste("Schema:", local_package$schema_version),
  paste("glcdp:", packageVersion("glcdp"), "release source:", glcdp_revision),
  paste("Dataset:", dataset_id),
  paste("Archive:", basename(archive)), paste("Archive SHA-256:", sha256_file(archive)),
  "Metadata and schemas are retained unchanged from the selected revision; complete chest-light, sleep-diary, and wear-log files are included.",
  paste("Preserved SHA-256:", paste(names(actual_sha256), actual_sha256, collapse = "; ")),
  capture.output(print(download, n = Inf, width = Inf)),
  "", capture.output(sessionInfo())
), which = "right"), "outputs/masterclass/glc-package-build.txt")
message("Created ", archive)

# Create the exact, selectively downloaded GLC package used by the browser lesson.
# Run from the project root: Rscript --vanilla scripts/prepare_masterclass_glc.R
validation_library <- Sys.getenv("MASTERCLASS_R_LIBRARY")
if (nzchar(validation_library)) .libPaths(c(validation_library, .libPaths()))
library(glcdp)
stopifnot(packageVersion("glcdp") >= "1.2.0")
glcdp_revision <- "3f5e84d979e4e6184014d30397bb03ea32dea499"

repository <- "tscnlab/melidos-iztech-glc-dataset"
revision <- "fdca8d6075f44177f09cbf11e5b2f6d7426d67f5"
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
  identical(local_package$schema_version, "3.2.0"),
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
    "b09bdb4d6df67e3d4582248692973ff49f6a399d88c81ea89325e8d32e5fd38a",
  "CITATION.cff" =
    "bbe8a626befde51f9b357617ea3dd95eba62e5bd5588d527df57df97c150ca31"
)
actual_sha256 <- vapply(names(expected_sha256),
                        function(path) sha256_file(file.path(staging, path)), character(1))
stopifnot(identical(unname(actual_sha256), unname(expected_sha256)))

# Export the exact subset needed by the browser lesson. The current WebR
# repository still serves glcdp 1.1.0, which cannot open GLC schema 3.2.0.
# This snapshot is produced and checked with glcdp 1.2.0, while the complete
# selected data package remains available as the ZIP below.
file_inventory <- glc_files(local_package, file_group = file_groups)
file_inventory <- as.data.frame(file_inventory[c(
  "dataset_id", "file_group_id", "device_location", "timezone", "data_state",
  "temporal_value", "temporal_unit"
)])
variable_inventory <- glc_variables(local_package, file_group = file_groups)
variable_inventory <- as.data.frame(variable_inventory[c(
  "file_group_id", "name", "label", "description", "unit", "type", "term",
  "term_name", "primary"
)])
variable_inventory <- variable_inventory[
  variable_inventory$name %in% c("MEDI", "sleepprep", "wake", "start", "end", "state"),
]

light <- glc_read(
  local_package, dataset_id = dataset_id, file_group = file_groups[3],
  variables = "MEDI"
) |>
  glc_collect()
diary <- glc_read(
  local_package, dataset_id = dataset_id, file_group = file_groups[1],
  variables = c("sleepprep", "wake")
) |>
  glc_collect()
wear <- glc_read(
  local_package, dataset_id = dataset_id, file_group = file_groups[2],
  variables = c("start", "end", "state")
) |>
  glc_collect()
stopifnot(
  all(vapply(diary[c("sleepprep", "wake")], is.character, logical(1))),
  all(vapply(wear[c("start", "end")], is.character, logical(1)))
)
diary_parsed <- diary
diary_parsed[c("sleepprep", "wake")] <- lapply(
  diary_parsed[c("sleepprep", "wake")], as.POSIXct,
  format = "%Y-%m-%d %H:%M:%S", tz = "Europe/Istanbul"
)
wear_parsed <- wear
wear_parsed[c("start", "end")] <- lapply(
  wear_parsed[c("start", "end")], as.POSIXct,
  format = "%Y-%m-%d %H:%M:%S", tz = "Europe/Istanbul"
)

browser_snapshot <- list(
  provenance = data.frame(
    repository = repository,
    revision = revision,
    schema = local_package$schema_version,
    registry_revision = if (isTRUE(local_package$verified)) "verified" else "unverified",
    dataset_id = dataset_id,
    selected_file_groups = paste(file_groups, collapse = ", "),
    glcdp_version = as.character(packageVersion("glcdp")),
    glcdp_revision = glcdp_revision
  ),
  file_groups = file_inventory,
  variables = variable_inventory,
  light = data.frame(
    Id = as.character(light$participant_Id),
    Datetime = light$Datetime,
    MEDI = as.numeric(light$MEDI)
  ),
  diary = data.frame(
    Id = as.character(diary$participant_Id),
    sleepprep = diary$sleepprep,
    wake = diary$wake
  ),
  wear = data.frame(
    Id = as.character(wear$participant_Id),
    start = wear$start,
    end = wear$end,
    state = wear$state
  )
)
stopifnot(
  nrow(browser_snapshot$light) == 69120L,
  nrow(browser_snapshot$diary) == 8L,
  nrow(browser_snapshot$wear) == 9L,
  all(vapply(browser_snapshot$diary[c("sleepprep", "wake")], is.character,
             logical(1))),
  all(vapply(browser_snapshot$wear[c("start", "end")], is.character,
             logical(1))),
  all(vapply(diary_parsed[c("sleepprep", "wake")], inherits,
             logical(1), "POSIXct")),
  all(vapply(wear_parsed[c("start", "end")], inherits,
             logical(1), "POSIXct")),
  all(vapply(diary_parsed[c("sleepprep", "wake")],
             function(x) identical(attr(x, "tzone"), "Europe/Istanbul"), logical(1))),
  all(vapply(wear_parsed[c("start", "end")],
             function(x) identical(attr(x, "tzone"), "Europe/Istanbul"), logical(1)))
)

dir.create("data/masterclass", recursive = TRUE, showWarnings = FALSE)
data_directory <- normalizePath("data/masterclass", mustWork = TRUE)
snapshot <- file.path(data_directory, "melidos-iztech-s011-browser.rds")
saveRDS(browser_snapshot, snapshot, compress = "xz", version = 3)
archive <- file.path(data_directory, "melidos-iztech-teaching.zip")
if (file.exists(archive)) unlink(archive)
previous_directory <- setwd(staging)
utils::zip(archive, list.files(".", recursive = TRUE, all.files = TRUE), flags = "-q")
setwd(previous_directory)
dir.create("outputs/masterclass", recursive = TRUE, showWarnings = FALSE)
writeLines(c(
  "Command: Rscript --vanilla scripts/prepare_masterclass_glc.R",
  paste("Repository:", repository), paste("Commit:", revision),
  paste("glcdp source revision:", glcdp_revision),
  paste("Dataset:", dataset_id),
  paste("Archive:", archive), paste("MD5:", tools::md5sum(archive)),
  paste("Browser snapshot:", snapshot), paste("Snapshot MD5:", tools::md5sum(snapshot)),
  "Metadata and schemas are retained unchanged from the selected revision; complete chest-light, sleep-diary, and wear-log files are included.",
  paste("Preserved SHA-256:", paste(names(actual_sha256), actual_sha256, collapse = "; ")),
  "Browser snapshot was exported with glcdp >= 1.2.0 from the selected files in this archive.",
  capture.output(print(download, n = Inf, width = Inf)),
  "", capture.output(sessionInfo())
), "outputs/masterclass/glc-package-build.txt")
message("Created ", archive)

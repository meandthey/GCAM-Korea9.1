# GCAM-Korea preprocessing: shared settings and functions.
# Run from the gcamdata project root.
# source("preprocessing/scripts/common/common.R", encoding = "UTF-8")

# ---- Shared paths -----------------------------------------------------------
RAW_DIR <- "preprocessing/rawData"
OUTPUT_DIR <- "inst/extdata/gcam-usa"
REGION_MAPPING_FILE <- file.path(RAW_DIR, "mapping", "region_mapping.csv")
GCAM_REGION_FILE <- file.path(OUTPUT_DIR, "states_subregions.csv")

# ---- Region mapping ---------------------------------------------------------
# Mapping data are maintained in the CSV, not hard-coded in this script.
# The new province/province_name columns must match the legacy
# state/state_name columns in the local Korean states_subregions.csv.
load_region_mapping <- function(path = REGION_MAPPING_FILE,
                                gcam_region_file = GCAM_REGION_FILE) {
  mapping <- read.csv(path, fileEncoding = "UTF-8-BOM",
                      colClasses = "character", check.names = FALSE,
                      stringsAsFactors = FALSE)
  required <- c("region_kr", "region_kr_short", "province", "province_name")

  if (!all(required %in% names(mapping)) || nrow(mapping) != 17L) {
    stop("The region mapping must have 17 rows and the columns: ",
         paste(required, collapse = ", "), call. = FALSE)
  }
  for (column in required) {
    mapping[[column]] <- trimws(mapping[[column]])
    if (anyNA(mapping[[column]]) || any(mapping[[column]] == "") ||
        anyDuplicated(mapping[[column]]) > 0L) {
      stop("Missing, blank or duplicate entries in mapping column: ",
           column, call. = FALSE)
    }
  }

  # Validate both code and name as pairs, independently of CSV row order.
  # Fail before preprocessing if the project's region definition differs.
  states <- read.csv(gcam_region_file, comment.char = "#",
                     colClasses = "character", check.names = FALSE,
                     stringsAsFactors = FALSE)
  if (!all(c("state", "state_name") %in% names(states))) {
    stop("states_subregions.csv must contain state and state_name.",
         call. = FALSE)
  }
  states$state <- trimws(states$state)
  states$state_name <- trimws(states$state_name)
  if (nrow(states) != 17L || anyNA(states$state) || anyNA(states$state_name) ||
      any(states$state == "") || any(states$state_name == "") ||
      anyDuplicated(states$state) || anyDuplicated(states$state_name)) {
    stop("states_subregions.csv must define 17 unique Korean regions.",
         call. = FALSE)
  }

  i <- match(mapping$province, states$state)
  wrong <- is.na(i) | mapping$province_name != states$state_name[i]
  if (any(wrong)) {
    stop("Edit region_mapping.csv to match states_subregions.csv. ",
         "Mismatched code/name pairs: ",
         paste(paste0(mapping$province[wrong], "/", mapping$province_name[wrong]),
               collapse = ", "), call. = FALSE)
  }
  mapping
}

# Map a vector from one column of the mapping table to another.
# Unmatched labels (including national totals) stop processing by default.
# Example:
#   region_mapping <- load_region_mapping()
#   map_region(c("서울특별시", "부산광역시"), mapping = region_mapping)
#   map_region(c("서울", "부산"), from = "region_kr_short", to = "province",
#              mapping = region_mapping)
map_region <- function(x, from = "region_kr", to = "province_name",
                       mapping = load_region_mapping(), strict = TRUE) {
  if (length(from) != 1L || length(to) != 1L ||
      !all(c(from, to) %in% names(mapping))) {
    stop("Unknown mapping column. Available: ",
         paste(names(mapping), collapse = ", "), call. = FALSE)
  }
  key <- trimws(as.character(mapping[[from]]))
  if (anyNA(key) || any(key == "") || anyDuplicated(key)) {
    stop("The source mapping column must contain unique nonblank keys.",
         call. = FALSE)
  }
  labels <- trimws(as.character(x))
  i <- match(labels, key)
  if (strict && anyNA(i)) {
    unknown <- unique(labels[is.na(i)])
    unknown[is.na(unknown)] <- "<NA>"
    stop("Unmapped region(s): ", paste(unknown, collapse = ", "),
         ". Filter national totals or update the mapping CSV.",
         call. = FALSE)
  }
  unname(mapping[[to]][i])
}

# ---- GCAM CSV writer --------------------------------------------------------
# Write a standard GCAM metadata header followed by CSV data.
# Supply col_types explicitly when a particular schema is required;
# otherwise infer character/integer/number/logical columns.
write_gcam_csv <- function(data, path, title, units, source,
                           description = NULL, col_types = NULL) {
  stopifnot(is.data.frame(data), ncol(data) > 0L,
            !anyDuplicated(names(data)), all(nzchar(names(data))))
  if (is.null(col_types)) {
    col_types <- paste0(vapply(data, function(x) {
      if (is.integer(x)) "i" else if (is.numeric(x)) "n" else
        if (is.logical(x)) "l" else if (is.character(x)) "c" else
          stop("Unsupported column class: ", paste(class(x), collapse = "/"))
    }, character(1)), collapse = "")
  }
  if (length(col_types) != 1L || is.na(col_types) ||
      nchar(col_types) != ncol(data)) {
    stop("Column types must have one character per data column.", call. = FALSE)
  }
  metadata <- c(paste0("# File: ", basename(path)),
                paste0("# Title: ", title),
                paste0("# Units: ", units),
                paste0("# Source: ", source),
                if (!is.null(description)) paste0("# Description: ", description),
                paste0("# Column types: ", col_types),
                "# ----------")
  if (any(grepl("[\r\n]", metadata))) {
    stop("GCAM metadata fields must be single-line strings.", call. = FALSE)
  }
  # Keep the usual unquoted GCAM CSV appearance for simple data;
  # use standard CSV quoting when a text field needs escaping.
  strings <- c(names(data), unlist(data[vapply(data, is.character, logical(1))],
                                   use.names = FALSE))
  quote_fields <- any(grepl('[,"\r\n#]', strings), na.rm = TRUE)
  if (!dir.exists(dirname(path))) {
    stop("GCAM input directory does not exist: ", dirname(path), call. = FALSE)
  }
  tmp <- tempfile(pattern = ".gcam_csv_", tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  con <- file(tmp, open = "wt", encoding = "UTF-8")
  tryCatch({
    writeLines(metadata, con)
    write.table(data, file = con, sep = ",", quote = quote_fields,
                qmethod = "double", row.names = FALSE, col.names = TRUE, na = "")
  }, finally = close(con))
  if (!file.copy(tmp, path, overwrite = TRUE)) {
    stop("Could not write GCAM CSV: ", path, call. = FALSE)
  }
  invisible(path)
}

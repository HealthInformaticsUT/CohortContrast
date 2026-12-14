# Read scalar fields in a known v1 empty data-page header, not general Thrift.
studyParquetPageCount <- function(header) {
  fail <- function() stop("Unsupported malformed Parquet page header.", call. = FALSE)
  if (!is.raw(header) || !length(header) || length(header) > 4096L) fail()
  position <- 1L
  byte <- function() {
    if (position > length(header)) fail()
    value <- as.integer(header[[position]])
    position <<- position + 1L
    value
  }
  integerValue <- function() {
    start <- position
    value <- 0
    for (shift in 0:4) {
      part <- byte()
      value <- value + (part %% 128) * 128^shift
      if (part < 128) {
        if (value > 2^32 - 1) fail()
        return(list(value = if (value %% 2) -(value + 1) / 2 else value / 2,
          from = start, until = position - 1L))
      }
    }
    fail()
  }
  field <- function(previous) {
    value <- byte()
    if (!value) return(list(id = 0L, type = 0L))
    delta <- value %/% 16L
    if (!delta) fail()
    list(id = previous + delta, type = value %% 16L)
  }
  scalar <- function(previous, id) {
    item <- field(previous)
    if (item$id != id || item$type != 5L) fail()
    integerValue()
  }
  type <- scalar(0L, 1L)$value
  uncompressed <- scalar(1L, 2L)$value
  compressed <- scalar(2L, 3L)$value
  item <- field(3L)
  if (item$id == 4L && item$type == 5L) {
    integerValue() # CRC covers payload bytes, which do not change.
    item <- field(4L)
  }
  if (item$id != 5L || item$type != 12L) fail()
  count <- scalar(0L, 1L)
  encoding <- scalar(1L, 2L)$value
  definition <- scalar(2L, 3L)$value
  repetition <- scalar(3L, 4L)$value
  if (field(4L)$id != 0L || field(5L)$id != 0L || position != length(header) + 1L) fail()
  list(type = type, uncompressed = uncompressed, compressed = compressed,
    count = count$value, count_from = count$from, count_until = count$until,
    encoding = encoding, definition = definition, repetition = repetition)
}

studyParquetPageReader <- function() {
  reader <- get0("read_parquet_pages", envir = asNamespace("nanoparquet"), inherits = FALSE)
  if (!is.function(reader) || !"file" %in% names(formals(reader))) return(NULL)
  reader
}

studyParquetTailPlan <- function(path) {
  fail <- function(detail) stop("Cannot safely read saved feature Parquet: ", detail,
    " The original file was not changed.", call. = FALSE)
  metadata <- tryCatch(nanoparquet::read_parquet_metadata(path),
    error = function(error) fail("metadata could not be inspected."))
  writer <- metadata$file_meta_data$created_by
  # This repairs the nanoparquet writer's empty-tail bug. Its private header
  # inspector has a fixed small buffer and cannot inspect every valid foreign
  # writer's statistics headers; those files keep the established reader.
  if (is.character(writer) && length(writer) == 1L && !is.na(writer) && nzchar(writer) &&
      !grepl("nanoparquet", tolower(writer), fixed = TRUE)) return(list())
  chunks <- metadata$column_chunks
  required <- c("row_group", "column", "type", "path_in_schema", "codec", "num_values",
    "total_uncompressed_size", "total_compressed_size", "data_page_offset", "dictionary_page_offset")
  if (!is.data.frame(chunks) || !all(required %in% names(chunks))) fail("unsupported metadata schema.")
  if (!is.numeric(chunks$num_values) || anyNA(chunks$num_values) ||
      any(!is.finite(chunks$num_values) | chunks$num_values < 0)) fail("invalid column value counts.")
  timing <- vapply(chunks$path_in_schema, function(value) identical(value, "TIME_TO_EVENT"), logical(1))
  risk <- timing & chunks$type == "BYTE_ARRAY"
  if (anyNA(risk) || !is.numeric(chunks$total_uncompressed_size) ||
      anyNA(chunks$total_uncompressed_size) || any(!is.finite(chunks$total_uncompressed_size))) fail("incomplete timing-column metadata.")
  if (!any(risk)) return(list())
  reader <- studyParquetPageReader()
  if (is.null(reader)) {
    if (any(risk & chunks$total_uncompressed_size > 1024^2)) fail("this nanoparquet installation cannot inspect large timing-column pages; use a compatible updated reader.")
    return(list())
  }
  pages <- tryCatch(reader(path), error = function(error) fail("page headers could not be inspected."))
  columns <- c("row_group", "column", "page_type", "page_header_offset", "data_offset",
    "page_header_length", "uncompressed_page_size", "compressed_page_size", "num_values", "encoding")
  if (!is.data.frame(pages) || !all(columns %in% names(pages))) fail("unsupported page-header schema.")
  counts <- pages$num_values
  dataPage <- pages$page_type %in% c("DATA_PAGE", "DATA_PAGE_V2")
  if (!is.numeric(counts) || anyNA(counts[dataPage]) || any(!is.finite(counts[dataPage]))) fail("incomplete page counts.")
  bad <- which(dataPage & counts < 0)
  if (!length(bad)) return(list())
  size <- file.info(path)$size
  connection <- file(path, "rb")
  on.exit(close(connection), add = TRUE)
  readAt <- function(offset, amount) {
    if (length(offset) != 1L || !is.finite(offset) || offset < 4 || offset != floor(offset) ||
        length(amount) != 1L || !is.finite(amount) || amount < 1 || amount > 4097 ||
        offset + amount > size - 8) fail("page bounds are invalid.")
    seek(connection, where = offset, origin = "start", rw = "read")
    value <- readBin(connection, "raw", n = amount)
    if (length(value) != amount) fail("a page header is truncated.")
    value
  }
  patches <- list()
  for (index in bad) {
    page <- pages[index, , drop = FALSE]
    match <- which(chunks$row_group == page$row_group & chunks$column == page$column)
    if (length(match) != 1L || !risk[[match]]) fail("a negative page count is outside the supported timing column.")
    chunk <- chunks[match, , drop = FALSE]
    same <- which(pages$row_group == page$row_group & pages$column == page$column)
    same <- same[order(pages$page_header_offset[same])]
    earlier <- same[pages$page_header_offset[same] < page$page_header_offset]
    later <- same[pages$page_header_offset[same] >= page$page_header_offset]
    dataPages <- earlier[pages$page_type[earlier] %in% c("DATA_PAGE", "DATA_PAGE_V2")]
    positive <- pages$num_values[dataPages]
    if (!length(dataPages) || sum(positive[positive > 0]) != chunk$num_values ||
        any(pages$page_type[later] != "DATA_PAGE") || any(pages$num_values[later] > 0) ||
        any(pages$uncompressed_page_size[later] != 0) || any(pages$compressed_page_size[later] != 1) ||
        page$page_type != "DATA_PAGE" || page$encoding != "PLAIN" || chunk$codec != "SNAPPY" ||
        page$uncompressed_page_size != 0 || page$compressed_page_size != 1) {
      fail("a negative count is not a verified empty trailing page.")
    }
    starts <- c(chunk$data_page_offset, chunk$dictionary_page_offset)
    starts <- starts[is.finite(starts) & starts >= 4]
    last <- pages[same[[length(same)]], , drop = FALSE]
    if (!length(starts) || last$data_offset + last$compressed_page_size !=
        min(starts) + chunk$total_compressed_size ||
        page$data_offset != page$page_header_offset + page$page_header_length) fail("column offsets are inconsistent.")
    bytes <- readAt(page$page_header_offset, page$page_header_length + 1)
    if (bytes[[length(bytes)]] != as.raw(0)) fail("the trailing Snappy payload is not empty.")
    header <- bytes[-length(bytes)]
    decoded <- tryCatch(studyParquetPageCount(header), error = function(error) fail(conditionMessage(error)))
    if (decoded$type != 0 || decoded$count != page$num_values || decoded$uncompressed != 0 ||
        decoded$compressed != 1 || decoded$encoding != 0 || decoded$definition != 0 || decoded$repetition != 0) {
      fail("the empty-page header does not match inspected metadata.")
    }
    width <- decoded$count_until - decoded$count_from + 1L
    replacement <- as.raw(c(rep(128L, width - 1L), 0L))
    fixed <- header
    fixed[seq.int(decoded$count_from, decoded$count_until)] <- replacement
    verified <- studyParquetPageCount(fixed)
    if (verified$count != 0 || length(fixed) != length(header) ||
        verified$count_from != decoded$count_from || verified$count_until != decoded$count_until) fail("page-header length could not be preserved.")
    patches[[length(patches) + 1L]] <- list(offset = page$page_header_offset + decoded$count_from - 1L,
      before = header[seq.int(decoded$count_from, decoded$count_until)], after = replacement)
  }
  patches
}

readStudyParquet <- function(path, reader = nanoparquet::read_parquet) {
  # The header inspector allocates output vectors. Canonical patient tables
  # bypass it; only aggregate feature formats are eligible.
  eligible <- basename(path) %in% c("data_features.parquet", "selected_features.parquet")
  patches <- if (eligible) studyParquetTailPlan(path) else list()
  if (!length(patches)) return(reader(path))
  scratch <- tempfile("cohortcontrast-parquet-")
  if (!dir.create(scratch, mode = "0700")) stop("Could not create a private Parquet recovery directory.", call. = FALSE)
  on.exit(unlink(scratch, recursive = TRUE, force = TRUE), add = TRUE)
  temporary <- file.path(scratch, "feature.parquet")
  if (!file.copy(path, temporary, copy.mode = FALSE)) stop("Could not create a temporary Parquet recovery copy.", call. = FALSE)
  originalSize <- file.info(path)$size
  connection <- file(temporary, "r+b")
  on.exit(if (!is.null(connection)) try(close(connection), silent = TRUE), add = TRUE, after = FALSE)
  for (patch in patches) {
    seek(connection, where = patch$offset, origin = "start", rw = "read")
    current <- readBin(connection, "raw", n = length(patch$before))
    if (!identical(current, patch$before)) stop("The source Parquet changed during recovery. Reload the study.", call. = FALSE)
    seek(connection, where = patch$offset, origin = "start", rw = "write")
    writeBin(patch$after, connection)
  }
  close(connection)
  connection <- NULL
  if (file.info(temporary)$size != originalSize) stop("Parquet recovery did not preserve the file size.", call. = FALSE)
  reader(temporary)
}

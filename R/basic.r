#' Execute With Memory
#'
#' Execute an HDFql statement, optionally registering an R object as memory.
#'
#' @param script HDFql statement without `FROM MEMORY` or `INTO MEMORY`.
#' @param variable Optional R object to register.
#' @param direction Either `"INTO"` or `"FROM"`.
#' @param suffix Optional additional query text.
#' @param stop.on.error If `TRUE`, stop on execution errors; otherwise return
#'   the native status code.
#' @return The variable for successful `INTO` operations, otherwise invisibly
#'   `NULL`; an error status when `stop.on.error = FALSE`.
#'
#' @keywords internal
execute_with_memory <- function(script, variable = NULL,
  direction = c("INTO", "FROM"), suffix = NULL,
  stop.on.error = TRUE) {

  hql <- hql_connection("wrapper")
  if (!is.null(variable)) {
    direction <- match.arg(toupper(direction), c("INTO", "FROM"))
    status <- hql$hdfql_variable_register(variable)
    if (status != hql$HDFQL_SUCCESS) {
      stop("Failed to register HDFql variable (status ", status, ").",
           call. = FALSE)
    }
    on.exit(hql$hdfql_variable_unregister(variable), add = TRUE)
    number <- hql$hdfql_variable_get_number(variable)
    if (length(number) != 1L || is.na(number) || number < 0) {
      stop("Failed to obtain registered HDFql variable number.", call. = FALSE)
    }
    script <- paste(script, sprintf("%s MEMORY %d", direction, number))
  }
  if (!is.null(suffix)) script <- paste(script, suffix)
  status <- hql$hdfql_execute(script)
  if (status != hql$HDFQL_SUCCESS) {
    if (isTRUE(stop.on.error)) {
      stop(hql$hdfql_error_get_message(), call. = FALSE)
    }
    return(status)
  }
  if (!is.null(variable) && direction == "INTO") return(variable)
  invisible(NULL)
}


#' Value From Cursor
#'
#' Execute a query and collect the default cursor into an R vector.
#' @param script HDFql query.
#' @return An R vector containing the cursor values.
#'
#' @keywords internal
get_cursor_values <- function(script) {
  hql <- hql_connection("wrapper")
  execute_with_memory(script)
  n <- hql$hdfql_cursor_get_count()
  if (length(n) != 1L || is.na(n) || !is.finite(n) || n < 0 || n != floor(n)) {
    stop("Invalid HDFql cursor count.", call. = FALSE)
  }
  dtype <- get_key(hql$hdfql_cursor_get_data_type(), hql_data_types(), TRUE)
  rtype <- dtype_to_rtype(dtype)
  container <- vector(rtype, n)
  cursor <- get_key(dtype, hql_data_cursors())
  if (!is.function(cursor)) {
    stop("No cursor reader for HDFql type ", dtype, call. = FALSE)
  }
  for (i in seq_along(container)) {
    status <- hql$hdfql_cursor_next()
    if (status != hql$HDFQL_SUCCESS) {
      stop("Failed to advance HDFql cursor (status ", status, ").",
        call. = FALSE)
    }
    container[i] <- cursor()
  }
  container
}


#' Get HDF Object Type
#'
#' @param path Path of an object within an HDF file.
#' @return The HDFql object type.
#'
#' @keywords internal
get_object_type <- function(path) {
  out <- execute_with_memory(sprintf('SHOW TYPE "%s"', path), integer(1), "INTO")
  get_key(out, hql_object_types(), TRUE)
}


# Normalize a vendor object type for insertion into HDFql statements.
normalize_hql_object_type <- function(otype) {
  sub("^HDFQL_", "", otype)
}


#' Get HDF Object Data Type
#'
#' @inheritParams get_object_type
#' @param otype Optional HDFql object type.
#' @return The HDFql data type.
#'
#' @keywords internal
get_data_type <- function(path, otype) {
  if (missing(otype)) otype <- get_object_type(path)
  otype <- normalize_hql_object_type(otype)
  out <- execute_with_memory(sprintf('SHOW %s DATA TYPE "%s"', otype, path),
                             integer(1), "INTO")
  get_key(out, hql_data_types(), TRUE)
}


#' Get HDF Object Dimension
#'
#' @inheritParams get_data_type
#' @return The non-padding dimensions reported by HDFql.
#'
#' @keywords internal
get_dimension <- function(path, otype) {
  if (missing(otype)) otype <- get_object_type(path)
  otype <- normalize_hql_object_type(otype)
  if (identical(otype, "ATTRIBUTE")) otype <- ""
  out <- execute_with_memory(sprintf('SHOW %s DIMENSION "%s"', otype, path),
                             integer(32), "INTO")
  # Preserve legacy padding behavior until zero-length dimensions are tested.
  out[out > 0L]
}


#' Get HDF Object Charset
#'
#' @inheritParams get_data_type
#' @return The HDFql character set.
#'
#' @keywords internal
get_charset <- function(path, otype) {
  if (missing(otype)) otype <- get_object_type(path)
  otype <- normalize_hql_object_type(otype)
  out <- execute_with_memory(sprintf('SHOW %s CHARSET "%s"', otype, path),
                             integer(1), "INTO")
  get_key(out, hql_charsets(), TRUE)
}


#' Get HDF Object Size
#'
#' @inheritParams get_data_type
#' @return Size reported by HDFql.
#'
#' @keywords internal
get_size <- function(path, otype) {
  if (missing(otype)) otype <- get_object_type(path)
  otype <- normalize_hql_object_type(otype)
  execute_with_memory(sprintf('SHOW %s SIZE "%s"', otype, path), integer(1), "INTO")
}


#' HDF Data Type to R Type
#'
#' @param dtype HDFql data type name.
#' @return Corresponding R storage type.
#'
#' @keywords internal
dtype_to_rtype <- function(dtype) {
  rtype <- get_key(dtype, hql_Rtypes())
  if (is.null(rtype) || length(rtype) != 1L) {
    stop("No corresponding R class for HDF data type ", dtype, call. = FALSE)
  }
  if (identical(rtype, "integer64") && !requireNamespace("bit64", quietly = TRUE)) {
    stop('Support for ', dtype, ' requires package "bit64".', call. = FALSE)
  }
  rtype
}


#' R Type to HDF Data Type
#'
#' @param rtype R storage type.
#' @param stop.on.error Whether to stop when no mapping is found.
#' @return Preferred HDFql data type or `NULL`.
#'
#' @keywords internal
rtype_to_dtype <- function(rtype, stop.on.error = TRUE) {
  if (identical(rtype, "integer64") && !requireNamespace("bit64", quietly = TRUE)) {
    stop('Support for integer64 requires package "bit64".', call. = FALSE)
  }
  dtype <- get_key(rtype, hql_Rtypes(), TRUE)
  dtype <- dtype[!grepl("VAR.+$|TINY|SMALL|UNSIGNED|FLOAT", dtype)]
  if (is.null(dtype) || !length(dtype)) {
    if (isTRUE(stop.on.error)) {
      stop("No corresponding HDF data type for R class ", rtype, call. = FALSE)
    }
    return(NULL)
  }
  dtype
}


#' Get Data
#'
#' @inheritParams get_data_type
#' @param transpose Whether to permute array dimensions into R order.
#' @param parallel Whether to request HDFql parallel processing.
#' @return An R array.
#'
#' @keywords internal
get_data <- function(path, otype, transpose = TRUE, parallel = FALSE) {
  if (missing(otype)) otype <- get_object_type(path)
  otype <- normalize_hql_object_type(otype)
  dtype <- get_data_type(path, otype)
  if (identical(dtype, "HDFQL_CHAR")) return(get_char_data(path, otype, parallel))
  pre <- if (isTRUE(parallel)) "PARALLEL" else ""
  rtype <- dtype_to_rtype(dtype)
  dims <- get_dimension(path, otype)
  if (!length(dims)) dims <- 1L
  script <- sprintf('SELECT FROM %s %s "%s"', pre, otype, path)
  out <- execute_with_memory(script,
                             array(vector(rtype, prod(dims)), dim = rev(dims)), "INTO")
  if (identical(dims, 1L)) out else if (isTRUE(transpose)) aperm(out) else out
}


#' Get Character Data
#'
#' @inheritParams get_data
#' @return An R character array or vector.
#'
#' @keywords internal
get_char_data <- function(path, otype, parallel = FALSE) {
  pre <- if (isTRUE(parallel)) "PARALLEL" else ""
  total.size <- get_size(path)
  column.length <- get_dimension(path)
  if (identical(column.length, integer(0))) column.length <- 1L
  string.size <- total.size %/% column.length
  dims <- c(column.length, string.size)
  script <- sprintf('SELECT FROM %s %s "%s"', pre, otype, path)
  out <- execute_with_memory(script,
                             array(vector("integer", prod(dims)), dim = rev(dims)), "INTO")
  apply(out, 2, int_to_char)
}


#' HDF Integer Output to Character
#'
#' @param x Integer vector of byte values.
#' @param trim Whether to trim surrounding whitespace.
#' @return Character string.
#'
#' @keywords internal
int_to_char <- function(x, trim = FALSE) {
  y <- tryCatch(rawToChar(as.raw(x)), error = function(e) e)
  if (inherits(y, "error")) {
    warning(conditionMessage(y), call. = FALSE)
    bytes <- readBin(as.raw(x), "raw", length(x))
    bytes[bytes == as.raw(0)] <- as.raw(0x20)
    y <- rawToChar(bytes)
  }
  if (isTRUE(trim)) trimws(y, "both") else y
}

#' Get HDF Attribute Names
#' 
#' @param path Path to the dataset or group.
#' @return Character vector of attribute names.
#'
#' @keywords internal
get_attr_names <- function(path) list_hdf("ATTRIBUTE", path)


#' Set Data
#' 
#' @param x Data to write.
#' @inheritParams get_data
#'
#' @keywords internal
set_data <- function(x, path, otype, transpose = TRUE, parallel = FALSE) {
  if (missing(otype)) otype <- get_object_type(path)
  otype <- normalize_hql_object_type(otype)
  dtype <- get_data_type(path, otype)
  rtype <- typeof(x)
  if (get_key(dtype, hql_Rtypes()) != rtype) {
    stop('Input data is type "', rtype, '" but target location is type "',
         sub("^HDFQL_", "", dtype), '"', call. = FALSE)
  }
  if (identical(rtype, "character")) {
    return(set_char_data(x, path, otype, FALSE, parallel))
  }
  pre <- if (isTRUE(parallel)) "PARALLEL" else ""
  script <- sprintf('INSERT INTO %s %s "%s" VALUES', pre, otype, path)
  if (isTRUE(transpose) && !is.null(dim(x))) {
    execute_with_memory(script, aperm(x), "FROM")
  } else {
    execute_with_memory(script, x, "FROM")
  }
}


#' Set Character Data
#'
#' @inheritParams set_data
#'
#' @keywords internal
set_char_data <- function(x, path, otype, transpose = FALSE, parallel = FALSE) {
  pre <- if (isTRUE(parallel)) "PARALLEL" else ""
  max.string.size <- max(nchar(x))
  x <- format(x, width = max.string.size)
  xint <- apply(sapply(x, charToRaw, USE.NAMES = FALSE), c(1, 2), as.integer)
  script <- sprintf('INSERT INTO %s %s "%s" VALUES', pre, otype, path)
  if (isTRUE(transpose)) {
    execute_with_memory(script, aperm(xint), "FROM")
  } else {
    execute_with_memory(script, xint, "FROM")
  }
}

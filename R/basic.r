#' Execute an HDFql Statement
#'
#' @param script A complete HDFql statement.
#' @param stop.on.error Stop on a non-success status; otherwise return it.
#' @return Invisibly NULL on success, or the native status on failure.
#'
#' @keywords internal
execute_hql <- function(script, stop.on.error = TRUE) {
  hql <- hql_connection("wrapper")
  status <- hql$hdfql_execute(script)
  if (status != hql$HDFQL_SUCCESS) {
    if (isTRUE(stop.on.error)) {
      stop(hql$hdfql_error_get_message(), call. = FALSE)
    }
    return(status)
  }
  invisible(NULL)
}


#' Execute an HDFql Statement with Registered Memory
#'
#' @param script Statement without a FROM/INTO MEMORY clause.
#' @param variable Optional R vector or array to register.
#' @param direction Either INTO (read) or FROM (write).
#' @param suffix Optional trailing statement fragment.
#' @inheritParams execute_hql
#' @return The populated variable for INTO, invisibly NULL for success
#'   otherwise, or the native status on failure if stop.on.error is FALSE.
#'
#' @keywords internal
execute_with_memory <- function(
  script,
  variable = NULL,
  direction = c("INTO", "FROM"),
  suffix = NULL,
  stop.on.error = TRUE
) {
  hql <- hql_connection("wrapper")
  if (!is.null(variable)) {
    direction <- match.arg(direction)
    number <- hql$hdfql_variable_register(variable)
    if (number < 0L) {
      stop(hql$hdfql_error_get_message(), call. = FALSE)
    }
    on.exit(hql$hdfql_variable_unregister(variable), add = TRUE)
    script <- paste(script, sprintf("%s MEMORY %s", direction, number))
  }
  if (!is.null(suffix)) {
    script <- paste(script, suffix)
  }
  status <- hql$hdfql_execute(script)
  if (status != hql$HDFQL_SUCCESS) {
    if (isTRUE(stop.on.error)) {
      stop(hql$hdfql_error_get_message(), call. = FALSE)
    }
    return(status)
  }
  if (!is.null(variable) && direction == "INTO") {
    return(variable)
  }
  invisible(NULL)
}


#' Read Values from an HDFql Cursor
#'
#' @param script Complete HDFql statement producing a cursor.
#' @return Atomic vector for homogeneous results, list for compound results.
#'
#' @keywords internal
get_cursor_values <- function(script) {
  hql <- hql_connection("wrapper")
  execute_hql(script)

  count <- hql$hdfql_cursor_get_count()

  if (
    length(count) != 1L ||
      is.na(count) ||
      count < 0 ||
      count != floor(count) ||
      count > .Machine$integer.max
  ) {
    stop("Invalid HDFql cursor count.", call. = FALSE)
  }

  dtype <- get_key(
    hql$hdfql_cursor_get_data_type(),
    hql_data_types(),
    TRUE
  )

  if (is.null(dtype)) {
    if (count == 0L) {
      return(NULL)
    }
    stop("Unknown HDFql cursor data type.", call. = FALSE)
  }

  if (dtype == "HDFQL_COMPOUND") {
    get_mixed_values(count)
  } else {
    get_like_values(count, dtype)
  }
}


#' @describeIn get_cursor_values Read Homogeneous HDFql Cursor Values
# '
#' @param count Number of cursor elements.
#' @param dtype HDFql data type name.
#' @return Atomic vector.
#'
#' @keywords internal
get_like_values <- function(count, dtype) {
  hql <- hql_connection("wrapper")
  rtype <- dtype_to_rtype(dtype)
  if (rtype == "integer64") {
    out <- bit64::as.integer64(rep(0, count))
  } else {
    out <- vector(rtype, count)
  }
  if (count == 0L) {
    return(out)
  }
  getter <- get_key(dtype, hql_data_cursors())
  if (is.null(getter)) {
    stop(
      "Unsupported HDFql cursor data type: ",
      dtype,
      call. = FALSE
    )
  }
  for (i in seq_len(count)) {
    status <- hql$hdfql_cursor_next()
    if (status != hql$HDFQL_SUCCESS) {
      stop(hql$hdfql_error_get_message(), call. = FALSE)
    }
    out[i] <- getter()
  }
  out
}


#' @describeIn get_cursor_values Read Heterogeneous HDFql Cursor Values
#'
#' @param count Number of cursor elements.
#' @return List of individually typed values.
#'
#' @keywords internal
get_mixed_values <- function(count) {
  hql <- hql_connection("wrapper")
  getters <- hql_data_cursors()
  out <- vector("list", count)

  for (i in seq_len(count)) {
    status <- hql$hdfql_cursor_next()

    if (status != hql$HDFQL_SUCCESS) {
      stop(hql$hdfql_error_get_message(), call. = FALSE)
    }

    dtype <- get_key(
      hql$hdfql_cursor_get_data_type(),
      hql_data_types(),
      TRUE
    )

    if (is.null(dtype)) {
      stop("Unknown HDFql cursor member type.", call. = FALSE)
    }

    getter <- get_key(dtype, getters)

    if (is.null(getter)) {
      stop(
        "Unsupported HDFql cursor member type: ",
        dtype,
        call. = FALSE
      )
    }

    out[[i]] <- getter()
  }

  out
}


#' Convert an HDFql Data Type to an R Storage Type
#'
#' @param dtype HDFql data type name.
#' @return R storage type name.
#'
#' @keywords internal
dtype_to_rtype <- function(dtype) {
  rtype <- get_key(dtype, hql_Rtypes())
  if (is.null(rtype)) {
    stop(
      "No corresponding R type for HDFql data type ",
      dtype,
      call. = FALSE
    )
  }
  rtype
}


#' Convert an R Storage Type to a Default HDFql Data Type
#'
#' @param rtype R storage type name.
#' @param stop.on.error Stop if no mapping is available.
#' @return HDFql data type name, or NULL.
#'
#' @keywords internal
rtype_to_dtype <- function(rtype, stop.on.error = TRUE) {
  defaults <- c(
    integer = "HDFQL_INT",
    double = "HDFQL_DOUBLE",
    integer64 = "HDFQL_BIGINT",
    character = "HDFQL_CHAR"
  )
  if (length(rtype) != 1L || is.na(rtype) || !is.character(rtype)) {
    stop(
      "`rtype` must be one nonmissing character value.",
      call. = FALSE
    )
  }
  dtype <- unname(defaults[rtype])
  if (length(dtype) == 0L || is.na(dtype)) {
    if (isTRUE(stop.on.error)) {
      stop(
        "No corresponding HDFql data type for R type ",
        rtype,
        call. = FALSE
      )
    }
    return(NULL)
  }
  dtype
}


#' Convert HDFql Character Bytes to a String
#'
#' @param x Integer vector of byte values.
#' @param trim Trim leading and trailing whitespace.
#' @return Character scalar.
#'
#' @keywords internal
int_to_char <- function(x, trim = FALSE) {
  if (
    !is.numeric(x) || anyNA(x) || any(x < 0 | x > 255 | x != trunc(x))
  ) {
    stop("`x` must contain byte values from 0 to 255.", call. = FALSE)
  }
  bytes <- as.raw(x)
  # HDFql fixed-width character buffers may contain NUL padding.
  bytes[bytes == as.raw(0L)] <- as.raw(32L)
  value <- rawToChar(bytes)
  if (isTRUE(trim)) trimws(value) else value
}


#' Encode Strings as Fixed-Width HDFql Character Bytes
#'
#' @param x Character vector.
#' @param width Optional byte width, at least the longest encoded string.
#' @return Integer matrix with one string per column.
#'
#' @keywords internal
char_to_int <- function(x, width = NULL) {
  if (!is.character(x) || anyNA(x)) {
    stop(
      "`x` must be a character vector without missing values.",
      call. = FALSE
    )
  }
  encoded <- lapply(enc2utf8(x), charToRaw)
  sizes <- lengths(encoded)
  if (is.null(width)) {
    width <- max(c(0L, sizes))
  }
  if (
    length(width) != 1L ||
      is.na(width) ||
      !is.numeric(width) ||
      width < max(c(0L, sizes)) ||
      width != floor(width)
  ) {
    stop(
      "`width` must accommodate every encoded string.",
      call. = FALSE
    )
  }
  out <- matrix(32L, nrow = as.integer(width), ncol = length(x))
  for (i in seq_along(encoded)) {
    if (sizes[i]) out[seq_len(sizes[i]), i] <- as.integer(encoded[[i]])
  }
  out
}

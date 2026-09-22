## ---------------------------------------------------------------------------
##  har_utils.R
##
##  Thin wrappers around HARr that (a) read HAR / SL4 files, (b) recover the
##  long header descriptions that HARr drops, and (c) turn n-dimensional
##  GEMPACK arrays into tidy data frames with meaningful column names.
##
##  This is the layer that replaces the "copy out of ViewHAR and paste into
##  Excel" step.
## ---------------------------------------------------------------------------

## --- Reading ---------------------------------------------------------------

#' Read a HAR file (base data, updated data, parameter file, .slc, ...)
read_har_file <- function(path, coef_names = FALSE) {
  stopifnot(file.exists(path))
  HARr::read_har(path, useCoefficientsAsNames = coef_names, toLowerCase = TRUE)
}

#' Read a GEMPACK solution file. Returns a list of arrays, one per variable,
#' with a trailing "subtotal" dimension whose last-but-one element is "TOTAL".
read_sl4_file <- function(path) {
  stopifnot(file.exists(path))
  f <- if ("read_SL4" %in% getNamespaceExports("HARr")) {
    HARr::read_SL4
  } else {
    get("read_sl4", envir = asNamespace("HARr"))
  }
  f(path)
}

#' Recover header metadata (type, long name, dimensions) directly from the file.
#'
#' HARr::read_har returns only the data, so the 70-character description that
#' GEMPACK stores alongside each header is lost. This walks the Fortran record
#' structure and pulls it back out. It is deliberately defensive: on any
#' surprise it returns NULL and the app falls back to the dictionary.
har_file_meta <- function(path) {
  tryCatch({
    n <- file.info(path)$size
    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)
    raw_all <- readBin(con, "raw", n = n)
    if (length(raw_all) < 8L) return(NULL)
    ## Compressed HAR files start with 0xFD and are not handled here.
    if (raw_all[1] == as.raw(0xfd)) return(NULL)

    codes <- character(0); types <- character(0)
    descs <- character(0); dims <- character(0)
    i <- 1L; expect_second <- FALSE; total <- length(raw_all)

    safe_chr <- function(r) {
      r[r == as.raw(0x00)] <- as.raw(0x20)
      s <- rawToChar(r)
      s <- iconv(s, from = "latin1", to = "UTF-8", sub = " ")
      trimws(s)
    }

    while (i + 7L <= total) {
      len <- readBin(raw_all[i:(i + 3L)], "integer", size = 4L, endian = "little")
      if (is.na(len) || len <= 0L || (i + 7L + len) > total + 1L) break
      payload <- raw_all[(i + 4L):(i + 3L + len)]

      if (len == 4L && any(payload != as.raw(0x20))) {
        codes <- c(codes, tolower(safe_chr(payload)))
        types <- c(types, NA_character_)
        descs <- c(descs, NA_character_)
        dims  <- c(dims,  NA_character_)
        expect_second <- TRUE
      } else if (expect_second && len >= 84L && length(codes) > 0L) {
        k <- length(codes)
        types[k] <- safe_chr(payload[5:10])
        descs[k] <- safe_chr(payload[11:80])
        nd <- readBin(payload[81:84], "integer", size = 4L, endian = "little")
        if (!is.na(nd) && nd > 0L && (84L + 4L * nd) <= len) {
          dd <- vapply(seq_len(nd), function(j) {
            readBin(payload[(81L + 4L * j):(84L + 4L * j)], "integer",
                    size = 4L, endian = "little")
          }, integer(1))
          dd <- dd[dd > 1L]
          dims[k] <- if (length(dd)) paste(dd, collapse = " x ") else "1"
        }
        expect_second <- FALSE
      } else {
        expect_second <- FALSE
      }
      i <- i + 8L + len
    }
    if (!length(codes)) return(NULL)
    data.frame(code = codes, type = types, file_description = descs,
               file_dims = dims, stringsAsFactors = FALSE)
  }, error = function(e) NULL)
}

## --- Reshaping -------------------------------------------------------------

#' Dimension role names for a header: dictionary first, then the set names
#' stored in the file itself, then generic labels.
dim_roles <- function(x, code) {
  nd <- if (is.null(dim(x))) 1L else length(dim(x))
  roles <- header_info(code)$dims
  if (length(roles) != nd) {
    fromfile <- names(dimnames(x))
    roles <- if (!is.null(fromfile) && length(fromfile) == nd && all(nzchar(fromfile))) {
      toupper(fromfile)
    } else {
      paste0("Dimension ", seq_len(nd))
    }
  }
  make.unique(roles, sep = " ")
}

#' Convert a GEMPACK array into a long data frame.
#'
#' Each dimension becomes two columns: the raw code (as GEMPACK stores it) and
#' a readable name. Value column is named after the header.
har_long <- function(x, code = "", value_name = "Value", pretty = TRUE) {
  if (is.character(x)) {
    return(data.frame(Position = seq_along(x), Code = x,
                      Name = pretty_elems(x), stringsAsFactors = FALSE))
  }
  if (is.null(dim(x))) {
    x <- array(x, dim = length(x),
               dimnames = list(as.character(names(x) %||% seq_along(x))))
  }
  d  <- dim(x)
  dn <- dimnames(x)
  if (is.null(dn)) dn <- vector("list", length(d))
  dn <- lapply(seq_along(d), function(k) {
    if (is.null(dn[[k]])) as.character(seq_len(d[k])) else as.character(dn[[k]])
  })
  roles <- dim_roles(x, code)

  grid <- expand.grid(dn, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
  names(grid) <- roles
  out <- list()
  for (k in seq_along(roles)) {
    out[[roles[k]]] <- grid[[k]]
    if (pretty) out[[paste0(roles[k], " name")]] <- pretty_elems(grid[[k]], roles[k])
  }
  out[[value_name]] <- as.vector(x)
  as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE)
}

#' Cross-tabulate a long data frame into a wide matrix (the "one screen of
#' numbers" view people are used to from ViewHAR).
har_wide <- function(df, row_col, col_col, value_col) {
  m <- tapply(df[[value_col]], list(df[[row_col]], df[[col_col]]), sum)
  m[is.na(m)] <- 0
  as.data.frame.matrix(m)
}

#' Turn a named matrix into a tidy data frame of the top n absolute values.
top_flows <- function(m, n = 20, row_role = "Exporter", col_role = "Importer",
                      value_name = "Value") {
  df <- data.frame(
    r = rep(rownames(m), times = ncol(m)),
    c = rep(colnames(m), each = nrow(m)),
    v = as.vector(m), stringsAsFactors = FALSE
  )
  df <- df[order(-abs(df$v)), , drop = FALSE]
  df <- utils::head(df, n)
  out <- data.frame(
    a = df$r, b = pretty_elems(df$r, row_role),
    d = df$c, e = pretty_elems(df$c, col_role),
    f = df$v, stringsAsFactors = FALSE, check.names = FALSE
  )
  names(out) <- c(row_role, paste0(row_role, " name"),
                  col_role, paste0(col_role, " name"), value_name)
  out
}

## --- Formatting ------------------------------------------------------------

fmt_num <- function(x, digits = 1) {
  formatC(x, format = "f", big.mark = ",", digits = digits)
}

## Safe accessor: returns NULL instead of erroring on a missing header.
gh <- function(d, code) {
  code <- tolower(code)
  if (is.null(d) || is.null(d[[code]])) NULL else d[[code]]
}

## Do all of these headers exist?
has_headers <- function(d, codes) {
  all(vapply(tolower(codes), function(z) !is.null(d[[z]]), logical(1)))
}

## Element names of a set dimension, taken from whichever header is available.
set_elements <- function(d, sets, which = c("reg", "comm", "acts", "endw", "marg")) {
  which <- match.arg(which)
  if (!is.null(sets) && !is.null(sets[[which]])) return(as.character(sets[[which]]))
  ## fall back to dimnames in the data
  src <- switch(which,
                reg  = list(c("vosb", 2), c("pop", 1), c("save", 1)),
                comm = list(c("vosb", 1), c("vdpb", 1)),
                acts = list(c("evfp", 2), c("vdfb", 2)),
                endw = list(c("evfp", 1), c("evfb", 1)),
                marg = list(c("vst", 1), c("vtwr", 1)))
  for (s in src) {
    x <- gh(d, s[[1]])
    if (!is.null(x)) {
      nm <- dimnames(x)[[as.integer(s[[2]])]]
      if (!is.null(nm)) return(as.character(nm))
    }
  }
  character(0)
}

#' Named choice vector for a selectInput: values are codes, labels are readable.
elem_choices <- function(codes, role = "") {
  stats::setNames(codes, sprintf("%s (%s)", pretty_elems(codes, role), codes))
}

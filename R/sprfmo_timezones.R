#' Local meeting times for SPRFMO reference locations
#'
#' Convert a single UTC meeting instant to the local date and time of every
#' reference location in the package CSV. The table is printed and, by default
#' in interactive sessions, copied to the clipboard.
#'
#' @param date A scalar Date or character string in `YYYY-MM-DD` format (UTC).
#' @param time A scalar character string in `HH:MM` format (24-hour UTC).
#' @param clipboard Logical scalar. Copy the table to the clipboard? Defaults
#'   to `interactive()`.
#' @param clipboard_format One of `"auto"`, `"html"`, or `"text"`. Auto attempts
#'   rich HTML on Windows before falling back to tab-separated text. HTML
#'   explicitly requests rich output without fallback. Text requests TSV.
#' @return Invisibly, a two-column data.frame with columns `Location` and
#'   `Local Date & Time`, in reference CSV order.
#' @details
#' All conversions use base R and its active IANA time zone database. Dates
#' and offsets are validated against the UTC instant before output. English
#' date labels are independent of the system locale. No internet access is
#' required. The database version is reported when available. Maintainers
#' review rule changes and notify users when an R or package update is needed.
#'
#' On Windows, HTML is copied as an editable table with bold dates where the
#' local calendar date differs from UTC. TSV is unformatted. Clipboard errors
#' generate a warning and do not invalidate or discard the returned table.
#' Windows is the supported platform; Linux core computations may work but
#' are not officially supported. macOS is unsupported.
#'
#' Historical offsets containing seconds cannot be represented in the output
#' convention and are rejected rather than rounded.
#' @examples
#' sprfmo_timezones("2027-01-20", "20:00", clipboard = FALSE)
#' @export
sprfmo_timezones <- function(date, time, clipboard = interactive(),
                             clipboard_format = c("auto", "html", "text")) {
    if (!is.logical(clipboard) || length(clipboard) != 1L || is.na(clipboard)) {
        stop("clipboard must be TRUE or FALSE.", call. = FALSE)
    }
    clipboard_format <- match.arg(clipboard_format)
    utc <- .parse_utc_datetime(date, time)
    locations <- .read_timezones()
    result <- .convert_timezones(utc, locations)
    table <- result$table
    cat("SPRFMO meeting times\n",
        "UTC reference: ", .format_date(substr(result$utc, 1L, 10L)),
        " at ", substr(result$utc, 12L, 16L), " (UTC+00:00)\n",
        "Time zone database: ", .timezone_db_version(), "\n",
        "Locations processed: ", nrow(table), "\n",
        "Local dates (previous / same / following): ",
        paste(sum(result$day_delta < 0), sum(result$day_delta == 0),
              sum(result$day_delta > 0), sep = " / "), "\n",
        "Validation: PASSED\n\n", sep = "")
    print(table, row.names = FALSE, right = FALSE)
    if (clipboard) {
        tryCatch({
            copied <- .clipboard_write(table, result$date_labels,
                                       result$day_delta != 0, clipboard_format)
            message("Clipboard: ", copied, " table copied successfully.")
        }, error = function(e) {
            warning("Clipboard copy failed: ", conditionMessage(e), call. = FALSE)
        })
    }
    invisible(table)
}

# Internal helpers ------------------------------------------------------------

.read_timezones <- function(path = system.file("extdata", "timezones.csv",
                                                package = "sprfmo", mustWork = TRUE)) {
    x <- utils::read.csv(path, fileEncoding = "UTF-8", colClasses = "character",
                         stringsAsFactors = FALSE, check.names = FALSE)
    if (!identical(names(x), c("location", "timezone")) || !nrow(x) ||
        anyNA(x) || any(!nzchar(trimws(x$location))) ||
        any(!nzchar(trimws(x$timezone))) || anyDuplicated(x$location) ||
        any(x$location != trimws(x$location)) ||
        any(x$timezone != trimws(x$timezone)) ||
        any(grepl("[\r\n\t]", x$location))) {
        stop("Invalid timezones.csv: expected unique, nonempty location and timezone records.",
             call. = FALSE)
    }
    bad <- setdiff(x$timezone, OlsonNames())
    if (length(bad)) {
        stop("Unknown IANA time zone(s): ", paste(bad, collapse = ", "), call. = FALSE)
    }
    x
}

.parse_utc_datetime <- function(date, time) {
    if (inherits(date, "Date")) {
        if (length(date) != 1L || is.na(date) || !is.finite(as.numeric(date)) ||
            as.numeric(date) %% 1 != 0) {
            stop("date must be one valid UTC Date.", call. = FALSE)
        }
        date <- format(date, "%Y-%m-%d")
    }
    if (!is.character(date) || length(date) != 1L || is.na(date) ||
        !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date) || substr(date, 1L, 4L) == "0000") {
        stop("date must be a valid UTC date in YYYY-MM-DD format.", call. = FALSE)
    }
    if (!is.character(time) || length(time) != 1L || is.na(time) ||
        !grepl("^([01][0-9]|2[0-3]):[0-5][0-9]$", time)) {
        stop("time must be a UTC time in HH:MM format (00:00 to 23:59).", call. = FALSE)
    }
    input <- paste0(date, "T", time, ":00")
    utc <- as.POSIXct(input, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
    if (is.na(utc) || !identical(format(utc, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"), input)) {
        stop("Invalid UTC date or time.", call. = FALSE)
    }
    utc
}

.format_date <- function(iso) {
    d <- as.Date(iso, format = "%Y-%m-%d")
    # 1970-01-01 was Thursday; no locale-dependent weekday/month labels.
    weekdays <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")
    months <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
                "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
    paste0(weekdays[(as.numeric(d) + 4) %% 7 + 1], ", ",
           as.integer(substr(iso, 9L, 10L)), " ",
           months[as.integer(substr(iso, 6L, 7L))], " ", substr(iso, 1L, 4L))
}

.convert_timezones <- function(utc, locations) {
    fmt <- "%Y-%m-%dT%H:%M:%S"
    utc_text <- format(utc, format = fmt, tz = "UTC")
    local <- offset <- character(nrow(locations))
    for (i in seq_len(nrow(locations))) {
        zone <- locations$timezone[i]
        local[i] <- format(utc, format = fmt, tz = zone)
        raw_offset <- format(utc, format = "%z", tz = zone)
        if (is.na(local[i]) || is.na(raw_offset) ||
            !grepl("^[+-][0-9]{4}$", raw_offset) ||
            substr(local[i], 18L, 19L) != "00") {
            stop("Cannot represent local time or offset for ", zone, call. = FALSE)
        }
        offset[i] <- paste0(substr(raw_offset, 1L, 3L), ":", substr(raw_offset, 4L, 5L))
        sign <- if (substr(raw_offset, 1L, 1L) == "-") -1 else 1
        hh <- as.integer(substr(raw_offset, 2L, 3L))
        mm <- as.integer(substr(raw_offset, 4L, 5L))
        if (hh > 23L || mm > 59L) stop("Invalid UTC offset for ", zone, call. = FALSE)
        seconds <- sign * (3600 * hh + 60 * mm)
        # Interpret the local wall clock as UTC solely for arithmetic validation.
        # Do not parse in the local zone: repeated DST hours are ambiguous.
        wall <- as.POSIXct(local[i], format = fmt, tz = "UTC")
        if (is.na(wall) || !isTRUE(as.numeric(wall) - seconds == as.numeric(utc))) {
            stop("Displayed offset validation failed for ", zone, call. = FALSE)
        }
    }
    iso <- substr(local, 1L, 10L)
    labels <- .format_date(iso)
    day_delta <- as.integer(as.Date(iso) - as.Date(substr(utc_text, 1L, 10L)))
    display <- paste0(labels, " at ", substr(local, 12L, 16L),
                      " (UTC", sub("^-", "\u2212", offset), ")")
    table <- data.frame(Location = locations$location,
                        `Local Date & Time` = display, check.names = FALSE,
                        stringsAsFactors = FALSE)
    if (!identical(table$Location, locations$location) || anyNA(table) ||
        anyNA(day_delta) || nrow(table) != nrow(locations)) {
        stop("Output completeness validation failed.", call. = FALSE)
    }
    list(table = table, utc = utc_text, date_labels = labels, day_delta = day_delta)
}

.html_escape <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    gsub('"', "&quot;", x, fixed = TRUE)
}

.table_html <- function(table, labels, highlight) {
    dates <- .html_escape(labels)
    dates[highlight] <- paste0("<strong>", dates[highlight], "</strong>")
    rest <- substring(table[[2L]], nchar(labels) + 1L)
    cell <- 'style="border:1px solid #808080;padding:4pt;text-align:left;"'
    rows <- paste0("<tr><td ", cell, ">", .html_escape(table[[1L]]),
                   "</td><td ", cell, ">", dates, .html_escape(rest), "</td></tr>")
    paste0('<table style="border-collapse:collapse;">',
           "<thead><tr><th ", cell, ">Location</th><th ", cell,
           ">Local Date &amp; Time</th></tr></thead><tbody>",
           paste(rows, collapse = ""), "</tbody></table>")
}

.table_tsv <- function(table) {
    paste(c(paste(names(table), collapse = "\t"),
            paste(table[[1L]], table[[2L]], sep = "\t")), collapse = "\r\n")
}

.clipboard_write <- function(table, labels, highlight, format) {
    tsv <- .table_tsv(table)
    if (format != "text") {
        err <- tryCatch({
            .clipboard_write_html_windows(.table_html(table, labels, highlight), tsv)
            NULL
        }, error = function(e) e)
        if (is.null(err)) return("HTML")
        if (format == "html") stop(conditionMessage(err), call. = FALSE)
        message("Rich HTML unavailable (", conditionMessage(err), "); trying TSV.")
    }
    if (.Platform$OS.type != "windows") {
        stop("Clipboard support is currently limited to Windows.", call. = FALSE)
    }
    if (!isTRUE(utils::writeClipboard(enc2utf8(tsv), format = 13L))) {
        stop("Windows text clipboard write failed.", call. = FALSE)
    }
    "TSV"
}

# CF_HTML offsets are UTF-8 byte positions, not character positions.
.cf_html <- function(fragment) {
    prefix <- '<html><head><meta charset="utf-8"></head><body><!--StartFragment-->'
    suffix <- '<!--EndFragment--></body></html>'
    header <- paste0("Version:1.0\r\nStartHTML:%010d\r\nEndHTML:%010d\r\n",
                     "StartFragment:%010d\r\nEndFragment:%010d\r\n")
    bytes <- function(x) nchar(enc2utf8(x), type = "bytes")
    start <- bytes(sprintf(header, 0L, 0L, 0L, 0L))
    start_fragment <- start + bytes(prefix)
    end_fragment <- start_fragment + bytes(fragment)
    end <- end_fragment + bytes(suffix)
    enc2utf8(paste0(sprintf(header, start, end, start_fragment, end_fragment),
                   prefix, fragment, suffix))
}

.clipboard_write_html_windows <- function(html, tsv) {
    if (.Platform$OS.type != "windows") {
        stop("Rich HTML clipboard is supported only on Windows.", call. = FALSE)
    }
    powershell <- Sys.which("powershell.exe")
    if (!nzchar(powershell)) stop("Windows PowerShell was not found.", call. = FALSE)
    files <- vapply(c(".ps1", ".html", ".txt"), function(ext) tempfile(fileext = ext),
                    character(1), USE.NAMES = FALSE)
    on.exit(unlink(files), add = TRUE)
    writeBin(charToRaw(.cf_html(html)), files[2L])
    writeBin(charToRaw(enc2utf8(tsv)), files[3L])
    script <- c(
        'param([string]$HtmlPath, [string]$TextPath)',
        '$ErrorActionPreference = "Stop"',
        'Add-Type -AssemblyName System.Windows.Forms',
        '$html = [IO.File]::ReadAllText($HtmlPath, [Text.Encoding]::UTF8)',
        '$text = [IO.File]::ReadAllText($TextPath, [Text.Encoding]::UTF8)',
        '$data = New-Object System.Windows.Forms.DataObject',
        '$data.SetData([System.Windows.Forms.DataFormats]::Html, $false, $html)',
        '$data.SetData([System.Windows.Forms.DataFormats]::UnicodeText, $false, $text)',
        '[System.Windows.Forms.Clipboard]::SetDataObject($data, $true, 5, 100)',
        'if (-not [System.Windows.Forms.Clipboard]::ContainsData([System.Windows.Forms.DataFormats]::Html)) { throw "HTML clipboard verification failed" }'
    )
    writeLines(script, files[1L], useBytes = TRUE)
    output <- suppressWarnings(system2(powershell,
        c("-NoProfile", "-NonInteractive", "-STA", "-File",
          shQuote(files[1L], type = "cmd"), shQuote(files[2L], type = "cmd"),
          shQuote(files[3L], type = "cmd")), stdout = TRUE, stderr = TRUE))
    status <- attr(output, "status")
    if (!is.null(status) && status != 0L) {
        stop("PowerShell clipboard error: ", paste(output, collapse = " "), call. = FALSE)
    }
    invisible(TRUE)
}

.timezone_db_version <- function() {
    version <- attr(OlsonNames(), "Version", exact = TRUE)
    if (is.null(version) || !length(version) || is.na(version[1L])) {
        return("unknown (active R database)")
    }
    as.character(version[1L])
}

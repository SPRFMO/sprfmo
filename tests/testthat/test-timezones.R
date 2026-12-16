test_that("all reference locations are converted in CSV order", {
    locations <- sprfmo:::.read_timezones()
    x <- sprfmo_timezones("2026-12-15", "12:00", clipboard = FALSE)
    expect_identical(names(x), c("Location", "Local Date & Time"))
    expect_identical(x$Location, locations$location)
    expect_equal(nrow(x), 21L)
    expected <- c(
        "Tue, 15 Dec 2026 at 02:00 (UTC\u221210:00)",
        "Tue, 15 Dec 2026 at 02:00 (UTC\u221210:00)",
        "Tue, 15 Dec 2026 at 04:00 (UTC\u221208:00)",
        "Tue, 15 Dec 2026 at 06:00 (UTC\u221206:00)",
        "Tue, 15 Dec 2026 at 07:00 (UTC\u221205:00)",
        "Tue, 15 Dec 2026 at 07:00 (UTC\u221205:00)",
        "Tue, 15 Dec 2026 at 07:00 (UTC\u221205:00)",
        "Tue, 15 Dec 2026 at 07:00 (UTC\u221205:00)",
        "Tue, 15 Dec 2026 at 07:00 (UTC\u221205:00)",
        "Tue, 15 Dec 2026 at 09:00 (UTC\u221203:00)",
        "Tue, 15 Dec 2026 at 08:00 (UTC\u221204:00)",
        "Tue, 15 Dec 2026 at 12:00 (UTC+00:00)",
        "Tue, 15 Dec 2026 at 12:00 (UTC+00:00)",
        "Tue, 15 Dec 2026 at 13:00 (UTC+01:00)",
        "Tue, 15 Dec 2026 at 15:00 (UTC+03:00)",
        "Tue, 15 Dec 2026 at 20:00 (UTC+08:00)",
        "Tue, 15 Dec 2026 at 20:00 (UTC+08:00)",
        "Tue, 15 Dec 2026 at 21:00 (UTC+09:00)",
        "Tue, 15 Dec 2026 at 23:00 (UTC+11:00)",
        "Tue, 15 Dec 2026 at 23:00 (UTC+11:00)",
        "Wed, 16 Dec 2026 at 01:00 (UTC+13:00)"
    )
    expect_equal(x[[2]], expected)
})

test_that("seasonal offsets and date boundaries are handled", {
    x <- sprfmo_timezones(as.Date("2026-07-01"), "00:00", clipboard = FALSE)
    get <- function(name) x[[2]][match(name, x$Location)]
    expect_equal(get("Seattle, USA"), "Tue, 30 Jun 2026 at 17:00 (UTC\u221207:00)")
    expect_equal(get("Brussels, Belgium"), "Wed, 1 Jul 2026 at 02:00 (UTC+02:00)")
    expect_equal(get("Wellington, New Zealand"), "Wed, 1 Jul 2026 at 12:00 (UTC+12:00)")
    a <- sprfmo_timezones("2026-11-01", "08:30", clipboard = FALSE)
    b <- sprfmo_timezones("2026-11-01", "09:30", clipboard = FALSE)
    expect_match(a[[2]][3], "01:30 (UTC\u221207:00)", fixed = TRUE)
    expect_match(b[[2]][3], "01:30 (UTC\u221208:00)", fixed = TRUE)
})

test_that("invalid inputs fail and fractional offsets are retained", {
    for (date in c("2026-02-29", "2026-13-01", "2026-1-01", "01/01/2026")) {
        expect_error(sprfmo_timezones(date, "12:00", clipboard = FALSE), "date")
    }
    for (time in c("24:00", "12:60", "2:00", "12:00 UTC")) {
        expect_error(sprfmo_timezones("2026-01-01", time, clipboard = FALSE), "time")
    }
    expect_error(sprfmo_timezones("2026-01-01", "12:00", clipboard = NA), "clipboard")
    utc <- sprfmo:::.parse_utc_datetime("2026-01-01", "00:00")
    locations <- data.frame(location = "Kathmandu", timezone = "Asia/Kathmandu")
    expect_equal(sprfmo:::.convert_timezones(utc, locations)$table[[2]],
                 "Thu, 1 Jan 2026 at 05:45 (UTC+05:45)")
})

test_that("system time zone does not change results", {
    old <- Sys.getenv("TZ", unset = NA_character_)
    on.exit(if (is.na(old)) Sys.unsetenv("TZ") else Sys.setenv(TZ = old))
    Sys.setenv(TZ = "Pacific/Auckland")
    a <- sprfmo_timezones("2027-01-20", "20:00", clipboard = FALSE)
    Sys.setenv(TZ = "America/Lima")
    b <- sprfmo_timezones("2027-01-20", "20:00", clipboard = FALSE)
    expect_identical(a, b)
})

test_that("HTML contains escaped cells and bold changed dates; CF_HTML uses byte offsets", {
    table <- data.frame(Location = "Cura\u00e7ao & test", `Local Date & Time` =
        "Thu, 21 Jan 2027 at 04:00 (UTC+08:00)", check.names = FALSE)
    html <- sprfmo:::.table_html(table, "Thu, 21 Jan 2027", TRUE)
    expect_match(html, "<strong>Thu, 21 Jan 2027</strong>", fixed = TRUE)
    expect_match(html, "Cura\u00e7ao &amp; test", fixed = TRUE)
    cf <- sprfmo:::.cf_html(html)
    # Extract the header independently of regular expressions across lines.
    lines <- strsplit(cf, "\r\n", fixed = TRUE)[[1]]
    get <- function(key) as.integer(sub(paste0(key, ":"), "", lines[startsWith(lines, paste0(key, ":"))]))
    raw <- charToRaw(enc2utf8(cf))
    expect_equal(get("EndHTML"), length(raw))
    expect_equal(rawToChar(raw[(get("StartFragment") + 1L):get("EndFragment")]), enc2utf8(html))
    expect_match(sprfmo:::.table_tsv(table), "Location\tLocal Date & Time", fixed = TRUE)
})

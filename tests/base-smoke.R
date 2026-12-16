library(sprfmo)
x <- sprfmo_timezones("2026-12-15", "12:00", clipboard = FALSE)
stopifnot(nrow(x) == 21L, identical(names(x), c("Location", "Local Date & Time")),
          identical(x[[2]][1L], x[[2]][2L]),
          grepl("02:00", x[[2]][1L], fixed = TRUE),
          grepl("Wed, 16 Dec 2026 at 01:00", x[[2]][21L], fixed = TRUE))

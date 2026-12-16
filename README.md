# sprfmo

An R toolbox for scientific, technical and administrative workflows at SPRFMO.

## Development setup

This is a source skeleton, not an installed package or a CRAN-ready release.
Complete the placeholder authorship and licence in DESCRIPTION and LICENSE.
Open R in the `sprfmo` directory and run:

```r
install.packages(c("roxygen2", "testthat", "devtools"))
roxygen2::roxygenise()
devtools::test()
devtools::check()
devtools::install()
```

NAMESPACE and man/ are deliberately absent from the source delivery; roxygen2
creates them locally. Merge the files into an existing repository if applicable,
retaining its existing metadata, functions and documentation.

## Secretariat installation

A maintainer should generate NAMESPACE and documentation and build a Windows
binary package (or a source tarball). End users do not need roxygen2, devtools,
or testthat. For a Windows binary supplied by the maintainer:

```r
install.packages(file.choose(), repos = NULL, type = "win.binary")
```

Select the built Windows binary ZIP, not the source skeleton ZIP.

## Meeting times

```r
library(sprfmo)
sprfmo_timezones("2027-01-20", "20:00")
```

Enter date and time in UTC, not local time. In an interactive R session the
function prints a validated two-column table and attempts to copy an editable
HTML table to the Windows clipboard. Paste into Word with Ctrl+V (choose Keep
Source Formatting if necessary). Dates differing from the UTC date are bold in
HTML. If HTML fails, automatic mode attempts tab-separated text instead; this
can be pasted into Excel or converted to a Word table. Explicit `html` mode
warns on failure without a TSV fallback. The data frame is always returned
invisibly after successful time calculations, even if clipboard access fails.

```r
x <- sprfmo_timezones("2027-01-20", "20:00", clipboard = FALSE)
sprfmo_timezones("2027-01-20", "20:00", clipboard_format = "text")
```

Windows is the supported platform. Linux core calculations may work but are
untested and rich clipboard is not supported. macOS is unsupported. Rich
clipboard requires Windows PowerShell, .NET Windows Forms and a desktop
clipboard; institutional execution policies may block the helper. No policy
is bypassed. Test manually in Word before relying on rich paste:

1. Run the example in an interactive Windows R session.
2. Confirm the HTML success message and paste into Word.
3. Verify editable cells, 21 rows plus header, Unicode characters, and bold dates.
4. Verify TSV mode and `clipboard = FALSE` separately.

## Reference data and maintenance

`inst/extdata/timezones.csv` is the authoritative *package* list of reference
locations and IANA identifiers, pending Secretariat review. Its order is the
invitation order. It does not encode offsets or daylight saving rules.

The function uses base R's active time zone database, and reports its version
when R exposes it. No third-party R packages are required at runtime.
Maintainers should monitor https://www.iana.org/time-zones, review changes
relevant to SPRFMO, and notify users when an R update is necessary. A new
sprfmo release alone does not update R's database. No online check takes place.
The reference CSV remains version-controlled and can be updated in a package release.

Runtime validation detects inconsistent conversions and output, not wrong
reference-location mappings or outdated time zone legislation. An independent
review of the CSV and known date/offset examples is recommended.

## Scope

The initial version implements only sprfmo_timezones(). Quarto invitations and
calendar files are future work. Roxygen documentation and helpers are kept in a
single implementation file. Tests are separate.

## Verification status

The source was prepared without an R or Windows runtime. R tests, roxygenisation,
package checks and actual Windows/Word clipboard behaviour must be verified
locally before operational use.

# Collaborative Writing & Review with Google Docs and {trackdown}

## Overview

Stock assessment reports are rarely written by a single analyst in
isolation. Drafting and reviewing an assessment typically involves
multiple co-authors, working group members, and regional or
international reviewers who rely on **Suggesting Mode / Track Changes**
and inline comments.

While `asar` manages code, dynamic model quantities, accessibility
tagging, and rendering through **Quarto** and **Git**, asking every
co-author or reviewer to edit `.qmd` source files via Git pull
requests—or manually copying text edits out of a static PDF—creates
significant friction.

The [`trackdown`](https://claudiozandonella.github.io/trackdown/) R
package bridges this gap by connecting local Quarto (`.qmd`) files to
**Google Docs** via Google Drive:

- **Code and report assembly stay local in Git** (managed by the lead
  assessment analyst).
- **Narrative text is pushed to Google Docs** where collaborators can
  write, comment, and suggest edits in real time.
- **Accepted text changes are pulled straight back into your `.qmd`
  files** with a single R command, preserving YAML headers, code chunks,
  and inline R expressions.

------------------------------------------------------------------------

## Why `asar`’s Modular Design Fits `trackdown`

In a single-file Quarto report, uploading the document to Google Docs
risks exposing complex YAML metadata, LaTeX headers, and dozens of
figure and table chunks to accidental edits.

When you run
[`asar::create_template()`](nmfs-ost.github.io/asar/reference/create_template.md),
your `report/` directory **separates structural/code files from
narrative sections**:

| File Category in `report/` | Examples | Upload to Google Docs? | Why? |
|:---|:---|:---|:---|
| **Master Skeleton & Setup** | `*_skeleton.qmd`, `preamble.R`, `support_files/`, `report_glossary.tex` | **No (Keep local)** | Contains YAML, LaTeX formatting, parameter unpacking, and [`knitr::knit_child()`](https://rdrr.io/pkg/knitr/man/knit_child.html) calls. |
| **Auto-Generated Tables & Figures** | `08_figures.qmd`, `09_tables.qmd` (or regional equivalents) | **No (Keep local)** | Populated programmatically from `.rda` files via [`create_figures_doc()`](nmfs-ost.github.io/asar/reference/create_figures_doc.md) and [`create_tables_doc()`](nmfs-ost.github.io/asar/reference/create_tables_doc.md). |
| **Bibliography** | `07_references.qmd`, `bibliography_files/` | **No (Keep local)** | Managed automatically via BibTeX citations (`@author_year`). |
| **Narrative Report Sections** | `01_executive_summary.qmd`, `02_introduction.qmd`, `03_data.qmd`, `04a`–`04e`, `05_discussion.qmd`, `06_acknowledgments.qmd` | **Yes (Sync via `trackdown`)** | Primarily Markdown prose where co-authors draft and review text. |

------------------------------------------------------------------------

## Prerequisites & Google Drive Setup

Install the Quarto-capable version of `trackdown` (`>= 1.4.0` from
GitHub, as the older CRAN `1.1.1` release predates `.qmd` support):

``` r

remotes::install_github("ClaudioZandonella/trackdown")
library(googledrive)
library(trackdown)
```

### Windows UTF-8 Locale Setup (`.Rprofile`)

On Windows, `trackdown` relies on R’s native locale encoding
(`native.enc`) when downloading and restoring plain-text exports from
Google Docs. If your Windows R session’s `LC_CTYPE` locale is not set to
UTF-8, `trackdown::download_file()` can fail to decode the downloaded
file and overwrite your local `.qmd` with an empty/blank file.

Before running `trackdown` on Windows, add a `.Rprofile` file to your
project root directory containing:

``` r

file.create(".Rprofile")

writeLines(
  'if (.Platform$OS.type == "windows") {
  Sys.setlocale("LC_CTYPE", ".UTF-8")
}',
  ".Rprofile"
)
```

Restart your R session (or run `Sys.setlocale("LC_CTYPE", ".UTF-8")`
directly in the console) so UTF-8 encoding is active before uploading or
downloading files.

### Avoiding the “Google hasn’t verified this app” OAuth Warning

Starting in `trackdown` v1.3.0, the package uses its own developer OAuth
client (`trackdown.rpackage@gmail.com`) by default so it can request the
Google Docs API scope required by `rich_text = TRUE`. Because that
academic client has not gone through Google’s commercial app
verification audit, Google displays a **“Google hasn’t verified this
app”** warning on first login (and institutional accounts such as
`@noaa.gov` should avoid authorizing unverified third-party apps).

You have two ways to handle authentication:

1.  **Recommended for NOAA / institutional accounts (Verified Posit
    OAuth via `googledrive`):** When
    [`library(trackdown)`](https://rdrr.io/r/base/library.html) loads,
    its `.onLoad()` hook automatically overrides `googledrive`’s OAuth
    client with `trackdown`’s unverified client. To restore Posit’s
    **Google-verified Tidyverse OAuth client**, call
    `googledrive::drive_auth_configure(client = NULL)` *after* loading
    `trackdown`, authenticate with
    [`googledrive::drive_auth()`](https://googledrive.tidyverse.org/reference/drive_auth.html),
    and set **`rich_text = FALSE`** in `upload_file()` / `update_file()`
    (**`hide_code = TRUE` and `path_output` still work in full**):

    ``` r

    library(googledrive)
    library(trackdown)

    # 1. Reset googledrive's OAuth client after library(trackdown) overrides it
    googledrive::drive_auth_configure(client = NULL)

    # 2. Authenticate with Posit's Google-verified Tidyverse OAuth client
    googledrive::drive_auth()
    ```

    *(Tip: If
    [`drive_auth()`](https://googledrive.tidyverse.org/reference/drive_auth.html)
    ever fails with `Auto-refreshing stale OAuth token` /
    `invalid_grant` (`401 Unauthorized`) from an expired cached token,
    clear the local `gargle` cache once via
    `unlink(gargle::gargle_oauth_cache(), recursive = TRUE)` and re-run
    [`googledrive::drive_auth()`](https://googledrive.tidyverse.org/reference/drive_auth.html).)*

2.  **If you want `rich_text = TRUE` syntax highlighting:**

    - **Personal Google account:** Click
      **`Go to Trackdown R Package (unsafe)`** on the warning screen to
      authorize your own Drive/Docs access, **or**
    - **Custom Google Cloud OAuth app:** Create your own OAuth Desktop
      client in Google Cloud Console (with Google Drive API and Google
      Docs API enabled) and register it via
      `trackdown::trackdown_auth_configure(path = "path/to/client_secret.json")`.

### Choosing Between NOAA Shared Drives and Standard Google Drive Folders

- **Internal NOAA Fisheries teams:** Pass
  `shared_drive = "Your Shared Drive Name"` to store drafts inside a
  NOAA Google Workspace Shared Drive owned by your team rather than an
  individual account.
- **External or international working group collaborators:** Some NOAA
  Shared Drives restrict external sharing outside `@noaa.gov`. When
  collaborating with external state, academic, or international working
  group partners (e.g., RFMO working groups), create a dedicated shared
  folder in a drive space accessible to external accounts and omit
  `shared_drive`.

------------------------------------------------------------------------

## Step-by-Step Collaborative Workflow using {trackdown}

For this example we will be using the USWC Petrale Sole report
(“sar_USWC_Petrale_sole_skeleton.qmd”) that is included in the `asar`
package. To generate the report initially run the following code:

``` r

output <- stockplotr::convert_output(
  file = system.file("extdata", "Report.sso", package = "asar"),
  model = "ss3",
  save_dir = here::here("readme_output.rda"))

asar::create_template(
  format = "pdf",
  office = "NWFSC",
  region = "U.S. West Coast",
  species = "Petrale sole",
  spp_latin = "Eopsetta jordani",
  year = 2023,
  authors = c("Ian G. Taylor"="NWFSC", "Vladlena Gertseva"="NWFSC", "Nick Tolimieri"="NWFSC"),
  include_affiliation = TRUE,
  simple_affiliation = FALSE,
  custom_params = c("nf" = "North fleet", "sf" = "South fleet"),
  model_results = here::here("readme_output.rda")
)
```

### 1. Render a Baseline Report Locally First

Before uploading your narrative `.qmd` sections for review, render your
`asar` skeleton locally once so you have an up-to-date PDF showing all
evaluated inline R quantities, formatted [gt](https://gt.rstudio.com)
tables, and figures:

``` r

quarto::quarto_render("report/sar_USWC_Petrale_sole_skeleton.qmd")
```

> **Note**
>
> If you have your own report, replace the quarto document name in the
> following code with the name of your report’s quarto file.

Why do we need to render first? In Google Docs, inline R expressions
appear as raw code (e.g., `` `r round(SBend, 0)` ``). Uploading the
compiled PDF alongside your Google Docs via `path_output` lets reviewers
read the exact evaluated numbers, tables, and plots side-by-side while
editing the narrative!

### 2. Batch-Upload Narrative `.qmd` Sections to Google Drive

Select only the narrative child `.qmd` files (excluding the skeleton,
tables, figures, and references files) and upload them to a target Drive
folder (`gpath`).

Note that `gpath` is relative to the root of your **My Drive** (or the
root of `shared_drive` if specified)—so
`"Assessments/2026_Stock_Assessment_Draft"` points to
`My Drive/Assessments/2026_Stock_Assessment_Draft` and creates any
missing folders automatically. To use an existing folder already shared
with collaborators, set `gpath` to that folder’s path from the root of
your Drive:

``` r

library(trackdown)
library(purrr)

report_dir <- "report"
# Path relative to "My Drive/" (or relative to `shared_drive` root); created if missing
gdrive_folder <- "Assessments/2026_Stock_Assessment_Draft"
rendered_pdf <- file.path(report_dir, "Petrale_sole_SAR_2023.pdf")

# Identify narrative child .qmd files (exclude skeleton, tables, figures, references)
all_qmds <- list.files(report_dir, pattern = "\\.qmd$", full.names = TRUE)
narrative_qmds <- all_qmds[
  !grepl("(_skeleton|tables|figures|references|load_tables)\\.qmd$", all_qmds)
]

# Reset googledrive's OAuth client (overridden by library(trackdown)) and sign in
googledrive::drive_auth_configure(client = NULL)
googledrive::drive_auth()

# Upload each narrative section to Google Docs
walk(narrative_qmds, function(qmd_file) {
  upload_file(
    file        = qmd_file,
    gpath       = gdrive_folder,
    hide_code   = TRUE,  # Replaces R code chunks with safe [[chunk-...]] placeholders
    rich_text   = FALSE, # Keep FALSE when using googledrive::drive_auth() (avoids unverified-app prompt)
    # Attach the compiled PDF once alongside the Executive Summary for easy reference
    # shared_drive = "Your_NOAA_Shared_Drive", # Uncomment if using a Shared Drive
    path_output = if (grepl("executive_summary|01_summary", qmd_file)) rendered_pdf else NULL
  )
})
```

#### What `hide_code = TRUE` and `rich_text = TRUE` Do

- **`hide_code = TRUE`:** Strips any multi-line R code chunks (such as
  Executive Summary table/figure setup chunks) out of the Google Doc and
  replaces them with compact placeholders (`[[chunk-...]]`). When you
  later download the file, `trackdown` automatically restores the
  original code chunks intact.
- **`rich_text = TRUE`:** Color-highlights structural Markdown/Quarto
  tokens—including headings with `{#sec-...}` labels, cross-references
  (`@fig-...`, `@tbl-...`), citations (`@methot_2013`), and inline R
  expressions (`` `r ...` ``)—so reviewers visually recognize elements
  they should not delete or alter.

### 3. Share Reviewer Guidelines with Co-Authors

Share the Google Drive folder link with your co-authors and ask them to
use **Suggesting Mode** in Google Docs. Feel free to paste the template
note below into an email or at the top of your Drive folder:

> **Reviewer Quick Guide for Google Docs Drafts**
>
> 1.  Please use **Suggesting** mode (top-right pencil icon in Google
>     Docs) and Comments rather than editing directly, and
>     **Resolve/Accept** agreed-upon changes before the deadline.
> 2.  Open the **compiled PDF** in this same Google Drive folder
>     side-by-side to view all rendered figures, tables, and evaluated
>     numbers.
> 3.  **Do not edit or delete highlighted code/tags**, including:
>     - Section labels in curly braces: `{#sec-intro}`
>     - Inline R code in backticks: `` `r SBend` `` *(if a number looks
>       wrong, leave a comment rather than typing a static number over
>       it!)*
>     - Cross-references and citations starting with `@`:
>       `@fig-biomass`, `@tbl-catch`, `@methot_2013`
>     - Chunk placeholders in double brackets: `[[chunk-...]]`

### 4. Commit Locally, Pull Edits Back, and Inspect `git diff`

Once co-authors finish reviewing and the lead analyst accepts/resolves
suggestions in Google Docs:

1.  **Always commit your current local `.qmd` files to Git first.** That
    way, `git diff` gives you a line-by-line audit of every change
    pulled down from Google Docs, and `git checkout -- <file>` can undo
    anything instantly if needed.
2.  Run `trackdown::download_file()` across your sections and re-render
    the report:

``` r

# 1. Make sure your local Git working tree is clean before pulling!
# (In terminal: git status && git commit -am "Snapshot before pulling Google Docs edits")

# 2. Download updated prose back into report/*.qmd (code chunks restore automatically)
walk(narrative_qmds, function(qmd_file) {
  download_file(
    file  = qmd_file,
    # shared_drive = "Your_NOAA_Shared_Drive",
    gpath = gdrive_folder
  )
})

# 3. Inspect `git diff` in RStudio / Positron / terminal to verify no @fig-/@tbl-
#    or {#sec-} labels were accidentally modified, then render the updated report!
quarto::quarto_render("report/sar_USWC_Petrale_sole_skeleton.qmd")
```

### 5. Pushing Updated Model Numbers Mid-Review (`update_file()`)

If you re-run your assessment model during the writing process:

1.  First run `download_file()` (Step 4) so you don’t overwrite prose
    edits your co-authors already made in Google Docs!
2.  Re-run
    [`stockplotr::convert_output()`](https://rdrr.io/pkg/stockplotr/man/convert_output.html),
    regenerate any updated `.rda` tables/figures, and render a fresh PDF
    locally via
    [`quarto::quarto_render()`](https://quarto-dev.github.io/quarto-r/reference/quarto_render.html).
3.  Push the refreshed `.qmd` files and newly rendered PDF back up to
    Google Drive using `update_file()`:

``` r

walk(narrative_qmds, function(qmd_file) {
  update_file(
    file        = qmd_file,
    gpath       = gdrive_folder,
    hide_code   = TRUE,
    rich_text   = FALSE,
    # shared_drive = "Your_NOAA_Shared_Drive",
    path_output = if (grepl("executive_summary|01_summary", qmd_file)) rendered_pdf else NULL
  )
})
```

------------------------------------------------------------------------

## Troubleshooting & Edge Cases

### Why are my downloaded `.qmd` files blank/empty on Windows?

If `trackdown::download_file()` produces blank `.qmd` files on Windows,
your R session’s character locale is not set to UTF-8. Restore your
files via `git checkout -- report/*.qmd`, add the `.Rprofile` snippet
from **Windows UTF-8 Locale Setup**
(`Sys.setlocale("LC_CTYPE", ".UTF-8")`), restart R, and run
`download_file()` again.

### What if I run `asar::rerender_skeleton()` or add a new section?

[`rerender_skeleton()`](nmfs-ost.github.io/asar/reference/rerender_skeleton.md)
updates your master `*_skeleton.qmd` file (such as authors, year, YAML
parameters, or section order) without overwriting the prose inside your
existing child `.qmd` files, so your existing Google Docs stay linked as
long as child filenames are unchanged. If you add a new child `.qmd`
section (via `new_section` in
[`rerender_skeleton()`](nmfs-ost.github.io/asar/reference/rerender_skeleton.md)
or [`add_section()`](nmfs-ost.github.io/asar/reference/add_section.md)),
simply run `trackdown::upload_file()` once for that new `.qmd` file and
re-run the `narrative_qmds` file-listing step so future
`download_file()` and `update_file()` calls include it.

### What if external reviewers cannot access Google Docs at all?

If a review panel requires an offline Microsoft Word (`.docx`) file for
Track Changes, you have two options:

1.  **Convert the rendered PDF to Word:** Open your compiled `asar` PDF
    directly in Microsoft Word (*File → Open*) or export it via Adobe
    Acrobat (*Export a PDF → Microsoft Word*), then fold accepted text
    edits back into your local `.qmd` files.
2.  **Render a temporary `.docx` draft with Quarto:** Strip the PDF-only
    `\printnoidxglossaries` macro and switch the plot device from
    `cairo_pdf` to `png` in a temporary copy of your skeleton, then
    render to `.docx`:

``` r

skel <- readLines("report/sar_USWC_Petrale_sole_skeleton.qmd")
skel <- skel[!grepl("\\\\printnoidxglossaries", skel)]
skel <- gsub("cairo_pdf", "png", skel, fixed = TRUE)

writeLines(skel, "report/draft_review.qmd")
quarto::quarto_render("report/draft_review.qmd", output_format = "docx")
file.remove("report/draft_review.qmd")
```

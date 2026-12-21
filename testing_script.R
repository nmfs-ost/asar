# set up report
devtools::load_all()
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
  custom_params = c("nf" = "North fleet", "sf" = "South fleet")
)

# added this to the exec summary:
```{verbatim}
<!--- * **Highlight text:** `{==Highlighted text==}`
* **Highlight with a comment:** `{==Highlighted text==}{>>First comment<<}`
* **Stand-alone comment:** `{>>Single comment<<}`
* **Add new text:** `{++This is added text++}`
* **Add text & remove text:** `{++This is added text++}{--removed--}`
* **Remove text:** `{--This is removed text--}`
* **Remove text & add text:** `{--This is removed text--}{++added ++}`
* **Replace/Substitute text:** `{~~This is original text~>this is the replacement~~}`--->

I'll {==Highlight this text==}.
To this text, I'll {==Highlight it and==}{>>Add this comment<<}
I don't agree with this: I'll add a {>>single comment<<}
This text needs more context. I'll add {++some extra text++}
This sentence needs revision. I'll {++add this text++}{--and remove this text.--}
{--I'll remove this sentence entirely.--}
{--I'll remove this text--}{++and add some more here.++}
I have a suggestion. {~~I'll remove this text~>and replace it with this clause~~}
```

# added this to the skeleton yaml:
```{verbatim}
filters:
  - critic-markup
critic-mode: edited   # or original, markup
```

# render report
quarto::quarto_render("report/sar_USWC_Petrale_sole_skeleton.qmd")

# Got an error
# The key is to create a correct path to the extension, since the extension
# installed in my working directory, not in the "report" folder
# so, change the "filter" line as such:

```
filters:
  - ../_extensions/mloubout/critic-markup/critic-markup.lua
```

# The "edited" and "original" critic modes work, but with "markup", I get
# this error because of the tagpdf's conflicts with the extension:
```
ERROR: 
compilation failed- error
Package tagpdf Error: The number of automatic begin (50) and end (10)
(tagpdf)                text-unit para hooks differ!

For immediate help type H <return>.
 ...                                              
                                                  
l.379 \end{document}
                  


see report\sar_USWC_Petrale_sole_skeleton.log for more information.
WARN: Error encountered when rendering files

Error in `quarto::quarto_render()`:
! Error running quarto CLI from R.
Caused by error:
! Could not evaluate cli `{}` expression: `document`.
Caused by error:
! object 'document' not found

Hide Traceback
     ▆
  1. ├─quarto::quarto_render("report/sar_USWC_Petrale_sole_skeleton.qmd")
  2. │ └─quarto:::quarto_run(args, echo = TRUE, quarto_bin = quarto_bin)
  3. │   ├─base::withCallingHandlers(...)
  4. │   └─processx::run(...)
  5. │     └─throw(...)
  6. │       └─base::signalCondition(cond)
  7. ├─quarto (local) `<fn>`(`<systm___>`)
  8. │ └─quarto:::wrap_quarto_error(e, args, .call = .call)
  9. │   └─cli::cli_abort(msg, call = .call, parent = cnd, )
 10. │     └─cli:::vcapply(message, format_inline, .envir = .envir)
 11. │       └─base::vapply(X, FUN, FUN.VALUE = character(1), ..., USE.NAMES = USE.NAMES)
 12. │         └─cli (local) FUN(X[[i]], ...)
 13. │           ├─cli::cli_fmt(...)
 14. │           │ └─cli:::cli__rec(expr)
 15. │           └─cli (local) fun(..., .envir = .envir)
 16. │             ├─cli:::cli__message(...)
 17. │             │ └─"id" %in% names(args)
 18. │             └─cli:::glue_cmd(..., .envir = .envir, .call = sys.call(), .trim = FALSE)
 19. │               └─cli:::glue(...)
 20. ├─cli (local) `<fn>`("document")
 21. │ ├─.transformer(expr, .envir) %||% character()
 22. │ └─cli (local) .transformer(expr, .envir)
 23. │   ├─eval(expr, envir = envir) %??% ...
 24. │   │ └─chain_error(expr, err, srcref = utils::getSrcref(sys.call()))
 25. │   │   └─base::withCallingHandlers(...)
 26. │   └─base::eval(expr, envir = envir)
 27. │     └─base::eval(expr, envir = envir)
 28. ├─base::.handleSimpleError(...)
 29. │ └─h(simpleError(msg, call))
 30. │   └─throw_error(err, parent = e)
 31. │     └─base::signalCondition(cond)
 32. └─quarto (local) `<fn>`(`<rlb__3_0>`)
 33.   └─cli::cli_abort(...)
 34.     └─rlang::abort(...)
```

# The fix:
# -commented out this line in the yaml:
`pdf-standard: ua-2`
# -and moved this line above "documentclass":
`pdf-engine: lualatex`

# e.g., as in this yaml snippet:
```
lang: en
keep-tex: true 
tbl-pos: 't' 
echo: false 
cover: support_files/Petrale_sole.png
format: 
  pdf: 
    pdf-engine: lualatex
    # pdf-standard: ua-2
    documentclass: article
```
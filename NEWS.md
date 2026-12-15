# NoRwayGeo 0.0.0.9003

* Inspect tagged transfers with transfer_population_coverage() and opt in to 96 historical population estimates for 1920-2026.
* Audit code validity, ambiguity, end municipalities and population weights with municipality_diagnostics().

# NoRwayGeo 0.0.0.9002

* Crosswalks can filter documented partial transfers by the fraction of the smaller municipality's pre-transfer population. Use `min_transfer_share = 0.05` for five percent or `Inf` to omit all tagged partial transfers. The default retains all changes. Missing counts can be reported and included or excluded explicitly.

# NoRwayGeo 0.0.0.9001

* Historical change and code lookups now apply source-cited local corrections. Pass `corrected = FALSE` to inspect the bundled SSB version. Year-only evidence retains its date precision.
* The package includes published 2027 code lists. Municipality lookups validate dates against the bundled coverage.
* Crosswalks now compare January 1 snapshots by default. Use `interval = "calendar"` for inclusive calendar years. New cluster identifiers distinguish reused municipality numbers and are consistent when unchanged municipalities are included. Regenerate stored crosswalks before joining new results.
* Name matching respects county, municipality identity and historical spelling dates. The original positional county and threshold arguments work again. Batch matching preserves row order and supports missing names and empty tables.

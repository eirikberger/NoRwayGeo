# NoRwayGeo 0.0.0.9001

* Historical change and code lookups now apply source-cited local corrections. Pass `corrected = FALSE` to inspect the bundled SSB version. Year-only evidence retains its date precision.
* The package includes published 2027 code lists. Municipality lookups validate dates against the bundled coverage.
* Crosswalks now compare January 1 snapshots by default. Use `interval = "calendar"` for inclusive calendar years. New cluster identifiers distinguish reused municipality numbers and are consistent when unchanged municipalities are included. Regenerate stored crosswalks before joining new results.
* Name matching respects county, municipality identity and historical spelling dates. The original positional county and threshold arguments work again. Batch matching preserves row order and supports missing names and empty tables.

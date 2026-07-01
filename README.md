<!-- README.md is generated from README.qmd. Please edit that file -->



# NoRwayGeo <a href="https://github.com/eirikberger/NoRwayGeo"><img src="https://raw.githubusercontent.com/eirikberger/NoRwayGeo/main/logo.png" align="right" height="140" /></a>

NoRwayGeo helps researchers work with Norwegian municipalities across changing
administrative boundaries. It uses SSB's official
[`Kommuneinndeling`](https://data.ssb.no/api/klass/v1/classifications/131)
classification to:

- return official municipality numbers for a given year or date,
- construct harmonised municipality clusters across mergers, splits, and
  boundary changes,
- link municipality names and historical spellings to municipality numbers.

The bundled SSB files are regenerated from package root with:

```bash
Rscript create_data.R
```

This downloads SSB change history from 1838 onward and all available dated
municipality-code versions. The bundled data currently includes official code
versions through 2026-01-01.

It was developed to meet the needs of the author and his coauthors. See [documentation here](https://eirikberger.github.io/NoRwayGeo/).

## Installation

The development version from [GitHub](https://github.com/) with:


``` r
# install.packages("devtools")
devtools::install_github("eirikberger/NoRwayGeo")
```

The current version of the package only supports Norwegian municipalities,
which are built in.


``` r
# Load library
library(NoRwayGeo)
```

## Official Municipality Numbers

Get official municipality numbers for a year or date. `year` uses January 1 in
that year.


``` r
head(municipality_codes(year = 2026), 5)
#>    municipality_number municipality_code municipality_name official_name
#>                  <int>            <char>            <char>        <char>
#> 1:                 301              0301              Oslo Oslo - Oslove
#> 2:                1101              1101         Eigersund     Eigersund
#> 3:                1103              1103         Stavanger     Stavanger
#> 4:                1106              1106         Haugesund     Haugesund
#> 5:                1108              1108           Sandnes       Sandnes
#>    county_number valid_from   valid_to version_id          version_name
#>            <int>     <IDat>     <IDat>      <int>                <char>
#> 1:             3 2026-01-01 9999-12-31       3262 Kommuneinndeling 2026
#> 2:            11 2026-01-01 9999-12-31       3262 Kommuneinndeling 2026
#> 3:            11 2026-01-01 9999-12-31       3262 Kommuneinndeling 2026
#> 4:            11 2026-01-01 9999-12-31       3262 Kommuneinndeling 2026
#> 5:            11 2026-01-01 9999-12-31       3262 Kommuneinndeling 2026
```

Filter by county number when needed.


``` r
municipality_codes(year = 2026, county_number = 32)[municipality_name == "Nittedal"]
#>    municipality_number municipality_code municipality_name official_name
#>                  <int>            <char>            <char>        <char>
#> 1:                3232              3232          Nittedal      Nittedal
#>    county_number valid_from   valid_to version_id          version_name
#>            <int>     <IDat>     <IDat>      <int>                <char>
#> 1:            32 2026-01-01 9999-12-31       3262 Kommuneinndeling 2026
```

## Harmonised Municipality Structures

Run commands for years between and including 1980 and 2000.


``` r
print_changes(1980, 2000)
#>      from    to  year change_date tidligere_kommunenavn ny_kommunenavn
#>     <int> <int> <int>      <IDat>                <char>         <char>
#>  1:   703   701  1988  1988-01-01                Horten          Borre
#>  2:   705   704  1988  1988-01-01              Tønsberg       Tønsberg
#>  3:   707   709  1988  1988-01-01                Larvik         Larvik
#>  4:   708   709  1988  1988-01-01               Stavern         Larvik
#>  5:   717   701  1988  1988-01-01                 Borre          Borre
#>  6:   721   704  1988  1988-01-01                   Sem       Tønsberg
#>  7:   725   709  1988  1988-01-01              Tjølling         Larvik
#>  8:   726   709  1988  1988-01-01             Brunlanes         Larvik
#>  9:   727   709  1988  1988-01-01                Hedrum         Larvik
#> 10:   102   105  1992  1992-01-01             Sarpsborg      Sarpsborg
#> 11:   114   105  1992  1992-01-01               Varteig      Sarpsborg
#> 12:   114   128  1992  1992-01-01               Varteig      Rakkestad
#> 13:   115   105  1992  1992-01-01              Skjeberg      Sarpsborg
#> 14:   130   105  1992  1992-01-01                  Tune      Sarpsborg
#> 15:   401   403  1992  1992-01-01                 Hamar          Hamar
#> 16:   412   403  1992  1992-01-01             Ringsaker          Hamar
#> 17:   412   412  1992  1992-01-01             Ringsaker      Ringsaker
#> 18:   414   403  1992  1992-01-01        Vang (Hedmark)          Hamar
#> 19:   903   906  1992  1992-01-01               Arendal        Arendal
#> 20:   918   906  1992  1992-01-01                Moland        Arendal
#> 21:   920   906  1992  1992-01-01               Øyestad        Arendal
#> 22:   921   906  1992  1992-01-01                Tromøy        Arendal
#> 23:   922   906  1992  1992-01-01                 Hisøy        Arendal
#> 24:  2001  2004  1992  1992-01-01         Hammerfest by     Hammerfest
#> 25:  2016  2004  1992  1992-01-01             Sørøysund     Hammerfest
#> 26:   103   106  1994  1994-01-01           Fredrikstad    Fredrikstad
#> 27:   113   106  1994  1994-01-01       Borge (Østfold)    Fredrikstad
#> 28:   131   106  1994  1994-01-01               Rolvsøy    Fredrikstad
#> 29:   133   106  1994  1994-01-01              Kråkerøy    Fredrikstad
#> 30:   134   106  1994  1994-01-01                 Onsøy    Fredrikstad
#>      from    to  year change_date tidligere_kommunenavn ny_kommunenavn
#>     <int> <int> <int>      <IDat>                <char>         <char>
```


``` r
print_clusters(1980, 2000)
#>     municipality_number      cluster
#>                   <int>       <char>
#>  1:                 102 cluster_0001
#>  2:                 105 cluster_0001
#>  3:                 114 cluster_0001
#>  4:                 115 cluster_0001
#>  5:                 128 cluster_0001
#>  6:                 130 cluster_0001
#>  7:                 103 cluster_0002
#>  8:                 106 cluster_0002
#>  9:                 113 cluster_0002
#> 10:                 131 cluster_0002
#> 11:                 133 cluster_0002
#> 12:                 134 cluster_0002
#> 13:                 401 cluster_0003
#> 14:                 403 cluster_0003
#> 15:                 412 cluster_0003
#> 16:                 414 cluster_0003
#> 17:                 701 cluster_0004
#> 18:                 703 cluster_0004
#> 19:                 717 cluster_0004
#> 20:                 704 cluster_0005
#> 21:                 705 cluster_0005
#> 22:                 721 cluster_0005
#> 23:                 707 cluster_0006
#> 24:                 708 cluster_0006
#> 25:                 709 cluster_0006
#> 26:                 725 cluster_0006
#> 27:                 726 cluster_0006
#> 28:                 727 cluster_0006
#> 29:                 903 cluster_0007
#> 30:                 906 cluster_0007
#> 31:                 918 cluster_0007
#> 32:                 920 cluster_0007
#> 33:                 921 cluster_0007
#> 34:                 922 cluster_0007
#> 35:                2001 cluster_0008
#> 36:                2004 cluster_0008
#> 37:                2016 cluster_0008
#>     municipality_number      cluster
#>                   <int>       <char>
```


``` r
graph_clusters(1980, 2000)
```

<a href="https://github.com/eirikberger/NoRwayGeo"><img src="https://raw.githubusercontent.com/eirikberger/NoRwayGeo/main/man/figures/unnamed-chunk-6-1.png"/></a>


``` r
count_clusters(1980, 2000)
#> [1] 8
```

For analysis pipelines, use the non-printing helpers directly.


``` r
municipality_clusters(2024, 2026)
#>      municipality_number      cluster
#>                    <int>       <char>
#>   1:                1507 cluster_0001
#>   2:                1508 cluster_0001
#>   3:                1580 cluster_0001
#>   4:                3001 cluster_0002
#>   5:                3101 cluster_0002
#>  ---
#> 225:                5636 cluster_0110
#> 226:                5443 cluster_0111
#> 227:                5632 cluster_0111
#> 228:                5444 cluster_0112
#> 229:                5605 cluster_0112
```


``` r
harmonize_municipality_numbers(c(3118, 3207, 3216, "0301"), 2024, 2026)
#> [1] "cluster_0102" "cluster_0102" "cluster_0102" "cluster_0001"
```

## Linking Municipality Names to Numbers

Name matching first restricts candidates by official SSB codes for the supplied
year or date, then uses historical aliases and fuzzy matching.


``` r
match_municipality("Nittedal", year = 2026, county_number = 32)
#> $municipality_number
#> [1] 3232
#>
#> $municipality_name
#> [1] 3232
#>
#> $string_distance
#> [1] 0
#>
#> $name
#> [1] "Nittedal"
```

Historical spellings still work when the year points to the historical code.


``` r
match_municipality("Oppegaard", year = 1950, county_number = 2, threshold = 0.1)
#> $municipality_number
#> [1] 217
#>
#> $municipality_name
#> [1] 217
#>
#> $string_distance
#> [1] 0
#>
#> $name
#> [1] "Oppegaard"
```

Use `add_municipality_numbers()` to link a table.


``` r
example_names <- data.table::data.table(
  name = c("Oppegaard", "Nittedal"),
  year = c(1950, 2026)
)

add_municipality_numbers(example_names, name, year)
#>         name  year municipality_number matched_name string_distance
#>       <char> <num>               <int>       <char>           <num>
#> 1: Oppegaard  1950                 217    Oppegaard               0
#> 2:  Nittedal  2026                3232     Nittedal               0
```

Municipality names are normalized for case, punctuation, spacing, and accents
before matching. If the two best fuzzy matches are too close under `threshold`,
the function returns `NA` fields to avoid risky automatic assignments.

## Logo

The logo for this package uses a self portrait by famous Norwegian painter [Nikolai Astrup](https://en.wikipedia.org/wiki/Nikolai_Astrup) (1880–1928). His name brother, [Nikolai Astrup](https://en.wikipedia.org/wiki/Nikolai_Astrup_(politician)), was a minister in the Norwegian Government responsible for merging municipalities as a part of a large reform in 2020-2021. He is therefore responsible for increasing the problem of changing municipality structures over time.

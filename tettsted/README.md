# 2016 settlements and historical municipalities

From the repository root, install `sf` and `data.table` and run:

```sh
Rscript tettsted_calculations.R
```

The script downloads the 2016 settlement layer from [Statistics Norway's WFS](https://kart.ssb.no/api/mapserver/v1/wfs/tettsteder?service=WFS&version=2.0.0&request=GetCapabilities). The download is about 197 MiB. To reuse a local GML or write to a different CSV, pass both paths:

```sh
Rscript tettsted_calculations.R path/to/tettsteder_2016.gml path/to/joined_points.csv
```

The historical 1951–1954 municipality shapefile in this directory came from NSD (now Sikt). The script selects the largest polygon component per settlement by area in ETRS89 / UTM zone 33N and intersects its centroid with the historical municipality polygons. Municipality fields are populated only when one distinct municipality code intersects the centroid.

The CSV retains all [990 settlements published by SSB for 1 January 2016](https://www.ssb.no/befolkning/statistikker/beftett/aar/2016-12-06). The 892 matched rows reproduce the historical municipality assignments in the previous CSV. The other 98 centroids fall outside every polygon in the historical shapefile, so their municipality fields are blank and their `match_status` is `unmatched`. Of these, 73 have a largest polygon component that intersects the historical map, even though its centroid falls outside. No settlement is marked `ambiguous` in this version.

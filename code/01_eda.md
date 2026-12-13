# Who Shapes the view from Federal Hill?
Keaton Green

# EDA

I started with the bank locations I mapped for the asset lab. I’m using
that map as a first look at the area Harvey describes from Federal Hill.
My next step is to compare banks with the broader mix of property uses
using Baltimore City Real Property data. This project came to be from my
work on the same subject.

Big Question, What property uses are most common around Federal Hill and
the Inner Harbor, where are they located, and how does the recorded
vacancy indicator vary by use group?

``` r
library(ggplot2)
library(sf)
```

    Linking to GEOS 3.14.1, GDAL 3.12.1, PROJ 9.7.1; sf_use_s2() is TRUE

``` r
library(dplyr)
```


    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r
bb <- rbind(
  x = c(min = -76.621, max = -76.599),
  y = c(min = 39.272, max = 39.291)
)
```

``` r
osm_bb_to_sf_bb <- function(bb, crs = 4269) {
    p1 <- c(bb["x", "min"], bb["y", "min"])
    p2 <- c(bb["x", "max"], bb["y", "max"])
    p1_sf <- sf::st_point(p1)
    p2_sf <- sf::st_point(p2)
    pts_sf <- sf::st_sfc(p1_sf, p2_sf, crs = crs)
    sf::st_bbox(pts_sf)
}

map_bbox <- osm_bb_to_sf_bb(bb, crs = 4326)
```

``` r
land_cover <- justviz::load_land_cover()

study_area <- st_as_sfc(map_bbox) |>
  st_transform(terra::crs(land_cover))

land_cover_local <- terra::crop(land_cover, terra::vect(study_area)) |>
  terra::project("EPSG:4326", method = "near")

terra::plot(land_cover_local,
            xlim = map_bbox[c("xmin", "xmax")],
            ylim = map_bbox[c("ymin", "ymax")],
            main = "Land cover around Federal Hill and the Inner Harbor",
            axes = FALSE)
```

![](01_eda_files/figure-commonmark/Land_Cover_Map-1.png)

``` r
map_bbox <- osm_bb_to_sf_bb(bb, crs = 4326)

property_url <- paste0("https://baltegis.baltimorecity.gov/mapping/rest/services/CityView/RealProperty_OB/FeatureServer/0/query?where=1%3D1&geometry=", paste(as.numeric(map_bbox), collapse = ","), "&geometryType=esriGeometryEnvelope&inSR=4326&outSR=4326&outFields=OBJECTID,BLOCKLOT,USEGROUP,AR_OWNER,SDATCODE,VACIND,SALEDATE,ZONECODE&orderByFields=OBJECTID&f=json")

property <- st_read(property_url, quiet = TRUE) |>
  mutate(USEGROUP = coalesce(na_if(trimws(USEGROUP), ""), "Unrecorded"))
```

    Warning in CPL_read_ogr(dsn, layer, query, as.character(options), quiet, : more
    features available than GetFeatureCount() reported: some records may be failing

``` r
head(st_drop_geometry(property))
```

      OBJECTID  BLOCKLOT USEGROUP AR_OWNER SDATCODE VACIND SALEDATE ZONECODE
    1    25017  0601 001       CC        N    61725   <NA> 10242022    C-5DC
    2    25018 0601 001A       CC        N            <NA> 04112011    C-5DC
    3    25019 0601 001B       CC        N            <NA> 04112011    C-5DC
    4    25020 0601 001C       CC        N            <NA> 04112011    C-5DC
    5    25021  0601 002        C        N    56104   <NA> 07022021    C-5DC
    6    25022 0601 002B       EC        N    56104   <NA> 01021998    C-5DC

``` r
property_table <- property |>
  st_drop_geometry() |>
  select(USEGROUP, AR_OWNER, SDATCODE, VACIND, SALEDATE)

summary(property_table)
```

          USEGROUP         AR_OWNER         SDATCODE          VACIND    
     Length   :8785   Length   :8785   Length   :8785   Length   :8785  
     N.unique :  10   N.unique :   3   N.unique : 276   N.unique :   2  
     N.blank  :   0   N.blank  :   0   N.blank  :1970   N.blank  :   0  
     Min.nchar:   1   Min.nchar:   1   Min.nchar:   5   Min.nchar:   1  
     Max.nchar:  10   Max.nchar:   1   Max.nchar:   5   Max.nchar:   1  
                                                        NAs      :8599  
          SALEDATE   
     Length   :8785  
     N.unique :4024  
     N.blank  :   0  
     Min.nchar:   8  
     Max.nchar:   8  
                     

``` r
count(property_table, VACIND, sort = TRUE)
```

      VACIND    n
    1   <NA> 8599
    2      N  149
    3      Y   37

``` r
summary(property_table)
```

          USEGROUP         AR_OWNER         SDATCODE          VACIND    
     Length   :8785   Length   :8785   Length   :8785   Length   :8785  
     N.unique :  10   N.unique :   3   N.unique : 276   N.unique :   2  
     N.blank  :   0   N.blank  :   0   N.blank  :1970   N.blank  :   0  
     Min.nchar:   1   Min.nchar:   1   Min.nchar:   5   Min.nchar:   1  
     Max.nchar:  10   Max.nchar:   1   Max.nchar:   5   Max.nchar:   1  
                                                        NAs      :8599  
          SALEDATE   
     Length   :8785  
     N.unique :4024  
     N.blank  :   0  
     Min.nchar:   8  
     Max.nchar:   8  
                     

``` r
count(property_table, USEGROUP, sort = TRUE)
```

         USEGROUP    n
    1           R 4409
    2           U 3015
    3           C  723
    4          EC  210
    5           E  187
    6          CC  131
    7           M   51
    8           I   50
    9  Unrecorded    8
    10         RC    1

``` r
use_counts <- property_table |>
  count(USEGROUP, sort = TRUE)

use_counts
```

         USEGROUP    n
    1           R 4409
    2           U 3015
    3           C  723
    4          EC  210
    5           E  187
    6          CC  131
    7           M   51
    8           I   50
    9  Unrecorded    8
    10         RC    1

``` r
ggplot(use_counts, aes(x = n, y = reorder(USEGROUP, n))) +
  geom_col(fill = "steelblue") +
  labs(title = "Property use around Federal Hill and the Inner Harbor",
       x = "Number of property records", y = "Use group code") +
  theme_minimal()
```

![](01_eda_files/figure-commonmark/Use_Group_Chart-1.png)

I used a bar chart because USEGROUP is categorical. The longest bars
show the most common use groups. The shortest bars show groups I may
want to inspect individually.

``` r
notice_ids <- gsub("\\s+", "", justviz::vacants_sf$blocklot)

property |>
  st_drop_geometry() |>
  mutate(has_notice = gsub("\\s+", "", BLOCKLOT) %in% notice_ids) |>
  ggplot(aes(x = USEGROUP, fill = has_notice)) +
  geom_bar(position = "fill") +
  coord_flip() +
  scale_fill_discrete(labels = c("FALSE" = "No matching notice", "TRUE" = "Open notice")) +
  labs(title = "Open vacant building notices by property use",
       x = "Use group", y = "Share of property records", fill = NULL) +
  theme_minimal()
```

![](01_eda_files/figure-commonmark/Use_Group_VBN-1.png)

I matched property records to open vacant building notices using the
block and lot number. The chart shows the share of each use group with a
matching notice. This does nothing for me.

``` r
vacants <- justviz::vacants_sf |>
  st_transform(4326) |>
  st_filter(st_as_sfc(map_bbox))

ggplot() +
  geom_sf(data = property, fill = "grey90", color = "white", linewidth = 0.1) +
  geom_sf(data = vacants, aes(color = "Open vacant building notice"), size = 2) +
  scale_color_manual(values = c("Open vacant building notice" = "firebrick")) +
  coord_sf(crs = st_crs(4326), xlim = map_bbox[c("xmin", "xmax")], ylim = map_bbox[c("ymin", "ymax")], expand = FALSE) +
  labs(title = "Vacant building notices around Federal Hill and the Inner Harbor",
       color = NULL) +
  theme_void()
```

![](01_eda_files/figure-commonmark/Vacancy_Map-1.png)

``` r
ggplot(property) +
  geom_sf(aes(fill = USEGROUP), color = NA) +
  coord_sf(crs = st_crs(4326), xlim = map_bbox[c("xmin", "xmax")], ylim = map_bbox[c("ymin", "ymax")], expand = FALSE) +
  labs(title = "Property uses around Federal Hill and the Inner Harbor",
       fill = "Use group code") +
  theme_void()
```

![](01_eda_files/figure-commonmark/Use_Group_Map-1.png)

I’ll use the map to see whether the most common use groups are spread
across the study area or concentrated on specific blocks. That gives me
a way to connect the present-day property patterns to Harvey’s reading
of the area.

``` r
property |>
  mutate(ZONECODE = coalesce(na_if(trimws(ZONECODE), ""), "Unrecorded")) |>
  ggplot() +
  geom_sf(aes(fill = ZONECODE), color = NA) +
  coord_sf(crs = st_crs(4326), xlim = map_bbox[c("xmin", "xmax")], ylim = map_bbox[c("ymin", "ymax")], expand = FALSE) +
  labs(title = "Parcel zoning around Federal Hill and the Inner Harbor",
       fill = "Zoning code") +
  theme_void()
```

![](01_eda_files/figure-commonmark/zoning_Map-1.png)

I mapped zoning and recorded property use at the same scale to see where
they line up and where one zoning district contains several uses. Zoning
sets rules for what uses are allowed. The city’s `USEGROUP` field shows
how each property is classified.

Residential = R was the most common use group in this pull, with 4,408
property records. Most of those records were south of the Inner Harbor.
The notice comparison showed how often property records in each use
group matched an open Vacant Building Notice. It measures open notices
rather than the full extent of vacancy, so I’ll keep the notice map for
context.

The final project will focus on how recorded property use varies across
R-8, C-5DC, and C-5IH. Comparing these zones will help me revisit the
area Harvey describes from Federal Hill and see how the mix of uses
changes from nearby residential blocks to Downtown and the Inner
Harbor.oject on how recorded property uses vary within zoning districts.

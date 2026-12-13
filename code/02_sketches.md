# Who Shapes the view from Federal Hill?
Keaton Green

# Sketches

![](images/clipboard-3212100038.jpeg)

From the EDA here are some sketched out ideas of what id like to build
maps of.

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
#| label: Property_Summary_Charts
#| fig-width: 13
#| fig-height: 12

use_labels <- c(
  A = "Agricultural",
  C = "Commercial",
  CC = "Commercial condominium",
  CR = "Commercial / residential",
  E = "Exempt",
  EC = "Exempt commercial",
  I = "Industrial",
  M = "Apartments",
  MA = "Marsh",
  R = "Residential",
  RC = "Residential / commercial",
  TH = "Townhouse",
  U = "Residential condominium"
)
```

## Study Area

All maps use the same study box. This area was chose as it overlaps with
the central area where that Harvey addresses in Federal Hill and Harbor
Point.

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
```

## Property Records

The city has many forms of data relavant when examining this area. The
following uses the premade area (Box) and then pulls different types of
data within those areas.

- [Real
  Property:](https://baltegis.baltimorecity.gov/mapping/rest/services/CityView/RealProperty_OB/FeatureServer/0)the
  real property data is the data attached to each property we will be
  using the usegroup and zoning information form this table.

- [VBN
  data:](https://baltegis.baltimorecity.gov/mapping/rest/services/Housing/DHCD_Open_Baltimore_Datasets/FeatureServer/1)
  The vacant building notice data is also anther dataset pulled from the
  state.

- [Census Blocks
  data](https://p3eplmys2rvchkjx.svcs.arcgis.com/P3ePLMYs2RVChkJx/ArcGIS/rest/services/Maryland_Census_2020_Redistricting_Blocks/FeatureServer/0):
  The census block data from Baltimore City DHCD is the final dtaaset
  used to pul land understand demographics. The 2020 census population
  count for each block is used. We use the block number matched to the
  first part of the block to make the classification.

``` r
map_bbox <- osm_bb_to_sf_bb(bb, crs = 4326)

# This is a pull for the real property data from the state.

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
    1    25019  0601 001       CC        N    61725   <NA> 10242022    C-5DC
    2    25020 0601 001A       CC        N            <NA> 04112011    C-5DC
    3    25021 0601 001B       CC        N            <NA> 04112011    C-5DC
    4    25022 0601 001C       CC        N            <NA> 04112011    C-5DC
    5    25023  0601 002        C        N    56104   <NA> 07022021    C-5DC
    6    25024 0601 002B       EC        N    56104   <NA> 01021998    C-5DC

``` r
map_bbox <- osm_bb_to_sf_bb(bb, crs = 4326)

#This is a pull for the VBN data since the vacinids are inccorect. 

vbn_url <- paste0("https://baltegis.baltimorecity.gov/mapping/rest/services/Housing/DHCD_Open_Baltimore_Datasets/FeatureServer/1/query?where=1%3D1&geometry=", paste(as.numeric(map_bbox), collapse = ","), "&geometryType=esriGeometryEnvelope&inSR=4326&outSR=4326&outFields=OBJECTID,BLOCKLOT,NoticeNum,DateNotice&orderByFields=OBJECTID&f=geojson")

vbn <- sf::st_read(vbn_url, quiet = TRUE)

head(st_drop_geometry(vbn))
```

      OBJECTID BLOCKLOT NoticeNum   DateNotice
    1      840 0947 006  1361723A 1.480526e+12
    2     1326 1350 005  2589502A 1.763064e+12
    3     1420 1429 002  2675497A 1.784758e+12
    4     1456 1431 013  1748138A 1.544106e+12
    5    16826 1440 027  2545295A 1.754082e+12
    6    20316 0633 008  2028866A 1.628780e+12

``` r
map_bbox <- osm_bb_to_sf_bb(bb, crs =4326)

# This chunk is for the demographics for the census blocks. 

census_url <- paste0("https://p3eplmys2rvchkjx.svcs.arcgis.com/P3ePLMYs2RVChkJx/ArcGIS/rest/services/Maryland_Census_2020_Redistricting_Blocks/FeatureServer/0/query?where=1%3D1&geometry=", paste(as.numeric(map_bbox), collapse = ","), "&geometryType=esriGeometryEnvelope&inSR=4326&outSR=4326&outFields=GEOID,P0010001,P0010003,P0010004,P0020002,P0030001,H0010001,H0010002,H0010003&f=geojson")

census_blocks <- sf::st_read(census_url, quiet = TRUE) |>
  rename(block_geoid = GEOID, 
         population = P0010001, 
         white_alone = P0010003, 
         black_alone = P0010004, 
         hispanic_or_latino = P0020002, 
         age_18_plus = P0030001, 
         housing_units = H0010001, 
         occupied_units = H0010002, 
         vacant_units = H0010003) |>
  mutate(block_number = substr(block_geoid, 12,15), block_group_geoid = substr(block_geoid, 1, 12), .after = block_geoid) |>
  mutate(age_under_18 = population - age_18_plus, .before = age_18_plus)

head(sf::st_drop_geometry(census_blocks))
```

          block_geoid block_number block_group_geoid population white_alone
    1 245102402001019         1019      245102402001         62          53
    2 245102403002001         2001      245102403002         98          85
    3 245102302002007         2007      245102302002         60          49
    4 245102402001016         1016      245102402001         52          39
    5 245102403003007         3007      245102403003         53          47
    6 245102403003010         3010      245102403003         67          57
      black_alone hispanic_or_latino age_under_18 age_18_plus housing_units
    1           3                  7            5          57            34
    2           2                  6           18          80            48
    3           0                  6            5          55            29
    4           3                  5            7          45            51
    5           0                  3            5          48            26
    6           0                  3            9          58            39
      occupied_units vacant_units
    1             32            2
    2             48            0
    3             27            2
    4             50            1
    5             23            3
    6             39            0

## Summary

Properties are counted when their blocklots/block points fall into the
box. We can find the values of all the data within the area using the
following chunk.

- First Usegroup

- Second Zoning

- Third Usegroup in Zoning

- Forth VBNs

- Fifth Demographics

``` r
study_box <- st_transform(st_as_sfc(map_bbox), 26985)

inside_box <- function(data) {
  st_filter(st_transform(data, 26985), study_box, .predicate = st_covered_by)
}

property_points <- property |>
  st_transform(26985) |>
  st_geometry() |>
  st_point_on_surface()

property_box <- property[lengths(st_covered_by(property_points, study_box)) >0, ]
vbn_box <- inside_box(vbn)
census_box <- inside_box(census_blocks) |>
  distinct(block_geoid, .keep_all = TRUE)

property_table <- st_drop_geometry(property_box)
census_table <- st_drop_geometry(census_box)

property_table |>
  count(USEGROUP, name = "property_records", sort = TRUE)
```

         USEGROUP property_records
    1           R             4380
    2           U             3013
    3           C              702
    4          EC              198
    5           E              184
    6          CC              131
    7           M               51
    8           I               38
    9  Unrecorded                8
    10         RC                1

``` r
property_table |>
  count(ZONECODE, name = "property_records", sort = TRUE)
```

       ZONECODE property_records
    1     R-8               4366
    2     C-5DC             1578
    3     C-2*               895
    4     C-1                846
    5     R-7                350
    6                        192
    7     C-5TO               92
    8     R-8*                86
    9     C-2                 74
    10    OR-2                60
    11    IMU-1               38
    12    TOD-2               33
    13    OR-1                25
    14    C-5IH               15
    15    C5TO*               12
    16    C5DC*               11
    17    C-5DE               10
    18    TOD-4                9
    19    OS                   7
    20    C-5-G                3
    21    C-3                  2
    22    C2*                  1
    23    I-2                  1

``` r
property_table |>
  count(ZONECODE, USEGROUP, name = "property_records", sort = TRUE)
```

       ZONECODE   USEGROUP property_records
    1     R-8            R             3521
    2     C-5DC          U             1236
    3     C-2*           U              773
    4     R-8            U              652
    5     C-1            R              332
    6     C-1            C              323
    7     R-7            R              271
    8                    U              169
    9     C-5DC          C              136
    10    C-1            U              118
    11    R-8            E               94
    12    C-5DC         CC               88
    13    C-5DC         EC               84
    14    C-2*           R               82
    15    R-8*           R               75
    16    R-8            C               62
    17    C-5TO          C               58
    18    OR-2           R               47
    19    R-7            E               38
    20    C-2            U               36
    21    R-7            U               29
    22    C-1           EC               27
    23    C-1            E               25
    24    OR-1           R               23
    25    C-2            C               22
    26    R-8           EC               21
    27    TOD-2          C               20
    28    C-5DC          M               18
    29    C-5TO         CC               18
    30    IMU-1          C               15
    31    C-2*          CC               14
    32    C5TO*          C               12
    33    IMU-1          R               12
    34                   C               11
    35    IMU-1          I               11
    36    C-2*           C               10
    37    C-5IH         EC               10
    38    C-5TO         EC               10
    39    C-2*           E                9
    40    C-5DC          E                9
    41    R-8            M                9
    42    R-8*           C                9
    43    C-1           CC                8
    44    C-2            R                8
    45    C-5DE          I                8
    46    TOD-2         EC                8
    47    C-1            M                7
    48    OR-2           C                7
    49    OS            EC                7
    50    R-7           EC                7
    51    C-1            I                6
    52    C-5TO          M                6
    53    C5DC*         EC                6
    54    TOD-4          I                6
    55                  EC                5
    56    C-5IH          C                5
    57    C5DC*          C                5
    58    R-7            M                5
    59    R-8   Unrecorded                5
    60    C-2*          EC                4
    61    TOD-2          R                4
    62                   E                3
    63    C-2            E                3
    64    C-2            I                3
    65    C-2*           I                3
    66    C-5-G         EC                3
    67    C-5DC          R                3
    68    C-5DC Unrecorded                3
    69    OR-2          EC                3
    70                   R                2
    71    C-3            C                2
    72    C-5DE          C                2
    73    OR-2           E                2
    74    R-8           CC                2
    75    R-8*           M                2
    76    TOD-4          C                2
    77                  CC                1
    78                   M                1
    79    C-2           EC                1
    80    C-2            M                1
    81    C-5DC          I                1
    82    C2*            C                1
    83    I-2           EC                1
    84    OR-1           E                1
    85    OR-1          EC                1
    86    OR-2           M                1
    87    TOD-2         RC                1
    88    TOD-4          M                1

``` r
vbn_box |>
  st_drop_geometry() |>
  mutate(BLOCKLOT = na_if(toupper(gsub("[[:space:]]+", "", BLOCKLOT)), ""), NoticeNum = na_if(trimws(NoticeNum), "")) |>
  summarise(open_notices = n_distinct(NoticeNum, na.rm = TRUE), blocklots_with_notice = n_distinct(BLOCKLOT, na.rm = TRUE), records_missing_blocklot = sum(is.na(BLOCKLOT)))
```

      open_notices blocklots_with_notice records_missing_blocklot
    1           31                    31                        0

``` r
census_table |>
  summarise(total_population = sum(population), white_alone = sum(white_alone), black_alone = sum(black_alone), hispanic_or_latino = sum(hispanic_or_latino))
```

      total_population white_alone black_alone hispanic_or_latino
    1            17478       11716        2770                952

## Maps setup

``` r
map_base <- ggplot() +
  coord_sf(crs = st_crs(4326), xlim = map_bbox[c("xmin", "xmax")], ylim = map_bbox[c("ymin", "ymax")], expand = FALSE) +
  theme_void()

parcel_base <- map_base +
  geom_sf(data = study_box, fill = "grey95", color = "grey60")

property_map <- function(field, title, legend) {
  map_base +
    geom_sf(data = property_box, aes(fill = .data[[field]]), color = NA) +
    labs(title = title, fill = legend)
}
```

## Real property maps

``` r
use_map <- property_map("USEGROUP", "Property use", "Use group")

zoning_map <- property_map("ZONECODE", "Zoning", "Zone")

use_map
```

![](02_sketches_files/figure-commonmark/Use_Zone_Maps-1.png)

``` r
zoning_map
```

![](02_sketches_files/figure-commonmark/Use_Zone_Maps-2.png)

## VBN Map

``` r
vbn_map <- parcel_base +
  geom_sf(data = property_box, fill = "grey85", color = "white", linewidth = .1) +
  geom_sf(data = vbn_box, aes(color = "VBN"), size = 1.3, show.legend = "point") +
  scale_color_manual(values = c("VBN" = "firebrick")) +
  labs(title = "Open Vacant Building Notices", color = NULL)

vbn_map
```

![](02_sketches_files/figure-commonmark/VBN_Maps-1.png)

## Race Map

``` r
# Debugged the parcel-to-Census-block match with ChatGPT. The first four characters of BLOCKLOT identify the city block. Census blocks use a separate ID, so I matched parcel points to Census  block boundaries. Each city block takes the Census block with the most matches.

parcels <- property_box |>
  mutate(city_block = substr(trimws(BLOCKLOT), 1, 4))

census_values <- census_blocks |>
  select(block_geoid, population, white_alone, black_alone, hispanic_or_latino) |>
  distinct(block_geoid, .keep_all = TRUE) |>
  st_transform(26985)

block_match <- parcels |>
  select(city_block) |>
  filter(!is.na(city_block), city_block != "") |>
  st_transform(26985) |>
  st_point_on_surface() |>
  st_join(census_values, join = st_within, left = FALSE) |>
  st_drop_geometry() |>
  add_count(city_block, block_geoid) |>
  arrange(city_block, desc(n), block_geoid) |>
  distinct(city_block, .keep_all = TRUE) |>
  select(-n)
```

    Warning: st_point_on_surface assumes attributes are constant over geometries

``` r
demographics <- parcels |>
  left_join(block_match, by = "city_block") |>
  mutate(across(c(white_alone, black_alone, hispanic_or_latino), ~ .x / na_if(population, 0))) |>
  rename(`White alone` = white_alone, `Black alone` = black_alone, `Hispanic or Latino` = hispanic_or_latino) |>
  tidyr::pivot_longer(c(`White alone`, `Black alone`, `Hispanic or Latino`), names_to = "group", values_to = "share") |>
  mutate(group = factor(group, levels = c("White alone", "Black alone", "Hispanic or Latino")))

race_map <- parcel_base +
  geom_sf(data = demographics, aes(fill = share), color = NA) +
  facet_wrap(~ group, nrow = 1) +
  scale_fill_viridis_c(limits = c(0, 1), labels = scales::label_percent(), na.value = "grey85") +
  labs(fill = "% of block residents")

race_map
```

![](02_sketches_files/figure-commonmark/demographics_Maps-1.png)

## Map patchwork

The first row shows recorded use, zoning, and open notices. The second
row uses parcel shapes to display Census block demographics. Each city
block takes the values of the Census block that contains the most
matched parcel points. Gray parcels have no share available.

``` r
patchwork::wrap_plots(use_map, zoning_map, vbn_map, race_map, design = "ABC\nDDD") +
  patchwork::plot_annotation(title = "Property and demographics around the Inner Harbor", caption = "Sources: Baltimore City (n.d.), Baltimore City DHCD (2023), and U.S. Census Bureau (2021).")
```

![](02_sketches_files/figure-commonmark/Property_Summary_Maps-1.png)

Will finalize these maps.

## Distributions and relationships

The waffle chart shows the overall mix of recorded property uses. Each
square represents about 1% of property records. The stacked bars show
how that mix changes by zoning category. Bar length shows the total
number of records in a zone. The colored sections show how those records
are divided by use group. The bars show the top half of zoning
categories ranked by record count.

``` r
use_labels <- c(
  A = "Agricultural",
  C = "Commercial",
  CC = "Commercial condominium",
  CR = "Commercial / residential",
  E = "Exempt",
  EC = "Exempt commercial",
  I = "Industrial",
  M = "Apartments",
  MA = "Marsh",
  R = "Residential",
  RC = "Residential / commercial",
  TH = "Townhouse",
  U = "Residential condominium"
)

chart_data <- property_box |>
  st_drop_geometry() |>
  mutate(
    USEGROUP = coalesce(na_if(trimws(USEGROUP), ""), "Unrecorded"),
    ZONECODE = coalesce(na_if(trimws(ZONECODE), ""), "Unrecorded"),
    use_name = coalesce(unname(use_labels[USEGROUP]), USEGROUP)
  )

use_counts <- chart_data |>
  count(use_name, sort = TRUE)

use_levels <- use_counts$use_name
```

## Use Waffle

``` r
waffle_data <- use_counts |>
  mutate(tiles = diff(c(0, round(100 * cumsum(n) / sum(n))))) |>
  tidyr::uncount(tiles) |>
  mutate(
    x = (row_number() - 1) %% 10 + 1,
    y = 10 - (row_number() - 1) %/% 10
  )

use_chart <- ggplot(waffle_data, aes(x, y, fill = use_name)) +
  geom_tile(width = 0.9, height = 0.9, show.legend = TRUE) +
  scale_fill_discrete(limits = use_levels, drop = FALSE) +
  coord_equal() +
  labs(title = "Property use", subtitle = "Each square represents about 1% of property records", fill = "Use group") +
  theme_void()
use_chart
```

![](02_sketches_files/figure-commonmark/Use_waffle-1.png)

## Zoning Bar

``` r
top_zones <- chart_data |>
  filter(ZONECODE != "Unrecorded") |>
  count(ZONECODE, name = "zone_total") |>
  arrange(desc(zone_total), ZONECODE) |>
  filter(row_number() <= ceiling(n() / 2))

zoning_mix <- chart_data |>
  count(ZONECODE, use_name) |>
  inner_join(top_zones, by = "ZONECODE")

zoning_chart <- ggplot(zoning_mix, aes(x = n, y = reorder(ZONECODE, zone_total), fill = use_name)) +
  geom_col() +
  scale_fill_discrete(limits = use_levels, drop = FALSE, guide = "none") +
  labs(title = "Property use in the top half of zoning categories", subtitle = "Zones ranked by total property records", x = "Property records", y = "Zoning code") +
  theme_minimal()

zoning_chart
```

![](02_sketches_files/figure-commonmark/Zoning_BAr-1.png)

## Race and Ethnicity Scatter

``` r
race_data <- census_table |>
  filter(population > 0) |>
  transmute(
    population,
    `White alone` = white_alone / population,
    `Black alone` = black_alone / population,
    `Hispanic or Latino` = hispanic_or_latino / population
  ) |>
  tidyr::pivot_longer(-population, names_to = "group", values_to = "share")

race_means <- race_data |>
  group_by(group) |>
  summarise(mean_share = mean(share, na.rm = TRUE), .groups = "drop")

race_chart <- ggplot(race_data, aes(x = population, y = share, color = group)) +
  geom_point(alpha = 0.65) +
  geom_hline(data = race_means, aes(yintercept = mean_share, color = group), linetype = "dashed", linewidth = 0.9, show.legend = FALSE) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
  labs(title = "Race and ethnicity by Census block", subtitle = "Dashed lines show each group’s average share across Census blocks", x = "Block population", y = "Share of residents", color = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")

race_chart
```

![](02_sketches_files/figure-commonmark/Scatterplot-1.png)

## Charts patchwork

The waffle chart gives a quick picture of the overall property-use mix.
The stacked bars show something different: how that mix changes from one
zone to another. Keeping the bars in counts also shows how many records
each zone contributes. The demographic scatterplot adds context about
the study area, while the zoning and use figures answer the main project
question more directly.

``` r
patchwork::wrap_plots(use_chart, zoning_chart, race_chart, design = "AB\nCC", heights = c(1.5, 1)) +
  patchwork::plot_annotation(caption = "Sources: Baltimore City (n.d.), Maryland Department of Assessments and Taxation (2026), and U.S. Census Bureau (2021).")
```

![](02_sketches_files/figure-commonmark/CHARTS-1.png)

## What sketches shows

The area shows that the Residential was the most common recorded use
accounting for 4,398 of 8695 properties that’s 50.6%. Most of the
residents were south of the inner harbor, the ethnicity map also shows
that hat majority is white. This is surprising in a city where white
residents are a minority.  
  
The final project will focus on R-8, C-5DC, and C-5IH. Residential use
was the most common in R-8, accounting for 3,540 of 4,386 property
records, or about 81%. C-5DC downtown coridor had a different mix, with
1,212 of its 1,554 records classified under the unrecorded use-group
code. C-5IH Inner Harbor had only 15 records in the study area, so the
map will help show how those properties are used along the waterfront.
Comparing the three categories will show how recorded property use
changes from the residential blocks of Federal Hill to Downtown and the
Inner Harbor.

The scatterplot showed a wider spread in Hispanic or Latino population
shares among blocks with fewer residents. The mean lines added show us
there is about 35%+ then the others.  
  
Since this is the downtown area its also clear in the demographics map
there are tons of locations that have no populations which makes since.
Making a brief look at this makes sense as the locations that have no
population match pretty well with commercial/exempt commercial
locations.

## Direction

The final draft will use four visuals. The property-use waffle chart
will show the overall mix of uses. The stacked zoning bars will show how
that mix changes by zone. The zoning map with open notice points will
show where the notices fall in relation to those categories. The
demographic figures provide context in the sketches. The final figures
will focus on recorded property use, zoning, and notices. I want to also
make the maps focused on the main aspects of there maps highlighting the
areas with high percentages even placing the VBNS over all to create the
analysis.

# Final draft
Keaton C Green

# Who Shapes the View from Federal Hill?

From Federal Hill, the Inner Harbor looks like a single waterfront.
David Harvey used this view to ask how Baltimore’s skyline came to be
and who had the power to shape it. He looked at the decisions behind
places such as Charles Center and Harborplace to explain how downtown
redevelopment and tourism changed the waterfront (Harvey, 1991).

This project returns to the same vantage point and looks at the area
around it. The maps compare city zoning, recorded property use, and the
share of residents in three demographic groups. Open Vacant Building
Notices appear on every map so readers can see where those notices fall
in relation to each pattern.

## Libraries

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
library(patchwork)
```

    Warning: package 'patchwork' was built under R version 4.6.2

## Study area setup

The study box covers Federal Hill, the Inner Harbor, and part of
Downtown. I chose it because it overlaps the central waterfront Harvey
discusses. To get the coordinates, I drew a box around the area in USGS
EarthExplorer it returns teh coordinates.

``` r
map_bbox <- st_bbox(c(xmin = -76.621, ymin = 39.272, xmax = -76.599, ymax = 39.291), crs = st_crs(4326))
study_box <- st_as_sfc(map_bbox) |>
  st_transform(26985)

spatial_query <- paste0("?where=1%3D1&geometry=", paste(as.numeric(map_bbox), collapse = ","), "&geometryType=esriGeometryEnvelope&inSR=4326")
pull_date <- format(Sys.Date(), "%B %d, %Y")
```

## Names and Color setup

After changing the same labels and colors across several figures, I
moved them into one setup chunk. Now the property-use map, waffle chart,
and zoning bars use the same colors. The demographic maps and
scatterplot also use the same color for each group.

``` r
use_labels <- c(
  A = "Agricultural", C = "Commercial", CC = "Commercial condominium",
  CR = "Commercial / residential", E = "Exempt", EC = "Exempt commercial",
  I = "Industrial", M = "Apartments", MA = "Marsh", R = "Residential",
  RC = "Residential / commercial", TH = "Townhouse", U = "Residential condominium",
  Unrecorded = "Unrecorded"
)

#Had to go set this since the red kept showing up and i was originaly going to have the VBNS overlayed and the red on red was bad. Decided not to do that so this wasnt super realvent but id already done it so didnt change it. 
use_colors <- c(
  A = "#1B9E77", C = "#A6CEE3", CC = "#1F78B4", CR = "#7570B3",
  E = "#B2DF8A", EC = "#33A02C", I = "#FDBF6F", M = "#FF7F00",
  MA = "#66A61E", R = "#756BB1", RC = "#CAB2D6", TH = "#E6AB02",
  U = "#6A3D9A", Unrecorded = "grey78"
)

race_fields <- c(
  "White\nResidents Share" = "white_alone",
  "Black or African American\nResidents Share" = "black_alone",
  "Hispanic or Latino\nResidents Share" = "hispanic_or_latino"
)

race_colors <- setNames(
  c("#377eb8", "#4daf4a", "#984ea3"),
  names(race_fields)
)

notice_color <- "red"
notice_outline <- "grey95"
missing_color <- "grey85"
```

## Data setup

The city and Census layers were easy to access because they were already
online. The property download checks that every requested record came
through, and the study box is used to keep properties whose
representative point falls inside it. The harder part was figuring out
how to connect the city’s property records to Census blocks.

``` r
property_url <- "https://baltegis.baltimorecity.gov/mapping/rest/services/CityView/RealProperty_OB/FeatureServer/0/query"
ids <- jsonlite::fromJSON(paste0(property_url, spatial_query, "&returnIdsOnly=true&f=json"))$objectIds
if (!length(ids)) stop("The city service returned no property IDs.")

# ChatGPT helped debug the city service's record limit in this query.
batches <- split(ids, ceiling(seq_along(ids) / 250))
property <- bind_rows(lapply(batches, function(ids) {
  url <- paste0(property_url, "?objectIds=", paste(ids, collapse = ","), "&outSR=4326&outFields=OBJECTID,BLOCKLOT,USEGROUP,ZONECODE&f=geojson")
  st_read(url, quiet = TRUE)
}))
stopifnot(nrow(property) == length(ids), setequal(property$OBJECTID, ids))

property_points <- property |>
  st_transform(26985) |>
  st_geometry() |>
  st_point_on_surface()

inside <- lengths(st_covered_by(property_points, study_box)) > 0
property_box <- property[inside, ] |>
  mutate(
    city_block = substr(trimws(BLOCKLOT), 1, 4),
    USEGROUP = coalesce(na_if(trimws(USEGROUP), ""), "Unrecorded"),
    ZONECODE = coalesce(na_if(trimws(ZONECODE), ""), "Unrecorded")
  )

vbn_url <- paste0(
  "https://baltegis.baltimorecity.gov/mapping/rest/services/Housing/DHCD_Open_Baltimore_Datasets/FeatureServer/1/query",
  spatial_query, "&outSR=4326&outFields=OBJECTID,NoticeNum&f=geojson"
)
vbn_box <- st_read(vbn_url, quiet = TRUE) |>
  st_transform(26985) |>
  st_filter(study_box, .predicate = st_covered_by)

census_url <- paste0(
  "https://p3eplmys2rvchkjx.svcs.arcgis.com/P3ePLMYs2RVChkJx/ArcGIS/rest/services/Maryland_Census_2020_Redistricting_Blocks/FeatureServer/0/query",
  spatial_query, "&outSR=4326&outFields=GEOID,P0010001,P0010003,P0010004,P0020002&f=geojson"
)
census_blocks <- st_read(census_url, quiet = TRUE) |>
  rename(
    block_geoid = GEOID, population = P0010001, white_alone = P0010003,
    black_alone = P0010004, hispanic_or_latino = P0020002
  ) |>
  distinct(block_geoid, .keep_all = TRUE) |>
  st_transform(26985)
```

## Map setups

The first four characters of `BLOCKLOT` identify the city block. I used
the location of each parcel point to find its Census block. Each city
block takes the values of the Census block that contains the most of its
matched parcel points. The demographic maps show those Census block
shares on parcel shapes.

``` r
map_view <- coord_sf(
  crs = st_crs(4326), xlim = map_bbox[c("xmin", "xmax")],
  ylim = map_bbox[c("ymin", "ymax")], expand = FALSE
)

# ChatGPT helped debug the match between city blocklots and Census blocks.
parcel_points <- st_sf(city_block = property_box$city_block, geometry = property_points[inside])
block_match <- parcel_points |>
  filter(!is.na(city_block), city_block != "") |>
  st_join(census_blocks, join = st_within, left = FALSE) |>
  st_drop_geometry() |>
  add_count(city_block, block_geoid) |>
  arrange(city_block, desc(n), block_geoid) |>
  distinct(city_block, .keep_all = TRUE) |>
  select(-n)

demographic_parcels <- property_box |>
  left_join(block_match, by = "city_block") |>
  mutate(across(all_of(unname(race_fields)), ~ .x / na_if(population, 0)))
```

## Chart setups

The waffle uses `justviz::round_sum100()` for the square counts and
`tidyr::uncount()` to make one row per square. The zoning bars show the
top half of zones by record count and include the use groups shown in
the waffle. The scatterplot uses populated Census blocks entirely inside
the study box.

``` r
property_table <- st_drop_geometry(property_box)

waffle_data <- property_table |>
  count(USEGROUP, sort = TRUE) |>
  mutate(tiles = justviz::round_sum100(100 * n / sum(n))) |>
  tidyr::uncount(tiles) |>
  mutate(x = (row_number() - 1) %% 10 + 1, y = 10 - (row_number() - 1) %/% 10)

stopifnot(nrow(waffle_data) == 100)
waffle_groups <- unique(waffle_data$USEGROUP)

top_zones <- property_table |>
  filter(ZONECODE != "Unrecorded") |>
  count(ZONECODE, name = "zone_total") |>
  arrange(desc(zone_total), ZONECODE) |>
  filter(row_number() <= ceiling(n() / 2))

zoning_mix <- property_table |>
  filter(USEGROUP %in% waffle_groups) |>
  count(ZONECODE, USEGROUP) |>
  inner_join(top_zones, by = "ZONECODE")

field_labels <- setNames(names(race_fields), unname(race_fields))

race_data <- census_blocks |>
  st_filter(study_box, .predicate = st_covered_by) |>
  st_drop_geometry() |>
  filter(population > 0) |>
  mutate(across(all_of(unname(race_fields)), ~ .x / population)) |>
  tidyr::pivot_longer(all_of(unname(race_fields)), names_to = "field", values_to = "share") |>
  mutate(group = unname(field_labels[field]))

race_means <- race_data |>
  group_by(group) |>
  summarise(mean_share = mean(share, na.rm = TRUE), .groups = "drop")
```

## Other functions

A few settings come up in every figure. I put the border, legend labels,
and export function here so I only have to change them once. Each PNG
takes its width and height from the chunk that makes it

``` r
figure_box <- theme(
  plot.title = element_text(face = "bold"),
  plot.background = element_rect(fill = "white", color = "black"),
  plot.margin = margin(16, 20, 16, 20)
)

property_source <- paste("Source: Baltimore City Real Property Information. Retrieved", pull_date)
census_source <- "Source: 2020 U.S. Census Redistricting Data for Maryland."

legend_labels <- function(codes) {
  labels <- coalesce(unname(use_labels[codes]), codes)
  labels[which(codes == "U")] <- "Res Condo"
  gsub("[[:space:]]+", "\n", labels)
}

plots_dir <- if (basename(getwd()) == "code") "../plots" else "plots"
dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)

save_chart <- function(plot, filename) {
  ggsave(file.path(plots_dir, filename), 
         plot = plot,
    width = knitr::opts_current$get("fig.width"),
    height = knitr::opts_current$get("fig.height"), 
    dpi = 300)
}

share_map <- function(group) {
  ggplot(demographic_parcels) +
    geom_sf(aes(fill = .data[[race_fields[[group]]]]), 
            color = NA) +
    geom_sf(data = vbn_box, 
            shape = 21, 
            fill = notice_color, 
            color = notice_outline, 
            size = 2.4, 
            stroke = .5) +
    map_view +
    scale_fill_gradient(
      low = missing_color, 
      high = race_colors[[group]], 
      na.value = missing_color,
      limits = c(0, 1), 
      breaks = c(0, .5, 1), 
      labels =scales::label_percent(), 
      name = NULL
    ) +
    labs(title = group) +
    theme_void() +
    theme(legend.position = "bottom", 
          plot.title = element_text(hjust = .5, 
                                    face = "bold"))
}
```

## Use map

The use map is central to this entire examination. The USEGROUP and its
types are representative of who what is making up the view of federal
hill. The fact it is mostly residential is surprizing i wish i could
have made a historic map with the same data to see its historic use.

``` r
use_map <- ggplot(property_box) +
  geom_sf(aes(fill = USEGROUP), 
          color = NA) +
  map_view +
  scale_fill_manual(
    values = use_colors, 
    labels = legend_labels, 
    name = NULL,
    guide = guide_legend(nrow = 4, 
                         theme = theme(legend.byrow = TRUE))) +
  theme_void() +
  theme(legend.position = "bottom")

use_figure <- wrap_plots(use_map) +
  plot_annotation(
    title = "The View from Federal Hill",
    subtitle = "Recorded property use around Federal Hill and the Inner Harbor",
    caption = property_source,
    theme = figure_box
  )

use_figure
```

<img src="03_final_draft_files/figure-commonmark/Use_Map-1.png"
data-fig-alt="Parcel map of recorded property use around Federal Hill and the Inner Harbor. Residential properties appear in purple. A four-row legend identifies the use groups." />

``` r
save_chart(use_figure, "green-federal-hill-property-use.png")
```

### Waffle

The waffle is the continuation of the USEGROUP examination where we can
get a better picture of the entire area if all buildings made a full
100% then we can see residential and residential condos take up 85%

``` r
waffle_key <- tibble::tibble(
  USEGROUP = waffle_groups,
  label = legend_labels(waffle_groups),
  y = seq(9.8, 1.1, length.out = length(waffle_groups))
)

waffle_chart <- ggplot() +
  geom_tile(data = waffle_data, 
            aes(x, y, fill = USEGROUP), 
            width = 0.9, 
            height = 0.9) +
  geom_tile(data = waffle_key, 
            aes(x = 11.1, y = y, fill = USEGROUP), 
            width = 0.55, 
            height = 0.55) +
  geom_text(data = waffle_key, 
            aes(x = 11.6, y = y, label = label), 
            hjust = 0, 
            size = 3, 
            lineheight = 0.85) +
  annotate("text", 
           x = 10.8, 
           y = 10.7, 
           label = "USEGROUP Types", 
           hjust = 0, 
           fontface = "bold", 
           size = 3.5) +
  scale_fill_manual(values = use_colors, guide = "none") +
  coord_equal(xlim = c(0.5, 16.5), 
              ylim = c(0.5, 11), expand = FALSE) +
  labs(title = "Recorded property use around the Inner Harbor", 
       subtitle = "Each square represents about 1% of property records",
       caption = property_source) +
  theme_void() +
  figure_box

waffle_chart
```

<img src="03_final_draft_files/figure-commonmark/Use_Waffle-1.png"
data-fig-alt="A 100-square waffle chart shows the mix of recorded property uses. A legend immediately to the right identifies the groups." />

``` r
save_chart(waffle_chart, "green-federal-hill-use-waffle.png")
```

## Stacked zoning bars

I originally was going to have a zoning map as well but it was pretty
redundet of the USEGROUPS and did little to improve the examination. By
setting it to a barchart and using the USEGROUPS as the scales i make a
clearer picture of what each zone is being used for.

  
This was very surprising to see that residential just dominated
everything.

``` r
zoning_chart <- ggplot(zoning_mix, 
                       aes(x = n, 
                           y = reorder(ZONECODE, 
                                       zone_total), 
                           fill = USEGROUP)) +
  geom_col() +
  scale_fill_manual(values = use_colors, 
                    breaks = waffle_groups, 
                    labels = legend_labels) +
  labs(
    title = "Property use within Inner Harbor zoning categories",
    subtitle = "Top half of zones by total property records.\nColors show the use groups in the waffle.",
    x = "\nCount of Property records in displayed by USEGROUP", y = NULL,
    fill = NULL, 
    caption = property_source
  ) +
  theme_minimal() +
  theme(legend.position = "bottom") +
  figure_box

zoning_chart
```

<img src="03_final_draft_files/figure-commonmark/Zoning_Bars-1.png"
data-fig-alt="Horizontal stacked bars show recorded property uses in the top half of zoning categories by property-record count. Colors match the property-use waffle chart." />

``` r
save_chart(zoning_chart, "green-federal-hill-zoning-use-mix.png")
```

## Scatterplot

The scatterplot is moving away from the state data into the DHCD census
data alowing for us to see who lives in this area as we didn’t expect so
many people to live here. The findings showing the averages of the
diffrent ethnic groups is more then 50% lower then white residents was
the absolute most surprising aspect.

``` r
race_chart <- ggplot(race_data, 
                     aes(x = population, 
                         y = share, 
                         color = group)) +
  geom_point(alpha = .65) +
  geom_hline(
    data = race_means,
    aes(yintercept = mean_share, 
        color = group),
    linetype = "dashed",
    show.legend = FALSE
  ) +
  geom_label(
    data = race_means,
    aes(x = -Inf, y = mean_share, 
        label = scales::percent(mean_share, 
                                accuracy = 0.1), 
        fill = group),
    inherit.aes = FALSE,
    hjust = -0.1,
    color = "white",
    fontface = "bold",
    linewidth = 0,
    show.legend = FALSE
  ) +
  scale_color_manual(values = race_colors, 
                     breaks = names(race_colors)) +
  scale_fill_manual(values = race_colors, 
                    guide = "none") +
  scale_y_continuous(limits = c(0, 1), 
                     labels = scales::label_percent()) +
  labs(
    title = "Race and ethnicity by Census block",
    subtitle = "Block population demographics around Federal Hill and the Inner Harbor",
    x = "Block Population by Count",
    y = "Precentage of Demographic\nBy Block",
    color = NULL,
    caption = census_source
  ) +
  theme_minimal() +
  theme(legend.position = "bottom") +
  figure_box

race_chart
```

<img
src="03_final_draft_files/figure-commonmark/Demographic_Scatterplot-1.png"
data-fig-alt="Scatterplot showing demographic shares by Census block population. Colored percentage labels at the left ends of the dashed lines show each group&#39;s average share across blocks." />

``` r
save_chart(race_chart, "green-federal-hill-demographic-scatterplot.png")
```

### Charts together

The waffle and zoning bars share the same use-group colors. The
scatterplot fills the row below them. I wanted to see it all together as
all the data is very much building a overall narrative.

``` r
no_chart_border <- theme(plot.background = element_blank())

race_points <- race_chart
race_points$layers <- Filter(
  function(layer) !inherits(layer$geom, c("GeomHline", "GeomLabel")),
  race_chart$layers
)

combined_charts <- wrap_plots(
  waffle_chart + labs(caption = NULL) + no_chart_border,
  zoning_chart + labs(caption = NULL) + theme(legend.position = "none") + no_chart_border,
  race_points + labs(caption = NULL) + no_chart_border,
  design = "AB\nCC",
  heights = c(1.2, 1)
) +
  plot_annotation(
    title = "Property Use and Population\nAround the Inner Harbor",
    subtitle = paste(
      "Residential and residential condominium records are the most common, followed by commercial records.",
      "Residential leads in R-8. Condominiums lead in C-5DC and C-2*.",
      "Commercial use makes up a sizable share in C-1.",
      sep = "\n"
    ),
    caption = paste(property_source, census_source),
    theme = figure_box + theme(
      plot.title = element_text(size = 32, 
                                face = "bold", 
                                margin = margin(b = 8)),
      plot.subtitle = element_text(size = 12, 
                                   lineheight = 1.15, 
                                   margin = margin(b = 12))
    )
  )

combined_charts
```

<img src="03_final_draft_files/figure-commonmark/Combined_Charts-1.png"
data-fig-alt="A waffle chart shows that residential and residential condominium records are the most common, followed by commercial records. Stacked bars show the mix of uses by zoning category. The scatterplot compares demographic shares across Census blocks of different sizes." />

``` r
save_chart(combined_charts, "green-federal-hill-summary-charts.png")
```

## Race map

Since there was a race scatterplot i also wanted to see what that looked
like mapped. This is where the blocks were assinged to the blocklots.
What i see here is that vacancies outline the areas where white and
black residnets start to overlap.

``` r
demographic_row <- wrap_plots(lapply(names(race_fields), 
                                     share_map), 
                              nrow = 1)

notice_key <- ggplot() +
  annotate("text", 
           x = 0.56, 
           y = 0.5, 
           label = "Open Vacant Building Notices", 
           hjust = 1) +
  annotate("point", 
           x = 0.575, 
           y = 0.5, 
           shape = 21, 
           fill = notice_color, 
           color = notice_outline, 
           size = 3.2, 
           stroke = 0.5) +
  coord_cartesian(xlim = c(0, 1), 
                  ylim = c(0, 1), 
                  expand = FALSE) +
  theme_void()

race_map <- wrap_plots(demographic_row, 
                       notice_key, 
                       ncol = 1, 
                       heights = c(1, 0.1)) +
  plot_annotation(
    title = "Race and Ethnicity Around the Inner Harbor",
    subtitle = "Colors show shares of Census block residents. Gray shows 0% or missing data.",
    caption = paste(census_source, "Open Vacant Building Notices retrieved", pull_date),
    theme = figure_box
  )

race_map
```

<img src="03_final_draft_files/figure-commonmark/Race_Map-1.png"
data-fig-alt="Three maps show White alone, Black or African American alone, and Hispanic or Latino shares on parcel shapes. Gray shows zero percent or missing data. Red dots with light outlines show open Vacant Building Notices." />

``` r
save_chart(race_map, "green-federal-hill-race-and-ethnicity.png")
```

## Conclusion

I started with Harvey’s question about how the view from Federal Hill
came to be. What surprised me most was how much housing shows up in the
property records. Residential and residential condominium records
account for about 85% of the study area’s records. R-8 is mostly
residential, while residential condos are common in C-5DC and C-2\*.
Commercial use makes up a larger share in C-1. Seeing those patterns
side by side helped me understand how much the mix of uses can change
within a short distance of the harbor.

The demographic maps brought me back to the people who live around the
view. The open notices show where the city has documented vacant
buildings, but the maps leave open the question of how those notices
relate to the surrounding population. A historical property-use map
would help me see which patterns have changed since Harvey wrote about
Baltimore. That would give me a better starting point for asking who the
next round of waterfront redevelopment will serve.  

#### Data sources

- [Baltimore City Real Property
  Information](https://baltegis.baltimorecity.gov/mapping/rest/services/CityView/RealProperty_OB/FeatureServer/0)
- [Maryland Department of Assessments and Taxation use-group
  definitions](https://dat.maryland.gov/Documents/Accessible%20Documents/Real%20Property%20Reports/AIMS%201%20%26%202%20Reports/Combined%20AIMS%201%20%26%202%20July%202026_0625-A.pdf)
- [Baltimore City Open Vacant Building
  Notices](https://baltegis.baltimorecity.gov/mapping/rest/services/Housing/DHCD_Open_Baltimore_Datasets/FeatureServer/1)
- [2020 U.S. Census Redistricting Data for
  Maryland](https://p3eplmys2rvchkjx.svcs.arcgis.com/P3ePLMYs2RVChkJx/ArcGIS/rest/services/Maryland_Census_2020_Redistricting_Blocks/FeatureServer/0)
- [David Harvey, “A View from Federal Hill,” in *The Baltimore
  Book*](https://tupress.temple.edu/books/the-baltimore-book)

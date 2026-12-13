---
title: Technical notes
author: Your name here
date: 2026-12-01
---

(This doesn't have to be the structure you use, just some guidelines)
 
## Data

- Study Area
  - The study box came from USGS EarthExplorer and covers Federal Hill, the 
    Inner Harbor, and part of Dwotown. The coordinates in map_bbox keep the 
    data pulls and maps at the same extent. The box is in WGS 84. The spatial 
    joins use Maryland State Plane meters (EPSG:26985).
- Property records 
  - The download uses OBJECTID to check which records came through. BLOCKLOT 
    groups parcels by city block, and USEGROUP and ZONECODE supply the 
    categories for the map and charts. Counts are by proprty record because 
    several condo records can share one footprint. The code U means residential
    condominium. Blank and missing codes appear as Unrecorded. 
- Notices and demographics
  - The demographic maps draw red points from the city’s open Vacant Building
    Notices layer. The demographic figures use 2020 Census block counts for 
    total population, White alone, Black or African American alone, and 
    Hispanic or Latino. The city layers can change between renders.

## Code

1. Set the study box before loading any layers. An early render failed because 
    the land-cover chunk used map_bbox before it existed. Moving the box into 
    setup made the notebook run in order. A representative point inside each 
    property shape determines whether the record falls inside the box.
2. Download properties in batches. The first version used a single request. 
    The server reported more records than it could return in one response, so 
    the revised query pulls the IDs first and downloads groups of 250. The 
    check at the end compares the downloaded IDs with the requested IDs. The 
    earlier check found 8,834 records intersecting the box and 8,695 after 
    filtering representative points.
3. Match city blocks to Census blocks. The first four characters of BLOCKLOT 
    group properties by city block. A spatial join matches the representative 
    points to Census block polygons. Each city block takes the Census block 
    with the most matched points. The map repeats that block’s share across its
    matched parcels. The scatterplot uses Census blocks directly so each block 
    counts once. Zero population gives no share. On the maps, both a zero share 
    and a missing share appear gray.
4. Keep the property-use map focused. Early sketches put zoning and use maps 
    side by side with notice points on both. The zoning comparison moved to the
    bars, leaving the final use map focused on recorded property uses. 
    Residential stays purple across the map, waffle, and bars.
5. Turn the use count chart into a waffle. justviz::round_sum100() rounds the 
    shares to 100 squares, and tidyr::uncount() makes one row per square. 
    Drawing the key just beside the grid keeps the colors close to their labels.
    Groups that round to zero squares are left out of the waffle and the 
    stacked bars.
6. Use stacked bars for zoning. The chart ranks zoning categories by all 
    property records and keeps the top half. The bars break those records down 
    by the use groups shown in the waffle. Because some small use groups are 
    omitted, the bar lengths represent records in the displayed groups.
7. Use matching colors for demographics. Each share divides the group’s count 
    by the block’s total population. The scatterplot shows block population on 
    the x-axis and the group’s share on the y-axis. The dashed lines average 
    the shares across populated blocks, with each block weighted equally. The 
    three map scales use the same colors as the scatterplot at their high ends.
    Red points with light outlines show open notices.
8. Set figure styles and exports once. Shared labels and colors are near the 
    top of the notebook. Each individual figure has a source caption, alt text,
    and a ggsave() call that reads its size from the chunk. patchwork puts the
    waffle and bars above the scatterplot. The overview places the use map 
    first, the charts next, and the demographic maps last.

## Potential improvements / possible next steps

- Compare the current property-use map with a historical map using comparable
    use categories. That comparison could show what changed around Harvey’s 
    landmarks.
- Check the city-block matches that span several Census blocks. A closer 
    parcel-level comparison could show how much the most-matches rule changes
    the map.
- Test whether the apparent overlap between notices and demographic patterns 
    holds when comparing notice rates across areas. The map shows where to 
    start that comparison.

## Other notes

- 01_eda.qmd contains the exploratory work. 02_sketches.qmd contains the design 
    alternatives. 03_final_draft.qmd contains the figures and exports. A fresh 
    render reruns the live queries and writes the PNGs to plots/.
- ChatGPT helped debug the bounding-box order, record limits, Census joins, and 
    color-scale labels. It also assisted with drafting and revising figure code.

#' Draw a map of locations coloured by a variable, with isobaths, elevation lines, landmass, and EEZ boundaries
#'
#' Draws the locations of one or several individuals on a map, with every location
#' coloured by a variable in the data, e.g. bottom depth, water temperature, days since
#' tagging (numeric: continuous colour gradient), or a group such as sex or size class
#' (categorical: one colour per group). Movement paths can be added below the locations
#' in a single colour via \code{add_path} (by default no paths are drawn).
#' This is the 'sister function' to \code{plot_track_map()} in vhtoolbox, which colours the paths by
#' individual or group on a raster basemap. Extent, projection, land, EEZ, scale bar, 
#' north arrow, saving and citation options are the same. 
#' Unlike \code{plot_track_map()}, there is no bathymetry or topography raster: 
#' the colours of the map belong to the locations only, and depth and elevation
#' can be shown as contour lines instead. Optional layers are downloaded automatically: 
#' isobaths (depth contour lines, from NOAA ETOPO 2022 via \code{marmap}), elevation 
#' lines on land (from AWS Terrain Tiles via \code{elevatr}), land with or without 
#' country borders (at 1:10m to 1:110m, via \code{rnaturalearth}) and EEZ boundary 
#' lines (Marine Regions). Land can be drawn on top of the locations (e.g. for exclusively
#' swimming animals) or below them (e.g. for seals, birds, etc.; via the 
#' parameter \code{land_on_top}). Downloads are stored in \code{cache_dir} and reused by later calls (with the default \code{tempdir()} only within the same R session).
#' The map extent is the bounding box of the locations plus the parameter \code{plot_buffer}
#' (via \code{get_buffered_bbox()}).
#'
#' @param data Data frame or tibble with one row per location.
#' @param colour_by Character. Name of the column that sets the fill colour of the
#'   locations, e.g. \code{"depth"}. No default, must be given. A numeric column gives a
#'   continuous colour gradient; a character, factor or logical column gives one colour
#'   per group. Date/time columns must be converted to numbers first (see Details).
#' @param id_col Character. Name of column that contains individual IDs if multiple
#'   tracked animals in data. Only used with \code{add_path = TRUE} (one path per ID) 
#'   or with \code{date_col} (for sorting). Default \code{"id"}.
#' @param lat_col Character. Name of column containing latitudes (in decimal degrees, WGS84).
#'   Default \code{"lat"}.
#' @param lon_col Character. Name of column containing longitudes (in decimal degrees, WGS84).
#'   Default \code{"lon"}.
#' @param date_col Character or \code{NULL}. Name of column containing timestamp information
#'   for each location. If given, the data are automatically sorted by unique values in \code{id_col} 
#'   and date before drawing, so the paths connect the locations in time order (and later
#'   locations are drawn on top of earlier ones). Not needed if the data are already
#'   arranged by id and timestamp. Default \code{NULL}, i.e. the rows are drawn in their
#'   current order.
#' @param colours Optional colours for \code{colour_by}. If the variable you colour by
#'   is categorical: provide a vector with one colour per group, ideally
#'   named, e.g. \code{c(female = "#E9BE00", male = "#9E3230")}. If the variable you colour by
#'   is numerical, provide the colours of the gradient (low to high values).
#'   Default is \code{NULL}: which uses colours from \code{col_range}.
#' @param col_range Used when \code{colours = NULL}. Either the name of a viridis palette
#'   (\code{"viridis"}, \code{"magma"}, \code{"inferno"}, \code{"plasma"},
#'   \code{"cividis"}, \code{"rocket"}, \code{"mako"}, \code{"turbo"}; via
#'   \code{viridisLite::viridis()}), or a character vector of 2 to 4 colours (start colour,
#'   optional 1-2 middle colours, and end colour). If \code{colour_by} is numeric, the
#'   2 to 4 colours are the stops of the gradient (low to high values); if categorical,
#'   one colour per group is calculated with \code{my_color_range()}.
#'   Please also see documentation of \code{my_color_range()}. Default \code{"viridis"}.
#' @param colour_limits Numeric vector \code{c(min, max)} or \code{NULL}. Only for a
#'   numeric \code{colour_by}: the values at the two ends of the colour gradient.
#'   Default \code{NULL}: range of \code{colour_by} in \code{data}. Set it to keep the same
#'   colour for the same value across several maps, e.g. one map per individual
#'   (see Details and examples). Locations with values outside the limits are drawn in
#'   \code{na_col} (a warning will be provided).
#' @param na_col Character. Fill colour of locations where \code{colour_by} is \code{NA}
#'   (e.g. no depth value for locations on land cells), and of numeric values outside
#'   \code{colour_limits}. Default \code{"grey50"}.
#' @param legend_title Character. Title of the colour legend. Default: \code{colour_by}.
#' @param legend_labels Labels of the colour legend, e.g. \code{c("female", "male")}.
#'   Default \code{ggplot2::waiver()} (i.e. automatic use of the values of \code{colour_by}).
#' @param legend_reverse Logical. Default \code{FALSE}: low values at the bottom of the
#'   colour bar (numeric) or groups in their normal order (categorical). If \code{TRUE}:
#'   the order is reversed, e.g. 0 m at the top of a depth legend.
#' @param point_legend Logical. Default \code{TRUE}: legend for \code{colour_by}.
#'   If \code{FALSE}: no legend for the locations is drawn.
#' @param legend_position Position of all legends: Default \code{"right"}. Other options are
#'   \code{"left"}, \code{"top"}, \code{"bottom"}, or \code{"inside"} (but then set
#'   \code{theme(legend.position.inside = c(x, y))} afterwards) or \code{"none"} (no
#'   legends at all).
#' @param point_outline Character. Outline colour of the location points (shape 21).
#'   Default \code{"black"}. If no outline should be drawn choose \code{"transparent"}.
#' @param point_size Numeric. Size of the location points. Default \code{2}.
#' @param point_stroke Numeric. Width of the outline of the location points. Using \code{0}
#'   removes the outline. Default \code{0.2}.
#' @param add_path Logical. Default \code{FALSE}. With the default only the locations 
#'   are drawn. If \code{TRUE}, then the movement path of each individual (\code{id_col}) 
#'   is drawn underneath the locations points. Colour can be defined via \code{path_col}.
#' @param path_col Character. Colour of the movement paths. Default \code{"black"}.
#'   Ignored with \code{add_path = FALSE}.
#' @param path_linewidth Numeric. Line width of the paths. Default \code{0.3}.
#' @param plot_buffer Numeric. Must be >= 0. Degrees added on every side of the
#'   bounding box of the locations (\code{buffer} of \code{get_buffered_bbox()}).
#'   Default \code{1}. Ignored when \code{bbox} is given.
#'   Please also see documentation for \code{get_buffered_bbox()}.
#' @param bbox Optional fixed map extent: a list (or named vector) with \code{lon1},
#'   \code{lon2}, \code{lat1}, \code{lat2}, e.g. from \code{get_buffered_bbox()} on all
#'   individuals. Use it for several maps with the same extent (e.g. one map per
#'   individual): the grids for isobaths and elevation lines and the EEZ are then
#'   downloaded once and read from \code{cache_dir} for all maps. Locations 
#'   outside \code{bbox} give a warning. Default \code{NULL}, i.e. extent from 
#'   \code{data} plus \code{plot_buffer}.
#' @param map_crs Map projection. Default \code{NULL}, i.e. no projection, longitude/latitude
#'   (WGS84, EPSG:4326). If set as \code{"aeqd"}: azimuthal equidistant projection centered 
#'   on the map, i.e. distances from the map centre are true and the scale is nearly constant
#'   across regional maps. Can use any CRS that \code{sf::st_crs()} understands,
#'   e.g. \code{32612} or \code{"EPSG:32612"} (UTM zone 12N). A projection is
#'   recommended with \code{add_scalebar = TRUE} on maps that span
#'   more than a few degrees of latitude (see Details). Axis labels stay in degrees.
#' @param add_isobaths Logical. Default \code{FALSE}. If \code{TRUE}: depth contour lines
#'   (isobaths) at \code{isobath_depths} are drawn, from the NOAA ETOPO 2022 grid via
#'   \code{marmap::getNOAA.bathy()}. This needs internet the first time.
#' @param isobath_depths Numeric. Depths of the isobaths in meters, as positive numbers, e.g.
#'   \code{c(200, 1000)}. Default \code{200}.
#' @param isobath_col Character. Colour of the isobaths. Default \code{"grey40"}.
#' @param isobath_linewidth Numeric. Line width of the isobaths. Default \code{0.25}.
#' @param isobath_labels Logical. Default \code{FALSE}. If \code{TRUE}: each isobath is
#'   labelled with its depth (e.g. "200 m"), written into a gap in the line (via
#'   \code{geomtextpath::geom_textcontour()}; needs the R package \code{geomtextpath}).
#'   Size set by \code{label_text_size}. See Details.
#' @param bathy_res Numeric. Resolution of the NOAA ETOPO 2022 grid used for the isobaths,
#'   in arc-minutes (1 arc-minute is about 1.85 km). Default \code{1}. Ignored with
#'   \code{add_isobaths = FALSE}. Please also see documentation of
#'   \code{marmap::getNOAA.bathy()}.
#' @param add_elev_lines Logical. Default \code{FALSE}. If \code{TRUE}, then elevation contour
#'   lines on land at \code{elev_line_heights} are drawn, from AWS Terrain Tiles via
#'   \code{elevatr::get_elev_raster()} (resolution is set by \code{elev_zoom}). This needs the R
#'   package \code{elevatr} and internet the first time. Lines are drawn on top of the
#'   land fill (see Details).
#' @param elev_line_heights Numeric. Heights of the elevation lines in meters above sea level,
#'   as positive numbers. Default \code{c(500, 1000, 2000)}.
#' @param elev_line_col Character. Colour of the elevation lines. Default \code{"tan4"}.
#' @param elev_line_linewidth Numeric. Line width of the elevation lines. Default
#'   \code{0.25}.
#' @param elev_line_labels Logical. Default \code{FALSE}. If \code{TRUE} then each elevation
#'   line is labelled with its height (e.g. "1000 m"). See \code{isobath_labels}.
#' @param elev_zoom Numeric. Zoom level (1 to 14) of the elevation grid from
#'   \code{elevatr}. The higher the value the finer the resolution. The download grows 
#'   about 4 times with every step. Cell size is about 1.2 km at zoom 7, 300 m at zoom 9 
#'   and 75 m at zoom 11 (at the equator, smaller towards the poles). 
#'   Default \code{7}. Ignored with \code{add_elev_lines = FALSE}. This corresponds 
#'   to the parameter 'z' in \code{elevatr::get_elev_raster()}. See Details.
#' @param label_text_size Numeric. Font size (in pt, as \code{axis_text_size}) of the
#'   isobath and elevation line labels. Default \code{8}. Ignored with
#'   \code{isobath_labels = FALSE} and \code{elev_line_labels = FALSE}.
#' @param bg_col Background colour of the map panel, i.e. the colour of the sea (and of
#'   land with \code{add_land = FALSE}). Default \code{"white"}.
#' @param add_land Logical. Default \code{TRUE}, i.e. a land layer is added, from Natural
#'   Earth or GSHHG (see \code{land_source}). Please see documentation for
#'   \code{rnaturalearth::ne_countries()} and \code{get_gshhg_land()}.
#' @param land_source Character. Source of the land layer. Default \code{"naturalearth"}:
#'   Natural Earth via \code{rnaturalearth} at \code{land_res}, fast and with current
#'   country borders, good for regional maps. \code{"gshhg"}: GSHHG coastline via
#'   \code{get_gshhg_land()} at \code{gshhg_res}, much more detailed, for single islands,
#'   bays and lagoons (e.g. Bimini, The Bahamas). See Details.
#' @param land_res Resolution/scale of the Natural Earth land layer. Default \code{10}
#'   (1:10m, most detailed, for regional maps), \code{50} (1:50m) or \code{110}
#'   (1:110m, coarse, for ocean-basin or world maps; small islands are missing).
#'   Please also see documentation for \code{ne_countries()} in \code{rnaturalearth}.
#'   Only used with \code{land_source = "naturalearth"}.
#' @param gshhg_res Character. Resolution of the GSHHG land layer. Default \code{"auto"}.
#'   Choose between \code{"auto"}, \code{"f"} (full), \code{"h"} (high), \code{"i"} (intermediate),
#'   \code{"l"} (low) or \code{"c"} (crude). \code{"auto"} chooses by the longer side of
#'   the map extent: below 2 degrees full, below 10 degrees high, below 30 degrees
#'   intermediate, below 90 degrees low, otherwise crude. Only used with
#'   \code{land_source = "gshhg"}.
#' @param gshhg_lakes Logical. Default \code{FALSE}: lakes are part of the land (GSHHG
#'   level 1). If \code{TRUE}: lakes are cut out and islands in lakes are added back, e.g.
#'   when working with freshwater species. Only used with \code{land_source = "gshhg"}.
#' @param land_borders Logical. Default \code{TRUE}: print land layer with country borders.
#'   If \code{FALSE} landmasses are drawn without borders only. Country borders 
#'   are always sourced from Natural Earth. With \code{land_source = "naturalearth"}
#'   Land and borders come together from the NE countries polygons (admin_0_countries), 
#'   at land_res (10, 50 or 110). Each country is its own polygon, so the borders are 
#'   its outlines. With \code{land_source = "gshhg"} the borders are lines from 
#'   the Natural Earth 1:10m layer "admin_0_boundary_lines_land" (see Details).
#' @param land_on_top Logical. Default \code{FALSE}, i.e. land is drawn below 
#'   the locations, so locations on land are visible (e.g. seals, turtles
#'   that will go on land to nest, terrestrial animals such as wolves).
#'   If \code{TRUE}, then the land layer is drawn on top of the locations and paths, so
#'   locations and paths on land are hidden (e.g. for marine animals, where positions on
#'   land are wrongful locations or paths cut across land). Ignored with \code{add_land = FALSE}.
#' @param land_fill Character. Fill colour of the land layer. Default \code{"gray80"}.
#' @param land_col Character. Outline colour of the land layer. Default \code{"black"}.
#' @param land_linewidth Numeric. Outline width of the land layer. Default \code{0.75}.
#' @param add_eez Logical. Default \code{TRUE}: EEZ boundary lines from Marine Regions
#'   (layer "eez_boundaries", lines only) are added. Needs internet the first time.
#'   Please also see https://geo.vliz.be/geoserver/web/?0.
#' @param eez_col Character. Colour of the EEZ lines. Default \code{"black"}.
#' @param eez_linewidth Numeric. Width of the EEZ lines. Default \code{0.25}.
#' @param eez_linetype Character. Line type of the EEZ lines. Default \code{"solid"}.
#' @param eez_baseline_col Character. Colour of the baselines in the EEZ layer (\code{line_type}
#'   "Straight baseline" or "Archipelagic baseline", e.g. The Bahamas). Baselines
#'   are not EEZ limits: territorial sea and EEZ are measured from them.
#'   Default \code{NULL} (or \code{NA}): baselines are not drawn. Give a colour
#'   (e.g. \code{"gray45"}) to draw them below the EEZ lines, with \code{eez_linewidth}
#'   and \code{eez_linetype}.
#' @param add_scalebar Logical. Add a scalebar in km. Default \code{FALSE}.
#'   If \code{TRUE}: scale bar added. Please also see R package (\code{ggspatial}).
#' @param scalebar_loc Character. Position of the scale bar. Choose between \code{"bl"},
#'   \code{"br"}, \code{"tl"} or \code{"tr"} for bottom-left, bottom-right, top-left,
#'   or top-right, respectively. Default \code{"bl"}.
#' @param scalebar_width Numeric. Number between 0 and 1. Approximate length of the scale bar as
#'   fraction of the map width (\code{width_hint} of \code{ggspatial::annotation_scale()});
#'   ggspatial rounds it down to a round distance (1, 2, 5 x 10^n km). Default \code{0.3}.
#' @param scalebar_linewidth Numeric. Line width of the outline of the scale bar boxes. Default
#'   \code{0.3}.
#' @param scalebar_text_size Numeric. Size of the scale bar text, relative to the default
#'   (\code{text_cex}). Default \code{1.0}.
#' @param scalebar_cols Character vector. Two colours of the alternating scale bar boxes. Default
#'   \code{c("black", "white")}.
#' @param add_northarrow Logical. Add a north arrow to the map. Default \code{FALSE}.
#'   If \code{TRUE}: north arrow from \code{ggspatial::annotation_north_arrow}
#'   is added. Please also see documentation of \code{ggspatial::annotation_north_arrow}.
#' @param northarrow_loc Character. Position of the north arrow, as \code{scalebar_loc}. Default
#'   \code{"tr"}, i.e. top-right.
#' @param northarrow_style Character. Style of the north arrow. Choose between
#'   \code{"orienteering"} (default), \code{"fancy_orienteering"}, \code{"nautical"},
#'   or \code{"minimal"}. See \code{ggspatial::north_arrow_*()} for the different styles.
#' @param northarrow_size Numeric. Height and width of the north arrow in cm. Default \code{1.0}.
#' @param title Character. Optional map title. Default \code{NULL} (i.e. no title).
#' @param title_size Numeric. Font size of the title. Default \code{16}.
#' @param axis_text_size Numeric. Font size of the axis labels. Default \code{15}.
#' @param legend_title_size Numeric. Font size of the legend titles. Default \code{12}.
#' @param legend_text_size Numeric. Font size of the legend labels. Default \code{10}.
#' @param font_family Character. Font of all text, including scale bar and north arrow. Default
#'   \code{"sans"}.
#' @param save_map Logical. With \code{TRUE} the map is saved as a file with
#'   \code{ggplot2::ggsave()}. Default \code{FALSE}.
#' @param savedir Directory to save the map in. Default \code{tempdir()}, i.e.
#'   lost when R closes. Change this to your own folder, e.g. \code{file.path("save_here", "Maps")}.
#'   No terminal slash needed (removed if given). Auto-created if it doesn't exist.
#' @param filesavename Character. File name including extension. The extension sets the file type (e.g.
#'   \code{".png"}, \code{".tiff"}, \code{".pdf"}). Default is set as today's date +
#'   \code{"_location-map.png"}, e.g. \code{"2026-11-30_location-map.png"}. An existing file
#'   with the same name is overwritten.
#' @param save_width Numeric. Width of the saved file. Default \code{21}.
#'   Unit is set by \code{save_units}.
#' @param save_height Numeric. Height of the saved file. Default \code{21}.
#'   Unit is set by \code{save_units}.
#' @param save_units Character. Unit of \code{save_width} and \code{save_height}.
#'   Default \code{"cm"}
#' @param save_dpi Numeric. Resolution of the saved file as dpi. Default \code{150}.
#' @param cache_dir Folder where downloads (ETOPO and elevatr grids, EEZ, land) are stored and looked
#'   up again. Default \code{tempdir()}. The downloads are reused within the same R session
#'   but deleted when R closes. For a permanent cache (e.g. for offline use, reproducibility) use
#'   your own folder, e.g. \code{file.path("Project", "Data_input", "Map_layers")}. No
#'   terminal slash needed (removed if given). Auto-created if it doesn't exist.
#' @param cite Logical. Print citation information for dependencies and downloaded files.
#'   Default \code{TRUE}: a message lists the citations of the
#'   downloaded data used in the map (with download date taken from the cached file, grid
#'   resolution and layer name) and, for reproducibility, the map extent and the versions
#'   of R and of the packages used. Switch off with \code{FALSE} or \code{suppressMessages()}.
#'
#' @return A \code{ggplot} object. It is not printed, so further layers or \code{theme()}
#'   settings can be added. With \code{save_map = TRUE} the map is also written to
#'   \code{savedir}. Caution: layers added afterwards are not in that file. If this
#'   is wanted, map needs to be saved again with \code{ggplot2::ggsave()} after 
#'   adding additional layers.
#'
#' @details
#'   1. Order of the different layers from bottom to top is: isobaths, EEZ lines,
#'   landmasses, elevation lines, movement paths, locations. Land is drawn below the
#'   locations, so locations and paths on land are visible. With
#'   \code{land_on_top = TRUE} the order is: isobaths, EEZ lines, movement paths,
#'   locations, landmasses, elevation lines, so locations on land are hidden. Elevation
#'   lines are always directly on top of the landmasses, otherwise the land fill would
#'   hide them. Paths (\code{add_path = TRUE}) are always below the locations, so the
#'   colours of the locations stay visible.
#'
#'   2. Colours of the locations. A numeric \code{colour_by} gives a continuous gradient
#'   (from \code{colours}, a viridis palette, or the 2 to 4 colours in \code{col_range}).
#'   A character, factor or logical \code{colour_by} gives one colour per group (from
#'   \code{colours}, a viridis palette, or \code{my_color_range()}); for a factor the
#'   order of its levels is kept. Date and time columns (Date, POSIXct, difftime) are not
#'   accepted, because every timestamp would become its own group: convert them to a
#'   number first, e.g. days since the first location (see examples). Locations with
#'   \code{NA} in \code{colour_by} are drawn in \code{na_col}. The variable is used as it
#'   is: e.g. for depths stored as negative numbers, add a column with positive depths
#'   first, if the legend should show positive values.
#'
#'   3. Axis labels. Longitudes are labelled W/E and latitudes S/N (e.g. -110 is
#'   "110 degrees W"), so the function works anywhere on the globe.
#'
#'   4. Map extent. Using \code{get_buffered_bbox()} plus \code{plot_buffer},
#'   the map extent is clipped to -180 to 180 and -90 to 90. Tracks that cross
#'   the antimeridian (180 degrees) are not supported.
#'
#'   5. Several maps, e.g. one per individual: each call only sees the individuals in its
#'   own \code{data}. Two consequences:
#'   \itemize{
#'     \item Extent: each map gets its own extent and therefore its own ETOPO, elevatr and
#'       EEZ download. Give all maps the same \code{bbox} (e.g. \code{get_buffered_bbox()} on
#'       all individuals) to download once and keep the same extent.
#'     \item Colours: a numeric gradient is stretched over the range of the values in each
#'       call, so the same colour means a different value in every map. Calculate the
#'       range once for all individuals and pass it to \code{colour_limits} (see examples).
#'       For a categorical \code{colour_by} with \code{colours = NULL}, the colours are
#'       recalculated for the groups present in each call; to keep them consistent, give
#'       \code{colours} named by group.
#'   }
#'
#'   6. ETOPO grid download (isobaths). \code{marmap::getNOAA.bathy()}
#'   saves its download as \code{tmp.tif} in the working directory. The function 
#'   therefore switches the working directory to \code{cache_dir} during the download 
#'   and back afterwards (also on error), because in synced or network folders the file can be corrupted while it is read
#'   ("GDAL error 1", "[readValues] cannot read values"). Keep \code{cache_dir} on a local,
#'   non-synced drive (the default \code{tempdir()} is). \code{getNOAA.bathy()} rounds the
#'   requested area to 0.1 degree, which can cut up to 0.05 degree off a side; the area is
#'   therefore rounded outward and widened by 0.1 degree on each side, so the contour
#'   lines always reach the map edges. The map limits are not changed.
#'
#'   7. Coordinate system and scale bar. Without \code{map_crs} the map is drawn in
#'   longitude/latitude (WGS84, EPSG:4326). There, one degree of longitude gets shorter
#'   towards the poles (about 107 km at 15 degrees N, 91 km at 35 degrees N), so a scale bar
#'   is only correct at its own latitude. On maps spanning multiple degrees of latitude
#'   the R package \code{ggspatial} reports "Scale on map varies by more than 10\%,
#'   scale bar may be inaccurate". With \code{map_crs} (e.g. \code{"aeqd"} or a UTM zone)
#'   all layers are projected, i.e. locations and EEZ with \code{sf::st_transform()},
#'   land after cropping to the map area, the ETOPO and elevatr grids with
#'   \code{terra::project()} (bilinear) before the contour lines are calculated.
#'   The map then shows the smallest rectangle around the requested lon/lat extent,
#'   and the grids, EEZ and landmasses are downloaded for the lon/lat range of that
#'   rectangle (slightly larger than without projection, so a separate cache file).
#'   If neither land nor EEZ is drawn, the CRS is set explicitly so that scale bar
#'   and north arrow work.
#'
#'   8. Isobaths and elevation lines. Both are contour lines (\code{ggplot2::geom_contour()}), 
#'   from two sources:
#'   \itemize{
#'     \item Isobaths: NOAA ETOPO 2022 (via \code{marmap}), the better source for the
#'       sea floor, at \code{bathy_res}. The download is stored as
#'       \code{marmap_coord_...csv} in \code{cache_dir}; an identical request (same extent
#'       and resolution) is read from that file.
#'     \item Elevation lines: AWS Terrain Tiles (via \code{elevatr}), which are much finer
#'       on land than ETOPO at higher zoom levels (\code{elev_zoom}). The grid is
#'       downloaded for the map extent with \code{clip = "bbox"} and stored as
#'       \code{elevatr_aws_z<zoom>_<extent>.tif} in \code{cache_dir}; an identical request
#'       is read from that file. On large maps zoom 7 is about as fine as ETOPO at
#'       1 arc-minute. Higher zoom levels pay off on smaller maps. Keep the zoom moderate
#'       for large areas as high zoom levels over a whole region mean large downloads and
#'       very detailed lines, which are slow to draw.
#'   }
#'   The lines follow the resolution of their grid: coarser grids give smoother, less
#'   exact lines, and in steep terrain or on small islands lines can be missing. The
#'   grids and the coastline (Natural Earth or GSHHG) come from different sources, so shallow
#'   isobaths and low elevation lines can touch or cross the coastline in places. Depths
#'   or heights that do not occur in the map area give no line (and also no warning).
#'   Labels (\code{isobath_labels}, \code{elev_line_labels}) are drawn with
#'   \code{geomtextpath::geom_textcontour()} as one label per line piece, written into a gap
#'   in the line and following its curve (smoothed with \code{text_smoothing = 30}, so that the
#'   letters stay readable on jagged lines). Labels longer than their line piece (e.g.
#'   around small islands or seamounts) are left out (\code{remove_long = TRUE}). The label
#'   has the colour of its line. On strongly bent lines, geomtextpath can warn that
#'   letters may be displaced; a smaller \code{label_text_size} helps.
#'
#'   9. Borders for the Exclusive Economic Zones (EEZ) are downloaded from the
#'   Marine Regions web service (WFS) for the map extent only and stored as
#'   \code{eez_boundaries_<extent>.geojson} in \code{cache_dir}. Besides EEZ limits
#'   (200 NM lines, treaty and median lines, etc.) this layer contains straight and
#'   archipelagic baselines (\code{line_type}), which are only drawn with
#'   \code{eez_baseline_col}.
#'
#'   10. Landmasses. Land layers are downloaded with \code{rnaturalearth::ne_download()},
#'   which does not need the package \code{rnaturalearthhires}, and stored as GPKG
#'   in \code{cache_dir}; later calls read it with \code{ne_load()}.
#'   If the download fails (e.g. offline), the local countries layer is used if
#'   the matching package is installed (only for \code{land_borders = TRUE}):
#'   \code{rnaturalearthhires} for \code{land_res = 10}, \code{rnaturalearthdata}
#'   for \code{50}, \code{rnaturalearth} itself for \code{110}.
#'   With \code{land_source = "gshhg"} the land comes from GSHHG via \code{get_gshhg_land()}
#'   instead: only the four files of the land layer at the chosen resolution are downloaded
#'   once from the NOAA NCEI archive (full about 200 MB, high about 66 MB, intermediate
#'   about 15 MB), not the whole GSHHG zip, and stored in \code{cache_dir} (use a permanent
#'   folder for the full resolution). Only the shapes in the map area are read, with a
#'   small margin (at least 0.05, at most 1 degree; set automatically), so the cut 
#'   edges lie outside the map. Rule of thumb: Natural Earth for regional maps 
#'   (fast, small download, current country borders), GSHHG full or high for
#'   single islands, bays and lagoons. E.g. at Bimini, The Bahamas, Natural Earth 1:10m
#'   merges North and South Bimini into one shape and leaves out the cays, whereas GSHHG
#'   full shows the lagoon, the channel and the cays down to Cat Cay. GSHHG has no
#'   up-to-date country borders, so with \code{land_borders = TRUE} the borders are drawn as
#'   lines from the Natural Earth 1:10m layer "admin_0_boundary_lines_land" (small extra
#'   download, stored as \code{ne_10m_admin_0_boundary_lines_land.gpkg} in
#'   \code{cache_dir}), in \code{land_col} and \code{land_linewidth}; their ends can be
#'   slightly off the GSHHG coastline. If that download fails, the map is drawn without
#'   borders and a warning. Lakes are part of the land in GSHHG level 1;
#'   \code{gshhg_lakes = TRUE} cuts them out. GSHHG level 1 does not contain Antarctica:
#'   use Natural Earth for Antarctic maps.
#'
#'   11. Required functions. \code{get_buffered_bbox()} must be loaded, e.g. with
#'   \code{source("Rfun_get_buffered_bbox.R")}. \code{my_color_range()}, e.g. via
#'   (\code{source("Rfun_my_color_range.R")}) is only needed for a categorical
#'   \code{colour_by} when \code{col_range} is a set of own colours instead of a viridis
#'   palette name. \code{get_gshhg_land()} (\code{source("Rfun_get_gshhg_land.R")}) is only
#'   needed with \code{land_source = "gshhg"}.
#'
#'   12. Dependencies:
#'   \itemize{
#'     \item Always: R >= 4.1.0; \code{ggplot2} >= 3.5.0 (legend frame/ticks via
#'       \code{guide_colourbar(theme = )}, \code{legend.position = "inside"}); \code{sf}
#'       (with \code{map_crs} also \code{st_transform()}, \code{st_crop()},
#'       \code{st_make_valid()}, \code{sf_use_s2()}; \code{s2} is installed with sf);
#'       the base packages \code{grid}, \code{grDevices}, \code{stats}, \code{utils};
#'       \code{viridisLite} for the default colours (installed together with ggplot2).
#'     \item Only when the option is used: \code{marmap} (\code{add_isobaths = TRUE});
#'       \code{elevatr} (\code{add_elev_lines = TRUE}); \code{rnaturalearth}
#'       (\code{add_land = TRUE} with \code{land_source = "naturalearth"}, or with
#'       \code{land_source = "gshhg"} and \code{land_borders = TRUE});
#'       \code{ggspatial} >= 1.1.0 (\code{add_scalebar},
#'       \code{add_northarrow}; uses \code{text_cex}, \code{line_width}, \code{bar_cols},
#'       \code{text_family}); \code{terra} and \code{raster} (\code{add_elev_lines = TRUE},
#'       and \code{map_crs} together with \code{add_isobaths = TRUE}: \code{terra::rast()},
#'       \code{terra::project()}, \code{terra::writeRaster()}; \code{marmap::as.raster()}
#'       and \code{elevatr::get_elev_raster()} return a raster object, \code{raster} is
#'       installed together with marmap and elevatr); for
#'       \code{save_map = TRUE} with \code{".svg"} the package \code{svglite};
#'       \code{geomtextpath} (\code{isobath_labels = TRUE} or
#'       \code{elev_line_labels = TRUE}).
#'     \item Optional: \code{rnaturalearthhires} (\code{land_res = 10}) or
#'       \code{rnaturalearthdata} (\code{land_res = 50}), only as offline fallback for the
#'       land layer.
#'   }
#'   The function stops with a clear message if a needed package is missing. Tested with
#'   R 4.4.1, ggplot2 4.0.3, sf 1.1.1, marmap 1.0.12, rnaturalearth 1.2.0,
#'   ggspatial 1.1.10, viridisLite 0.4.3, terra 1.9.34, raster 3.6.32, elevatr 0.99.1,
#'   geomtextpath 0.1.5.
#'
#'   13. Citations (listed by the message with \code{cite = TRUE}):
#'   \itemize{
#'     \item Isobaths: NOAA National Centers for Environmental Information
#'       (2022). ETOPO 2022 15 Arc-Second Global Relief Model.
#'       https://doi.org/10.25921/fd45-gt74 (CC0 1.0; not for navigation), plus the
#'       \code{marmap} citation from \code{citation("marmap")}.
#'     \item EEZ: Flanders Marine Institute (2023). Maritime Boundaries Geodatabase:
#'       Maritime Boundaries and Exclusive Economic Zones (200NM), version 12.
#'       https://doi.org/10.14284/632 (CC-BY 4.0).
#'     \item Land: Made with Natural Earth (naturalearthdata.com).
#'     \item Land with \code{land_source = "gshhg"}: Wessel, P., and W. H. F. Smith (1996).
#'       A global, self-consistent, hierarchical, high-resolution shoreline database.
#'       Journal of Geophysical Research 101(B4), 8741-8743.
#'       https://doi.org/10.1029/96JB00104. GSHHG version 2.3.7 (LGPL-3). Country borders:
#'       Made with Natural Earth (naturalearthdata.com).
#'     \item Elevation lines: AWS Terrain Tiles
#'       (https://registry.opendata.aws/terrain-tiles/), which contain 3DEP, SRTM and
#'       GMTED2010 content courtesy of the U.S. Geological Survey and ETOPO1 content
#'       courtesy of NOAA, plus the \code{elevatr} citation from
#'       \code{citation("elevatr")}.
#'   }
#'
#'   14. Own layers, e.g. a shapefile of a pond or a lagoon. The map is returned as a
#'   normal \code{ggplot} object, so own layers can be added afterwards, e.g.
#'   \code{p + ggplot2::geom_sf(data = sf::st_read("pond.shp"), fill = "lightblue")}.
#'   Adding them before or inside the function is not possible. \code{coord_sf()}
#'   transforms the layer to the map CRS (also with \code{map_crs}), and it is cut at the
#'   map extent (set \code{bbox} if it lies outside). Points to consider:
#'   \itemize{
#'     \item Layer order: a layer added with \code{+} is drawn on top of everything,
#'       including the locations, scale bar and north arrow. To draw it lower, insert it
#'       into the layer list: \code{p$layers <- append(p$layers, list(my_layer), after = 0)}
#'       puts it at the very bottom. With \code{after = i - 1}, where \code{i} is the
#'       position of the first path or point layer
#'       (\code{i <- which(vapply(p$layers, function(l) inherits(l$geom, c("GeomPath",
#'       "GeomPoint")), TRUE))[1]}), it goes directly below the paths and locations, e.g.
#'       an own land layer with \code{add_land = FALSE}, or a pond on top of the land.
#'     \item Colours: use fixed colours (outside \code{aes()}). A \code{fill} mapped to a
#'       variable clashes with the colour scale of the locations (or use \code{ggnewscale}).
#'     \item Saving: with \code{save_map = TRUE} the file is written before own layers are
#'       added. Use \code{save_map = FALSE} and save with \code{ggplot2::ggsave()} after
#'       adding them.
#'     \item Own layers get no legend entry and are not listed in the citation message.
#'   }
#'
#' @author Vital Heim
#'
#' @seealso \code{plot_track_map()}, \code{get_buffered_bbox()}, \code{my_color_range()},
#'   \code{get_gshhg_land()},
#'   \code{\link[marmap]{getNOAA.bathy}}, \code{\link[elevatr]{get_elev_raster}},
#'   \code{\link[rnaturalearth]{ne_download}},
#'   \code{\link[ggspatial]{annotation_scale}}
#'
#' @examples
#' \dontrun{
#' # needs internet the first time
#' source("Rfun_get_buffered_bbox.R")
#' source("Rfun_my_color_range.R")
#'
#' # two sharks off the US East Coast, 75 daily locations each:
#' # - A, female: from Jupiter, Florida, along the continental slope (mostly between the
#' #   1000 and 2000 m isobaths) to Rhode Island, about 1900 km
#' # - B, male: from Key Largo, Florida, on the shelf (inside the 200 m isobath) to Cape
#' #   Hatteras, about 1400 km
#' # straight lines between waypoints, in equal steps along the track, plus a small regular
#' # wiggle (no random numbers, same data everywhere)
#' n <- 75 # daily locations per shark
#' wp <- list(
#'   # A: Jupiter, Florida Straits, Blake Plateau, continental slope, Rhode Island
#'   A = data.frame(lon = c(-79.95, -79.65, -77.40, -76.90, -77.25, -77.33, -77.00, -76.55,
#'                          -76.22, -76.02, -75.74, -75.58, -75.09, -74.69, -74.58, -74.52,
#'                          -74.38, -74.00, -73.50, -73.00, -72.50, -72.00, -71.50, -71.45),
#'                  lat = c( 26.95,  27.60,  28.50,  29.50,  30.50,  31.00,  32.00,  32.50,
#'                           33.00,  33.50,  34.00,  34.50,  35.00,  35.50,  36.00,  36.50,
#'                           37.00,  37.45,  38.10,  38.60,  39.00,  39.25,  39.67,  41.30)),
#'   # B: Key Largo, along the shelf to Cape Hatteras
#'   B = data.frame(lon = c(-80.35, -80.12, -80.09, -80.08, -80.03, -80.00, -80.10, -80.45,
#'                          -80.85, -80.70, -80.00, -79.00, -77.80, -76.70, -75.80, -75.40),
#'                  lat = c( 25.00,  25.50,  25.80,  26.00,  26.30,  26.70,  27.50,  28.50,
#'                           30.00,  31.00,  32.00,  32.80,  33.50,  34.20,  34.80,  35.15))
#' )
#' trk <- do.call(rbind, lapply(names(wp), function(id) {
#'   w <- wp[[id]]
#'   s <- c(0, cumsum(sqrt(diff(w$lon)^2 + diff(w$lat)^2))) # distance along the waypoints
#'   k <- seq(0, max(s), length.out = n)                     # n equal steps
#'   data.frame(shark = id,
#'              time  = as.POSIXct("2025-01-01", tz = "UTC") + (seq_len(n) - 1) * 86400,
#'              lat   = approx(s, w$lat, k)$y + 0.02 * sin(seq_len(n)),
#'              lon   = approx(s, w$lon, k)$y + 0.02 * cos(seq_len(n)),
#'              sex   = if (id == "B") "M" else "F")
#' }))
#' # numeric variable: days since the first location of each shark
#' trk$day <- as.numeric(difftime(trk$time, min(trk$time), units = "days"))
#'
#' # locations coloured by day (viridis gradient), no paths
#' plot_location_map(trk, colour_by = "day", legend_title = "Day")
#'
#' # with black paths below the locations, own gradient colours, scale bar and north arrow
#' plot_location_map(trk, colour_by = "day", id_col = "shark", date_col = "time",
#'                   add_path = TRUE, col_range = c("#FFFFCC", "#FEB24C", "#800026"),
#'                   legend_title = "Day", add_scalebar = TRUE, add_northarrow = TRUE)
#'
#' # categorical variable: locations coloured by sex, grey paths, saved as png
#' plot_location_map(trk, colour_by = "sex", id_col = "shark", date_col = "time",
#'                   add_path = TRUE, path_col = "grey30",
#'                   colours = c(F = "#E9BE00", M = "#9E3230"),
#'                   legend_title = "Sex", legend_labels = c("female", "male"),
#'                   save_map = TRUE, savedir = tempdir(),
#'                   filesavename = paste0(Sys.Date(), "_shark_locations.png"))
#' # the map is saved in the temporary folder of the R session:
#' file.path(tempdir(), paste0(Sys.Date(), "_shark_locations.png"))
#'
#' # locations coloured by bottom depth, e.g. for a time-over-depth analysis:
#' # 1. bottom depth for each location from the NOAA ETOPO 2022 grid
#' bb_all <- get_buffered_bbox(trk, buffer = 1)
#' old_wd <- setwd(tempdir()) # getNOAA.bathy() writes "tmp.tif" into the working directory
#' bathy <- marmap::getNOAA.bathy(lon1 = bb_all$lon1, lon2 = bb_all$lon2,
#'                                lat1 = bb_all$lat1, lat2 = bb_all$lat2, resolution = 1)
#' setwd(old_wd)
#' d <- marmap::get.depth(bathy, trk[, c("lon", "lat")], locator = FALSE)$depth
#' trk$depth_m <- ifelse(d < 0, -d, NA) # positive depth in m; NA = location on a land cell
#' # 2. map with 200 m isobath, light to dark blue, 0 m at the top of the legend,
#' #    land on top of the paths
#' plot_location_map(trk, colour_by = "depth_m", id_col = "shark", date_col = "time",
#'                   add_path = TRUE, add_isobaths = TRUE, isobath_depths = 200,
#'                   col_range = c("#D3E5E8", "#214C6D"),
#'                   legend_title = "Depth [m]", legend_reverse = TRUE,
#'                   land_on_top = TRUE)
#'
#' # isobaths (ETOPO 2022) and elevation lines on land (elevatr, zoom 7), both labelled,
#' # no country borders. geomtextpath may warn about displaced letters on jagged lines,
#' # e.g. the low elevation lines on the coastal plain (see Details 8)
#' plot_location_map(trk, colour_by = "depth_m", col_range = c("#D3E5E8", "#214C6D"),
#'                   legend_title = "Depth [m]", legend_reverse = TRUE,
#'                   add_isobaths = TRUE, isobath_depths = c(200, 1000),
#'                   isobath_labels = TRUE,
#'                   add_elev_lines = TRUE, elev_line_heights = c(50, 100),
#'                   elev_line_labels = TRUE, label_text_size = 7,
#'                   land_borders = FALSE)
#'
#' # one map per shark, all with the same extent and the same colour for the same depth:
#' # same bbox (one download) and the depth range of all sharks as colour_limits
#' depth_lim <- c(0, max(trk$depth_m, na.rm = TRUE))
#' maps <- lapply(split(trk, trk$shark), plot_location_map, colour_by = "depth_m",
#'                id_col = "shark", date_col = "time", add_path = TRUE,
#'                add_isobaths = TRUE, bbox = bb_all, colour_limits = depth_lim,
#'                col_range = c("#D3E5E8", "#214C6D"), legend_title = "Depth [m]",
#'                legend_reverse = TRUE, cite = FALSE)
#' maps[["A"]]
#' }
#'
#' @export
plot_location_map <- function(data,
                              colour_by,
                              id_col = "id",
                              lat_col = "lat",
                              lon_col = "lon",
                              date_col = NULL,
                              colours = NULL,
                              col_range = "viridis",
                              colour_limits = NULL,
                              na_col = "grey50",
                              legend_title = colour_by,
                              legend_labels = ggplot2::waiver(),
                              legend_reverse = FALSE,
                              point_legend = TRUE,
                              legend_position = "right",
                              point_outline = "black",
                              point_size = 2,
                              point_stroke = 0.2,
                              add_path = FALSE,
                              path_col = "black",
                              path_linewidth = 0.3,
                              plot_buffer = 1,
                              bbox = NULL,
                              map_crs = NULL,
                              add_isobaths = FALSE,
                              isobath_depths = 200,
                              isobath_col = "grey40",
                              isobath_linewidth = 0.25,
                              isobath_labels = FALSE,
                              add_elev_lines = FALSE,
                              elev_line_heights = c(500, 1000, 2000),
                              elev_line_col = "tan4",
                              elev_line_linewidth = 0.25,
                              elev_line_labels = FALSE,
                              elev_zoom = 7,
                              label_text_size = 8,
                              bathy_res = 1,
                              bg_col = "white",
                              add_land = TRUE,
                              land_source = c("naturalearth", "gshhg"),
                              land_res = 10,
                              gshhg_res = "auto",
                              gshhg_lakes = FALSE,
                              land_borders = TRUE,
                              land_on_top = FALSE,
                              land_fill = "gray80",
                              land_col = "black",
                              land_linewidth = 0.75,
                              add_eez = TRUE,
                              eez_col = "black",
                              eez_linewidth = 0.25,
                              eez_linetype = "solid",
                              eez_baseline_col = NULL,
                              add_scalebar = FALSE,
                              scalebar_loc = "bl",
                              scalebar_width = 0.3,
                              scalebar_linewidth = 0.3,
                              scalebar_text_size = 1.0,
                              scalebar_cols = c("black", "white"),
                              add_northarrow = FALSE,
                              northarrow_loc = "tr",
                              northarrow_style = c("orienteering", "fancy_orienteering",
                                                   "nautical", "minimal"),
                              northarrow_size = 1.0,
                              title = NULL,
                              title_size = 16,
                              axis_text_size = 15,
                              legend_title_size = 12,
                              legend_text_size = 10,
                              font_family = "sans",
                              save_map = FALSE,
                              savedir = tempdir(),
                              filesavename = paste0(Sys.Date(), "_location-map.png"),
                              save_width = 21,
                              save_height = 21,
                              save_units = "cm",
                              save_dpi = 150,
                              cache_dir = tempdir(),
                              cite = TRUE) {

  ## (a) helpers: stop if an optional package is missing ----
  used_pkgs <- character(0) # packages used, for the citation message
  need_pkg <- function(pkg, why) {
    if (!requireNamespace(pkg, quietly = TRUE))
      stop("Package '", pkg, "' is needed ", why, ": install.packages(\"", pkg, "\").",
           call. = FALSE)
    used_pkgs <<- unique(c(used_pkgs, pkg)) # this list feeds the citation message
    # at the end
  }
  ## define the date a cached file was downloaded (file date), today if not found
  dl_date <- function(f) {
    if (length(f) == 1 && file.exists(f)) format(file.mtime(f), "%Y-%m-%d")
    else format(Sys.Date(), "%Y-%m-%d")
  }
  ## TRUE if x is one valid colour (name or hex code)
  is_colour <- function(x) {
    length(x) == 1 && !is.na(x) &&
      !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error")
  }
  ## ggplot2 and sf are always required, other packages are only checked
  ## when their layer is switched on
  need_pkg("ggplot2", "for plotting")
  need_pkg("sf", "for the map (coord_sf, geom_sf)")

  ## (b) input checks ----
  ### check that all argument requirements are met, columns are present, and
  ### coordinates in correct format.
  if (!is.data.frame(data))
    stop("`data` must be a data frame or tibble.")
  if (missing(colour_by))
    stop("`colour_by` is needed: the column that sets the colour of the locations, ",
         "e.g. colour_by = \"depth\".")

  ### logical switches: these arguments must be either TRUE or FALSE
  ### (checked first, because add_path decides whether id_col is needed)
  flags <- list(legend_reverse = legend_reverse, point_legend = point_legend,
                add_path = add_path, add_isobaths = add_isobaths,
                isobath_labels = isobath_labels, add_elev_lines = add_elev_lines,
                elev_line_labels = elev_line_labels,
                add_land = add_land, gshhg_lakes = gshhg_lakes, land_borders = land_borders,
                land_on_top = land_on_top,
                add_eez = add_eez, add_scalebar = add_scalebar,
                add_northarrow = add_northarrow, save_map = save_map, cite = cite)
  bad_flag <- !vapply(flags, function(f) is.logical(f) && length(f) == 1 && !is.na(f),
                      logical(1))
  if (any(bad_flag))
    stop("`", paste(names(flags)[bad_flag], collapse = "`, `"), "` must be TRUE or FALSE.")

  ### column names: each must be one character string and exist in data;
  ### id_col is only needed for the paths (add_path = TRUE) or for sorting (date_col)
  args <- list(lat_col = lat_col, lon_col = lon_col, colour_by = colour_by)
  if (add_path || !is.null(date_col)) args$id_col <- id_col
  if (!is.null(date_col)) args$date_col <- date_col
  bad_arg <- !vapply(args, function(a) is.character(a) && length(a) == 1 && !is.na(a),
                     logical(1)) # all args must be exactly one character string
  if (any(bad_arg))
    stop("`", paste(names(args)[bad_arg], collapse = "`, `"),
         "` must be a single column name (character).")
  cols <- unlist(args)
  missing_col <- !cols %in% names(data) # each of the names must exist as a column in data
  if (any(missing_col))
    stop("Column(s) not found in `data`: ",
         paste0(names(cols)[missing_col], " = \"", cols[missing_col], "\"", collapse = ", "))

  ### lat and lon columns must be numeric and within +-90 and +-180 degrees
  if (!is.numeric(data[[lat_col]]) || !is.numeric(data[[lon_col]]))
    stop("`", lat_col, "` and `", lon_col, "` must be numeric (decimal degrees).")
  if (any(abs(data[[lat_col]]) > 90, na.rm = TRUE) ||
      any(abs(data[[lon_col]]) > 180, na.rm = TRUE))
    stop("Coordinates outside -90/90 (lat) or -180/180 (lon); ",
         "are `lat_col` and `lon_col` swapped?")

  ### colour variable: numeric (gradient) or categorical (one colour per group);
  ### dates/times would give one group per timestamp, so they must be converted first
  colour_var <- data[[colour_by]]
  if (inherits(colour_var, c("Date", "POSIXt", "difftime")))
    stop("`colour_by` = \"", colour_by, "\" is a date/time column; convert it to a number ",
         "first, e.g. days since the first location: ",
         "as.numeric(difftime(time, min(time), units = \"days\")).")
  if (all(is.na(colour_var)))
    stop("`colour_by` = \"", colour_by, "\" contains only NA values.")
  colour_is_num <- is.numeric(colour_var)
  ### colour limits: only for a numeric colour_by, two numbers c(min, max)
  if (!is.null(colour_limits)) {
    if (!colour_is_num) {
      warning("`colour_limits` is only used for a numeric `colour_by` and is ignored.",
              call. = FALSE)
      colour_limits <- NULL
    } else {
      if (!(is.numeric(colour_limits) && length(colour_limits) == 2 &&
            all(is.finite(colour_limits)) && colour_limits[1] < colour_limits[2]))
        stop("`colour_limits` must be NULL or two numbers c(min, max), with min < max.")
      n_out <- sum(colour_var < colour_limits[1] | colour_var > colour_limits[2],
                   na.rm = TRUE)
      if (n_out > 0)
        warning(n_out, " location(s) with `", colour_by, "` outside `colour_limits` are ",
                "drawn in `na_col`.", call. = FALSE)
    }
  }
  if (!is_colour(na_col))
    stop("`na_col` must be a single colour, e.g. \"grey50\".")

  ### map extent input check 1: buffer must be a single positive number
  if (!is.numeric(plot_buffer) || length(plot_buffer) != 1 || is.na(plot_buffer) ||
      plot_buffer < 0)
    stop("`plot_buffer` must be a single number >= 0 (degrees).")
  ### map extent input check 2: if bbox is given, it must be a list or named vector with
  ### the values lon1, lon2, lat1, lat2, lon1 must be smaller than lon2, and lat1 smaller than lat2
  if (!is.null(bbox)) {
    bb_names <- c("lon1", "lon2", "lat1", "lat2")
    bb_ok <- (is.list(bbox) || is.numeric(bbox)) && all(bb_names %in% names(bbox)) &&
      all(vapply(bb_names, function(n) is.numeric(bbox[[n]]) && length(bbox[[n]]) == 1 &&
                   !is.na(bbox[[n]]), logical(1)))
    if (!bb_ok)
      stop("`bbox` must be a list (or named vector) with single numbers lon1, lon2, lat1, ",
           "lat2, e.g. from get_buffered_bbox().")
    if (bbox[["lon1"]] >= bbox[["lon2"]] || bbox[["lat1"]] >= bbox[["lat2"]])
      stop("`bbox`: lon1 must be smaller than lon2 and lat1 smaller than lat2.")
  }

  ### map projection check: NULL = lon/lat; "aeqd" = azimuthal equidistant centred on the map;
  ### otherwise anything sf::st_crs() understands (EPSG code, "EPSG:32612", proj string)
  ### if "aeqd" is chosen the function builds its own projection centered on the map
  projected <- !is.null(map_crs)
  aeqd <- projected && identical(map_crs, "aeqd")
  if (projected && !aeqd) {
    crs_out <- tryCatch(sf::st_crs(map_crs), error = function(e) sf::st_crs(NA))
    if (is.na(crs_out))
      stop("`map_crs` must be NULL, \"aeqd\", or a CRS that sf::st_crs() understands, ",
           "e.g. 32612 or \"EPSG:32612\".")
    if (isTRUE(sf::st_is_longlat(crs_out))) projected <- FALSE # lon/lat treated as NULL
  }

  ### Basemap layers input checks
  ### landmass: source "naturalearth" (default) or "gshhg"; resolution of Natural Earth
  ### must be either 10, 50, 110, of GSHHG "auto", "f", "h", "i", "l" or "c"
  land_source <- match.arg(land_source) # match.arg() takes "naturalearth" as default
  if (add_land && land_source == "naturalearth" &&
      !(is.numeric(land_res) && length(land_res) == 1 && land_res %in% c(10, 50, 110)))
    stop("`land_res` must be 10, 50 or 110 (Natural Earth scale 1:10m, 1:50m, 1:110m).")
  if (add_land && land_source == "gshhg" &&
      !(is.character(gshhg_res) && length(gshhg_res) == 1 &&
        gshhg_res %in% c("auto", "f", "h", "i", "l", "c")))
    stop("`gshhg_res` must be \"auto\", \"f\" (full), \"h\" (high), \"i\" (intermediate), ",
         "\"l\" (low) or \"c\" (crude).")
  ### contour lines: isobaths from the NOAA ETOPO grid (marmap), elevation lines from
  ### AWS Terrain Tiles (elevatr)
  use_etopo <- add_isobaths # marmap download needed
  if (use_etopo && (!is.numeric(bathy_res) || length(bathy_res) != 1 || is.na(bathy_res) ||
                    bathy_res <= 0)) # use_etopo is true when noaa download is needed,
    # only then must bathy_res be > 0
    stop("`bathy_res` must be a single number > 0 (arc-minutes).")
  ### isobaths: one or more positive depths in m
  if (add_isobaths && !(is.numeric(isobath_depths) && length(isobath_depths) >= 1 &&
                        all(is.finite(isobath_depths)) && all(isobath_depths > 0)))
    stop("`isobath_depths` must be one or more depths in m as positive numbers, ",
         "e.g. c(200, 1000).")
  if (add_isobaths && !is_colour(isobath_col))
    stop("`isobath_col` must be a single colour, e.g. \"grey40\".")
  ### elevation lines: one or more positive heights in m
  if (add_elev_lines && !(is.numeric(elev_line_heights) && length(elev_line_heights) >= 1 &&
                          all(is.finite(elev_line_heights)) && all(elev_line_heights > 0)))
    stop("`elev_line_heights` must be one or more heights in m as positive numbers, ",
         "e.g. c(500, 1000, 2000).")
  if (add_elev_lines && !is_colour(elev_line_col))
    stop("`elev_line_col` must be a single colour, e.g. \"tan4\".")
  if (add_elev_lines && !(is.numeric(elev_zoom) && length(elev_zoom) == 1 &&
                          !is.na(elev_zoom) && elev_zoom %in% 1:14)) # whole number 1-14
    stop("`elev_zoom` must be a whole number from 1 to 14.")

  ### EEZ baselines input check: NULL or NA (default, not drawn) or a single valid colour
  draw_baselines <- !(is.null(eez_baseline_col) ||
                        (length(eez_baseline_col) == 1 && is.na(eez_baseline_col)))
  if (draw_baselines && !is_colour(eez_baseline_col))
    stop("`eez_baseline_col` must be NULL (baselines not drawn) or a single colour, ",
         "e.g. \"gray45\".")

  ### Movement path colour input check (only when paths are drawn)
  if (add_path && !is_colour(path_col))
    stop("`path_col` must be a single colour, e.g. \"black\".")

  ### Location colours input check
  viridis_opts <- c("viridis", "magma", "inferno", "plasma", "cividis", "rocket", "mako",
                    "turbo")
  col_is_viridis <- is.character(col_range) && length(col_range) == 1 &&
    col_range %in% viridis_opts
  if (is.null(colours) && !col_is_viridis && !length(col_range) %in% 2:4)
    stop("`col_range` must be a viridis palette name (\"",
         paste(viridis_opts, collapse = "\", \""), "\") or 2 to 4 colours ",
         "(start, optional middle colours, end).")
  if (is.null(colours) && col_is_viridis)
    need_pkg("viridisLite", "for the viridis colours - should be installed with ggplot2")

  ### Element, point, text, and image sizes: check for single positive numbers
  sizes <- list(point_size = point_size, path_linewidth = path_linewidth,
                isobath_linewidth = isobath_linewidth,
                elev_line_linewidth = elev_line_linewidth,
                label_text_size = label_text_size,
                scalebar_width = scalebar_width, scalebar_linewidth = scalebar_linewidth,
                scalebar_text_size = scalebar_text_size, northarrow_size = northarrow_size,
                title_size = title_size, axis_text_size = axis_text_size,
                legend_title_size = legend_title_size, legend_text_size = legend_text_size,
                save_width = save_width, save_height = save_height, save_dpi = save_dpi)
  bad_size <- !vapply(sizes, function(s) is.numeric(s) && length(s) == 1 && !is.na(s) &&
                        s > 0, logical(1)) # all size related arguments must all
  # be one number and positive
  if (any(bad_size))
    stop("`", paste(names(sizes)[bad_size], collapse = "`, `"),
         "` must be a single number > 0.")
  if (!(is.numeric(point_stroke) && length(point_stroke) == 1 && !is.na(point_stroke) &&
        point_stroke >= 0)) # 0 is allowed: no outline
    stop("`point_stroke` must be a single number >= 0 (0 = no outline).")
  if (scalebar_width > 1)
    stop("`scalebar_width` is a fraction of the map width (0 to 1).")
  northarrow_style <- match.arg(northarrow_style)
  if (!is.null(title) && !(is.character(title) && length(title) == 1))
    stop("`title` must be NULL or a single character string.")

  ### Saving checks: these only run when save_map = T
  if (save_map) {
    if (!(is.character(savedir) && length(savedir) == 1 && !is.na(savedir) &&
          nchar(savedir) > 0))
      stop("`savedir` must be a single folder path.")
    savedir <- sub("[/\\\\]+$", "", savedir)          # remove trailing slash(es)
    if (!(is.character(filesavename) && length(filesavename) == 1 &&
          grepl("\\.[A-Za-z]+$", filesavename)))
      stop("`filesavename` must be a single file name with extension, e.g. ",
           "\"2025-01-01_location-map.png\" (the extension sets the file type).")
  }

  ### Needed helper functions - availability checks
  if (!exists("get_buffered_bbox", mode = "function"))
    stop("Function get_buffered_bbox() not found: source Rfun_get_buffered_bbox.R first.")
  if (!colour_is_num && is.null(colours) && !col_is_viridis &&
      !exists("my_color_range", mode = "function"))
    stop("Function my_color_range() not found: source Rfun_my_color_range.R first, ",
         "or give `colours`, or use a viridis palette in `col_range`.")
  if (add_land && land_source == "gshhg" && !exists("get_gshhg_land", mode = "function"))
    stop("Function get_gshhg_land() not found: source Rfun_get_gshhg_land.R first, ",
         "or use `land_source = \"naturalearth\"`.")

  ### Cache folder input check
  if (!(is.character(cache_dir) && length(cache_dir) == 1 && !is.na(cache_dir) &&
        nchar(cache_dir) > 0))
    stop("`cache_dir` must be a single folder path.")
  cache_dir <- sub("[/\\\\]+$", "", cache_dir) # remove trailing slash(es)
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE) # not a check,
  # but creation of a cache dir if it does not exist yet. With default tempdir() the
  # folder always exists, and nothing is created

  ## (c) sort movement data by id and date (if date given) and define map extent ----
  if (!is.null(date_col))
    data <- data[order(data[[id_col]], data[[date_col]]), , drop = FALSE]

  if (is.null(bbox)) {
    bb <- get_buffered_bbox(data, lat_col = lat_col, lon_col = lon_col, buffer = plot_buffer)
  } else {
    bb <- as.list(bbox)[c("lon1", "lon2", "lat1", "lat2")]
    outside <- data[[lon_col]] < bb$lon1 | data[[lon_col]] > bb$lon2 |
               data[[lat_col]] < bb$lat1 | data[[lat_col]] > bb$lat2
    if (any(outside, na.rm = TRUE))
      warning(sum(outside, na.rm = TRUE), " location(s) lie outside `bbox` and are not shown.",
              call. = FALSE)
  }
  bb$lon1 <- max(bb$lon1, -180); bb$lon2 <- min(bb$lon2, 180) # clip extent to a valid range
  bb$lat1 <- max(bb$lat1, -90);  bb$lat2 <- min(bb$lat2, 90)

  ## (d) projection: plot limits and download extent ----
  ## lon/lat: plot limits = bb, downloads = bb. Projected: the lon/lat box becomes a curved
  ## shape; the map shows the smallest rectangle (in map units) around it, and the
  ## downloads cover the lon/lat range of that rectangle, so no corner stays empty.
  ## We need two helper functions.
  to_crs <- function(m, from, to) # helper: converts matrix of coordinates (2-col matrix) from one crs to another
    sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_multipoint(m), crs = from), to))[, 1:2]
  box_edges <- function(x1, x2, y1, y2, n = 60) { # helper: makes 60 points along each edge
    # of a rectangle. Only the corners would not be enough, because a projected box edge becomes curved
    xs <- seq(x1, x2, length.out = n); ys <- seq(y1, y2, length.out = n)
    rbind(cbind(xs, y1), cbind(xs, y2), cbind(x1, ys), cbind(x2, ys))
  }

  ## define the area that gets downloaded, here: dl
  dl <- bb
  ### without a projection, map limits are bb, with "aeqd" custom CRS centered on the middle of
  ### bb is built. Edges of bb are projected, and the smallest rectangle around them
  ### becomes xlim/ylim, in metres. That rectangle is converted back to lon/lat
  ### and becomes dl: slightly larger than bb, so the corners of the projected map are not empty.
  if (projected) {
    if (aeqd)
      crs_out <- sf::st_crs(paste0("+proj=aeqd +lat_0=", round(mean(c(bb$lat1, bb$lat2)), 4),
                                   " +lon_0=", round(mean(c(bb$lon1, bb$lon2)), 4),
                                   " +datum=WGS84 +units=m +no_defs"))
    pe <- to_crs(box_edges(bb$lon1, bb$lon2, bb$lat1, bb$lat2), 4326, crs_out)
    xlim <- range(pe[, 1]); ylim <- range(pe[, 2])
    ll <- to_crs(box_edges(xlim[1], xlim[2], ylim[1], ylim[2]), crs_out, 4326)
    dl <- list(lon1 = max(min(ll[, 1]), -180), lon2 = min(max(ll[, 1]), 180),
               lat1 = max(min(ll[, 2]), -90),  lat2 = min(max(ll[, 2]), 90))
    dl <- lapply(dl, round, 4)
  } else {
    xlim <- c(bb$lon1, bb$lon2); ylim <- c(bb$lat1, bb$lat2)
  }

  ## start empty object to fill with citations text to display at the end
  sources <- character(0)

  ## (e) start the map ----
  p <- ggplot2::ggplot()

  ### helper function that helps to turn a terra raster into a dataframe
  ### raster (terra) -> data frame with columns x, y, z (map units)
  rast_df <- function(r) {
    d <- terra::as.data.frame(r, xy = TRUE, na.rm = FALSE)
    names(d) <- c("x", "y", "z")
    d
  }

  ## *(e1): NOAA ETOPO 2022 via marmap (grid for the isobaths) ----
  if (use_etopo) {
    need_pkg("marmap", "for `add_isobaths = TRUE`")
    ## getNOAA.bathy() writes its download "tmp.tif" into the current working directory.
    ## Not everyone consciously defines their working directory. In a synced
    ## or network folder this file can be corrupted while it is read ("GDAL error 1 ...
    ## [readValues] cannot read values"), so we download from cache_dir and switch back after.
    ## getNOAA.bathy() rounds the area to 0.1 degree (round(x, 1)), which can cut up to
    ## 0.05 degree off each side: empty (white) strips or corners on the map. So the area is
    ## rounded OUTWARD to 0.1 degree here, plus a margin of 0.1 degree; the map limits stay.
    bdl <- list(lon1 = round(max(floor(dl$lon1 * 10) / 10 - 0.1, -180), 1),
                lon2 = round(min(ceiling(dl$lon2 * 10) / 10 + 0.1, 180), 1),
                lat1 = round(max(floor(dl$lat1 * 10) / 10 - 0.1, -90), 1),
                lat2 = round(min(ceiling(dl$lat2 * 10) / 10 + 0.1, 90), 1))
    old_wd <- setwd(cache_dir) # working directory temporarily switched to cache_dir
    on.exit(setwd(old_wd), add = TRUE) # switch back wd even if download fails
    ## get the depth grid from NOAA/ETOPO
    b <- marmap::getNOAA.bathy(lon1 = bdl$lon1, lon2 = bdl$lon2, lat1 = bdl$lat1,
                               lat2 = bdl$lat2, resolution = bathy_res,
                               keep = TRUE, # saves info into cache_dir, so the next function call
                               # with the same area does not require re-download
                               path = cache_dir)
    setwd(old_wd)
    if (projected) { # reproject the raster to the map CRS. Without projection
      # we can directly make a xyz table using marmap::fortify.bathy()
      need_pkg("terra", "for `add_isobaths` together with `map_crs`")
      need_pkg("raster", paste("for `add_isobaths` together with `map_crs`",
                               "- should be installed with marmap"))
      r <- terra::rast(marmap::as.raster(b)) # convert grid to terra raster
      r <- terra::project(r, crs_out$wkt, method = "bilinear")
      etopo_df <- rast_df(r)
    } else {
      etopo_df <- marmap::fortify.bathy(b) # create table with columns x (lon), y (lat), z (elevation, m)
    }
    bathy_file <- file.path(cache_dir, paste0("marmap_coord_", bdl$lon1, ";", bdl$lat1, ";",
                                              bdl$lon2, ";", bdl$lat2, "_res_", bathy_res, ".csv"))
    sources <- c(sources, paste0(
      "- Isobaths: NOAA National Centers for Environmental Information (2022). ETOPO 2022 ",
      "15 Arc-Second Global Relief Model. https://doi.org/10.25921/fd45-gt74 (CC0 1.0). ",
      "Grid resolution ", bathy_res, " arc-minute(s), downloaded ", dl_date(bathy_file),
      " with marmap::getNOAA.bathy(). marmap: ",
      gsub("\\s+", " ",                                   # one line, no line breaks
           gsub("_([^_]+)_", "\\1",                        # remove markdown italics _..._
                paste(format(utils::citation("marmap"), style = "text"), collapse = " ")))))
  }

  ## helper: one contour line layer from a grid (data frame with x, y, z in map units).
  ## Only levels within the range of the grid are kept (no line possible otherwise);
  ## without any, no layer is returned (NULL), which avoids the ggplot2 warning
  ## "Zero contours were generated". With labels = TRUE, geomtextpath draws the line and
  ## writes its level (positive, in m, e.g. "200 m") into a gap in the line
  contour_layer <- function(df, breaks, col, lw, labels) {
    df <- df[is.finite(df$z), ] # no NA cells (e.g. edges of a projected raster)
    if (nrow(df) == 0) return(NULL)
    breaks <- breaks[breaks >= min(df$z) & breaks <= max(df$z)]
    if (length(breaks) == 0) return(NULL)
    ## grid values exactly on a contour level (e.g. whole metres in AWS tiles) can give
    ## contour pieces of zero length, on which the label smoothing of geomtextpath fails
    ## (smooth.spline: "'tol' must be strictly positive"); shift them by 1 mm (not visible)
    on_level <- df$z %in% breaks
    df$z[on_level] <- df$z[on_level] + 0.001
    if (labels) {
      geomtextpath::geom_textcontour(
        data = df,
        ggplot2::aes(x = .data[["x"]], y = .data[["y"]], z = .data[["z"]],
                     label = paste(abs(ggplot2::after_stat(level)), "m")), # abs(): depths
        # are negative in ETOPO
        breaks = breaks, colour = col, linewidth = lw,
        size = label_text_size / ggplot2::.pt, # pt to mm (ggplot2 text size unit)
        family = font_family,
        text_smoothing = 30, # smoother text path on jagged lines
        remove_long = TRUE)  # no label on line pieces shorter than the label
    } else {
      ggplot2::geom_contour(data = df,
                            ggplot2::aes(x = .data[["x"]], y = .data[["y"]], z = .data[["z"]]),
                            breaks = breaks, colour = col, linewidth = lw)
    }
  }
  if ((add_isobaths && isobath_labels) || (add_elev_lines && elev_line_labels))
    need_pkg("geomtextpath", "for `isobath_labels = TRUE` or `elev_line_labels = TRUE`")

  ## **(e1.1): isobaths (ETOPO, negative values), added here: below EEZ and land ----
  if (add_isobaths) # depths are negative in ETOPO
    p <- p + contour_layer(etopo_df, -isobath_depths, isobath_col, isobath_linewidth,
                           isobath_labels)

  ## **(e1.2): elevation lines from elevatr (AWS Terrain Tiles) ----
  ## the layer is only prepared here and added later, directly on top of the land fill
  ## (see e4 and e7), otherwise the land fill would hide it
  elev_layer <- NULL # NULL adds nothing to a ggplot
  if (add_elev_lines) {
    need_pkg("elevatr", "for `add_elev_lines = TRUE`")
    need_pkg("terra", "for `add_elev_lines = TRUE`")
    need_pkg("raster", "for `add_elev_lines = TRUE` - should be installed with elevatr")
    elev_file <- file.path(cache_dir, paste0( # filename built from zoom and extent
      "elevatr_aws_z", elev_zoom, "_",
      paste(round(c(dl$lon1, dl$lat1, dl$lon2, dl$lat2), 4), collapse = "_"), ".tif"))
    if (!file.exists(elev_file)) { # if file does not yet exist, new download
      ## two corner points in lon/lat; clip = "bbox" cuts the tiles to their bounding box
      loc <- data.frame(x = c(dl$lon1, dl$lon2), y = c(dl$lat1, dl$lat2))
      er <- tryCatch(
        suppressMessages(elevatr::get_elev_raster(locations = loc, z = elev_zoom,
                                                  prj = "EPSG:4326", src = "aws",
                                                  clip = "bbox", verbose = FALSE)),
        error = function(e)
          stop("Could not download the elevation grid with elevatr (no internet?). ",
               "Use `add_elev_lines = FALSE`, or try again later.\n",
               "Original error: ", conditionMessage(e), call. = FALSE))
      terra::writeRaster(terra::rast(er), elev_file, overwrite = TRUE)
    }
    r <- terra::rast(elev_file) # create terra raster and project
    if (projected) r <- terra::project(r, crs_out$wkt, method = "bilinear")
    elev_layer <- contour_layer(rast_df(r), elev_line_heights, elev_line_col,
                                elev_line_linewidth, elev_line_labels)
    sources <- c(sources, paste0( # add citations for the end message
      "- Elevation lines: AWS Terrain Tiles (https://registry.opendata.aws/terrain-tiles/), ",
      "zoom ", elev_zoom, ", downloaded ", dl_date(elev_file),
      " with elevatr::get_elev_raster(); contains 3DEP, SRTM and GMTED2010 content ",
      "courtesy of the U.S. Geological Survey and ETOPO1 content courtesy of NOAA. elevatr: ",
      gsub("\\s+", " ",
           gsub("_([^_]+)_", "\\1",
                paste(format(utils::citation("elevatr"), style = "text"), collapse = " ")))))
  }

  ## *(e2): add EEZ boundary lines (Marine Regions WFS) ----
  if (add_eez) {
    bb_vec <- c(dl$lon1, dl$lat1, dl$lon2, dl$lat2)
    eez_file <- file.path(cache_dir, paste0("eez_boundaries_",
                                            paste(round(bb_vec, 4), collapse = "_"),
                                            ".geojson"))
    if (!file.exists(eez_file)) { # download anew as GeoJSON if file not yet available
      eez_url <- paste0("https://geo.vliz.be/geoserver/MarineRegions/wfs?",
                        "service=WFS&version=1.0.0&request=GetFeature",
                        "&typeName=eez_boundaries&outputFormat=application/json",
                        "&bbox=", paste(bb_vec, collapse = ","))
      ok <- tryCatch({
        utils::download.file(eez_url, destfile = eez_file, mode = "wb", quiet = TRUE)
        TRUE
      }, error = function(e) FALSE, warning = function(w) FALSE)
      if (!ok) {
        if (file.exists(eez_file)) file.remove(eez_file) # we want no half-written file in cache
        stop("Could not download the EEZ boundaries from Marine Regions. Is the internet ",
             "connection stable? Use `add_eez = FALSE`, or try again later.")
      }
    }
    eez <- sf::st_read(eez_file, quiet = TRUE) # read downloaded file
    if (projected && nrow(eez) > 0) eez <- sf::st_transform(eez, crs_out)
    if (nrow(eez) == 0) {
      message("No EEZ boundaries within the map extent.")
    } else {
      ## baselines (straight, archipelagic) are not EEZ limits: drawn only with
      ## eez_baseline_col, below the EEZ lines
      is_base <- if ("line_type" %in% names(eez)) {
        grepl("baseline", eez$line_type, ignore.case = TRUE)
      } else rep(FALSE, nrow(eez))
      if (draw_baselines && any(is_base))
        p <- p + ggplot2::geom_sf(data = eez[is_base, ], colour = eez_baseline_col,
                                  linewidth = eez_linewidth, linetype = eez_linetype,
                                  inherit.aes = FALSE)
      if (any(!is_base))
        p <- p + ggplot2::geom_sf(data = eez[!is_base, ], colour = eez_col,
                                  linewidth = eez_linewidth, linetype = eez_linetype,
                                  inherit.aes = FALSE)
    }
    sources <- c(sources, paste0( # add citation for message at the end
      "- EEZ: Flanders Marine Institute (2023). Maritime Boundaries Geodatabase: Maritime ",
      "Boundaries and Exclusive Economic Zones (200NM), version 12. ",
      "https://doi.org/10.14284/632 (CC-BY 4.0). Layer 'eez_boundaries' from the Marine ",
      "Regions web service, downloaded ", dl_date(eez_file), "."))
  }

  ## *(e3): select colours for colour_by and build the fill scale of the locations ----
  if (!colour_is_num && is.null(colours)) { # categorical: one colour per group
    lv <- if (is.factor(colour_var)) levels(droplevels(colour_var))
          else sort(unique(stats::na.omit(colour_var)))
    n <- length(lv)
    colours <- if (col_is_viridis) {
      viridisLite::viridis(n, option = col_range)
    } else switch(length(col_range) - 1,
      my_color_range(col_range[1], col_range[2], n_colors = n),
      my_color_range(col_range[1], col_range[3], n_colors = n,
                     colrange_mid1 = col_range[2]),
      my_color_range(col_range[1], col_range[4], n_colors = n,
                     colrange_mid1 = col_range[2], colrange_mid2 = col_range[3]))
    colours <- stats::setNames(colours, lv)
  }
  if (colour_is_num && is.null(colours)) # numeric: colours of the gradient
    colours <- if (col_is_viridis) viridisLite::viridis(256, option = col_range) else col_range
  point_scale <- if (colour_is_num) {
    ggplot2::scale_fill_gradientn(colours = colours, limits = colour_limits,
                                  na.value = na_col, name = legend_title,
                                  labels = legend_labels,
                                  guide = if (point_legend)
                                    ggplot2::guide_colourbar(
                                      order = 1, reverse = legend_reverse,
                                      theme = ggplot2::theme( # framed bar with black ticks
                                        legend.frame = ggplot2::element_rect(colour = "black"),
                                        legend.ticks = ggplot2::element_line(colour = "black")))
                                  else "none")
  } else {
    ggplot2::scale_fill_manual(values = colours, na.value = na_col, name = legend_title,
                               labels = legend_labels, drop = FALSE,
                               guide = if (point_legend)
                                 ggplot2::guide_legend(order = 1, reverse = legend_reverse)
                               else "none")
  }

  ## *(e4): add landmasses (Natural Earth via rnaturalearth at land_res, or GSHHG via
  ## get_gshhg_land() at gshhg_res) ----
  ## land_on_top = TRUE: land is added after the locations (hides locations on land);
  ## see below.
  ## FALSE (default): land is added here, below the locations (e.g. seals, terrestrial animals)
  borders_layer <- NULL # country borders as separate lines (only with land_source = "gshhg")
  if (add_land && land_source == "naturalearth") {
    need_pkg("rnaturalearth", "for `add_land = TRUE`")
    ne_type <- if (land_borders) "countries" else "land"
    ne_cat  <- if (land_borders) "cultural" else "physical"
    ne_layer <- if (land_borders) "admin_0_countries" else "land"
    ne_file <- file.path(cache_dir, paste0("ne_", land_res, "m_", ne_layer, ".gpkg"))
    ## package with a local copy of the countries layer at this scale (offline fallback)
    ne_local_pkg <- switch(as.character(land_res), "10" = "rnaturalearthhires",
                           "50" = "rnaturalearthdata", "110" = "rnaturalearth")
    land_src <- "download"
    land <- tryCatch( # 1. is the landmass already in cache_dir?
      suppressWarnings(rnaturalearth::ne_load(scale = land_res, type = ne_type,
                                              category = ne_cat, destdir = cache_dir,
                                              returnclass = "sf")),
      error = function(e) NULL)
    if (is.null(land)) {
      land <- tryCatch( # 2. if not, download land again
        rnaturalearth::ne_download(scale = land_res, type = ne_type, category = ne_cat,
                                   destdir = cache_dir, returnclass = "sf"),
        error = function(e) { # 3. if offline: use local copy if installed
          if (land_borders && requireNamespace(ne_local_pkg, quietly = TRUE)) {
            message("rnaturalearth download failed; using the local copy from ",
                    ne_local_pkg, ".")
            land_src <<- "local"
            used_pkgs <<- unique(c(used_pkgs, ne_local_pkg))
            rnaturalearth::ne_countries(scale = land_res, returnclass = "sf")
          } else {
            stop("Could not download the Natural Earth land layer. ",
                 "Run once with internet and a `cache_dir`, or use `add_land = FALSE`.\n",
                 "Original error: ", conditionMessage(e), call. = FALSE)
          }
        })
    }
    if (projected) {
      ## crop the world layer to the download extent (+1 degree) before projecting:
      ## projecting the whole world (e.g. to AEQD) gives distorted or invalid shapes
      old_s2 <- suppressMessages(sf::sf_use_s2(FALSE))   # planar crop in lon/lat
      on.exit(suppressMessages(sf::sf_use_s2(old_s2)), add = TRUE)
      land <- suppressWarnings(suppressMessages(sf::st_crop(
        sf::st_make_valid(land),
        xmin = max(dl$lon1 - 1, -180), xmax = min(dl$lon2 + 1, 180),
        ymin = max(dl$lat1 - 1, -90),  ymax = min(dl$lat2 + 1, 90))))
      suppressMessages(sf::sf_use_s2(old_s2))
      land <- sf::st_transform(land, crs_out)
    }
    land_cite <- paste0( # prepare citation for message at end
      "- Land: Made with Natural Earth (naturalearthdata.com), 1:", land_res, "m layer '",
      ne_layer, "', ",
      if (land_src == "local") paste0("local copy from package ", ne_local_pkg, ".")
      else paste0("downloaded ", dl_date(ne_file), "."))
  }
  if (add_land && land_source == "gshhg") {
    ## small crop margin, so the cut edges of the land lie outside the map
    land_margin <- min(1, max(0.05, 0.1 * max(dl$lon2 - dl$lon1, dl$lat2 - dl$lat1)))
    land <- get_gshhg_land(dl, res = gshhg_res, lakes = gshhg_lakes, margin = land_margin,
                           cache_dir = cache_dir)
    gshhg_res_used <- attr(land, "gshhg_res")    # e.g. "f" (also when gshhg_res = "auto")
    gshhg_file <- attr(land, "gshhg_files")[1]   # level 1 file, for the download date
    if (projected) land <- sf::st_transform(land, crs_out)
    ## GSHHG has no current country borders: lines from Natural Earth 1:10m instead
    if (land_borders) {
      need_pkg("rnaturalearth", "for the country borders with `land_source = \"gshhg\"`")
      brd_file <- file.path(cache_dir, "ne_10m_admin_0_boundary_lines_land.gpkg")
      borders <- tryCatch( # 1. already in cache_dir?
        suppressWarnings(rnaturalearth::ne_load(scale = 10, type = "admin_0_boundary_lines_land",
                                                category = "cultural", destdir = cache_dir,
                                                returnclass = "sf")),
        error = function(e) NULL)
      if (is.null(borders))
        borders <- tryCatch( # 2. if not, download (map is still drawn if this fails)
          rnaturalearth::ne_download(scale = 10, type = "admin_0_boundary_lines_land",
                                     category = "cultural", destdir = cache_dir,
                                     returnclass = "sf"),
          error = function(e) {
            base::warning("Could not download the Natural Earth country borders; the map is drawn ",
                    "without borders (use `land_borders = FALSE` to skip them).\n",
                    "Original error: ", conditionMessage(e), call. = FALSE)
            NULL
          })
      if (!is.null(borders)) {
        old_s2 <- suppressMessages(sf::sf_use_s2(FALSE))   # planar crop in lon/lat
        on.exit(suppressMessages(sf::sf_use_s2(old_s2)), add = TRUE)
        borders <- suppressWarnings(suppressMessages(sf::st_crop(
          borders,
          xmin = max(dl$lon1 - land_margin, -180), xmax = min(dl$lon2 + land_margin, 180),
          ymin = max(dl$lat1 - land_margin, -90),  ymax = min(dl$lat2 + land_margin, 90))))
        suppressMessages(sf::sf_use_s2(old_s2))
        if (projected) borders <- sf::st_transform(borders, crs_out)
        if (nrow(borders) > 0)
          borders_layer <- ggplot2::geom_sf(data = borders, colour = land_col,
                                            linewidth = land_linewidth, inherit.aes = FALSE)
      }
    }
    land_cite <- paste0( # prepare citation for message at end
      "- Land: GSHHG version 2.3.7 (Wessel & Smith 1996, J. Geophys. Res. 101(B4): ",
      "8741-8743, https://doi.org/10.1029/96JB00104; LGPL-3), ",
      c(f = "full", h = "high", i = "intermediate", l = "low", c = "crude")[[gshhg_res_used]],
      " resolution, level 1 (land)",
      if (gshhg_lakes) " with lakes cut out (levels 2 and 3)" else "",
      ", downloaded ", dl_date(gshhg_file), " from NOAA NCEI.",
      if (!is.null(borders_layer))
        paste0("\n- Country borders: Made with Natural Earth (naturalearthdata.com), 1:10m ",
               "layer 'admin_0_boundary_lines_land', downloaded ", dl_date(brd_file), ".")
      else "")
    if (nrow(land) == 0) message("No GSHHG land in the map extent.")
  }
  if (add_land) {
    land_layer <- list( # empty land (open ocean, GSHHG) gives no land layer
      if (nrow(land) > 0)
        ggplot2::geom_sf(data = land, fill = land_fill,
                         colour = land_col, linewidth = land_linewidth,
                         inherit.aes = FALSE),
      borders_layer)
    if (!land_on_top) # add the land below the locations, elevation lines directly on top
      p <- p + land_layer + elev_layer
    sources <- c(sources, land_cite)
  } else {
    p <- p + elev_layer # no land layer: elevation lines below the locations
  }

  ## *(e5): prepare locations: coordinates in the map CRS ----
  if (projected) {
    ok <- !is.na(data[[lon_col]]) & !is.na(data[[lat_col]])
    xy <- matrix(NA_real_, nrow = nrow(data), ncol = 2)
    if (any(ok))
      xy[ok, ] <- to_crs(cbind(data[[lon_col]][ok], data[[lat_col]][ok]), 4326, crs_out)
    data$.map_x <- xy[, 1]; data$.map_y <- xy[, 2]
    x_col <- ".map_x"; y_col <- ".map_y"
  } else {
    x_col <- lon_col; y_col <- lat_col
  }

  ## *(e6): add paths (optional, one colour) and locations coloured by colour_by ----
  ## paths first, so they are drawn below the locations
  if (add_path)
    p <- p + ggplot2::geom_path(data = data,
                                ggplot2::aes(x = .data[[x_col]], y = .data[[y_col]],
                                             group = .data[[id_col]]),
                                colour = path_col, linewidth = path_linewidth)
  p <- p +
    ggplot2::geom_point(data = data,
                        ggplot2::aes(x = .data[[x_col]], y = .data[[y_col]],
                                     fill = .data[[colour_by]]),
                        shape = 21, colour = point_outline, size = point_size,
                        stroke = point_stroke) +
    point_scale

  ## *(e7): if land_on_top = TRUE, add land (and elevation lines) on top of the locations now ----
  if (add_land && land_on_top) p <- p + land_layer + elev_layer

  ## *(e8): specify extent, deal with axis labels (W/E, S/N), and adjust theme ----
  ## CRS: taken from the sf layers (land, EEZ). Without any sf layer it must be set
  ## explicitly, otherwise scale bar and north arrow will fail.
  ## Non-sf layers (contour lines, locations) are already in map units (default_crs = NULL).
  has_sf_layer <- any(vapply(p$layers, function(l) inherits(l$geom, "GeomSf"), logical(1)))
  coord_crs <- if (has_sf_layer) NULL else if (projected) crs_out else sf::st_crs(4326)
  coord_default_crs <- if (projected) NULL else coord_crs

  deg <- intToUtf8(176) # this creates the degree sign (code point 176) and stores it,
  # so the code stays ASCII-only. Alternatively "\u00B0" works too. However, a typed degree
  # sign could cause problems when the file is read with the wrong text encoding.
  lab_lon <- function(x) ifelse(x < 0, paste0(abs(x), deg, "W"),
                                ifelse(x > 0, paste0(x, deg, "E"), paste0("0", deg)))
  lab_lat <- function(x) ifelse(x < 0, paste0(abs(x), deg, "S"),
                                ifelse(x > 0, paste0(x, deg, "N"), paste0("0", deg)))

  p <- p +
    ggplot2::coord_sf(xlim = xlim, ylim = ylim, crs = coord_crs,
                      default_crs = coord_default_crs, expand = FALSE) +
    ggplot2::scale_x_continuous(labels = lab_lon) +
    ggplot2::scale_y_continuous(labels = lab_lat) +
    ggplot2::theme(
      panel.grid       = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = bg_col, colour = NA),
      panel.border     = ggplot2::element_rect(colour = "black", fill = NA, linewidth = .75),
      text             = ggplot2::element_text(family = font_family, face = "plain"),
      plot.background  = ggplot2::element_rect(fill = "white", colour = "white"),
      axis.text.x      = ggplot2::element_text(size = axis_text_size),
      axis.text.y      = ggplot2::element_text(size = axis_text_size),
      axis.title.x     = ggplot2::element_blank(),
      axis.title.y     = ggplot2::element_blank(),
      legend.title     = ggplot2::element_text(size = legend_title_size, face = "bold"),
      legend.text      = ggplot2::element_text(size = legend_text_size),
      legend.position  = legend_position,
      legend.background = ggplot2::element_blank(),
      legend.key       = ggplot2::element_blank(),
      plot.title       = ggplot2::element_text(face = "bold", size = title_size)
    )
  if (!is.null(title)) p <- p + ggplot2::labs(title = title)

  ## *(e9): add scale bar and north arrow (via ggspatial) ----
  if (add_scalebar) {
    need_pkg("ggspatial", "for `add_scalebar = TRUE`")
    p <- p + ggspatial::annotation_scale(location = scalebar_loc,
                                         width_hint = scalebar_width,
                                         bar_cols = scalebar_cols,
                                         line_width = scalebar_linewidth,
                                         style = "bar",
                                         unit_category = "metric",
                                         text_family = font_family,
                                         text_cex = scalebar_text_size)
  }
  if (add_northarrow) {
    need_pkg("ggspatial", "for `add_northarrow = TRUE`")
    arrow_style <- switch(northarrow_style,
      minimal            = ggspatial::north_arrow_minimal(text_family = font_family),
      orienteering       = ggspatial::north_arrow_orienteering(text_family = font_family),
      fancy_orienteering = ggspatial::north_arrow_fancy_orienteering(text_family = font_family),
      nautical           = ggspatial::north_arrow_nautical(text_family = font_family))
    p <- p + ggspatial::annotation_north_arrow(
      location = northarrow_loc,
      which_north = "true",
      height = grid::unit(northarrow_size, "cm"),
      width = grid::unit(northarrow_size, "cm"),
      style = arrow_style)
  }

  ## *(e10): save the map if save_map = TRUE ----
  if (save_map) {
    if (!dir.exists(savedir)) dir.create(savedir, recursive = TRUE)
    ggplot2::ggsave(filename = filesavename, plot = p, path = savedir, width = save_width,
                    height = save_height, units = save_units, dpi = save_dpi)
    message("Map saved as '", filesavename, "' in `savedir`.")
  }

  ## *(e11): print citations for reference in a manuscript ----
  if (cite) {
    versions <- vapply(used_pkgs, function(pk) as.character(utils::packageVersion(pk)),
                       character(1))
    repro <- paste0(
      "- Map extent: lon ", round(bb$lon1, 4), " to ", round(bb$lon2, 4),
      ", lat ", round(bb$lat1, 4), " to ", round(bb$lat2, 4), " (WGS84).\n",
      "- Map projection: ",
      if (projected) paste0(if (aeqd) "azimuthal equidistant (AEQD) centred on the map, "
                            else "", crs_out$input) else "none (WGS84 lon/lat, EPSG:4326)",
      ".\n",
      "- Software: R ", R.version$major, ".", R.version$minor, "; ",
      paste(names(versions), versions, collapse = "; "), ".")
    message(if (length(sources) > 0)
              paste0("Data sources used in this map - please cite:\n",
                     paste(sources, collapse = "\n"), "\n") else "",
            "For reproducibility:\n", repro)
  }

  p
}

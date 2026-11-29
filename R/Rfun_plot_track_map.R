#' Draw a map of movement tracks with bathymetry, landmass, and EEZ boundaries
#'
#' Draws movement tracks (paths and locations) of one or several individuals on a map.
#' Tracks can be coloured by individual, or grouping variables within the data
#' just as e.g. sex, size_class, or similar.
#' Optional layers are downloaded automatically: bathymetry (NOAA ETOPO 2022 via
#' \code{marmap}), topography, i.e. elevation on land (NOAA ETOPO 2022 via \code{marmap},
#' or AWS Terrain Tiles via \code{elevatr}), land with or without country borders (at 
#' 1:10m to 1:110m, via \code{rnaturalearth}) and EEZ boundary lines (Marine
#' Regions). Land can be drawn on top of the tracks (e.g. for exclusively swimming animals)
#' or below them (e.g. for seals, birds, etc.; \code{land_on_top}). Downloads are stored in
#' \code{cache_dir} and reused within the same R session. 
#' The map extent is the bounding box of the locations plus \code{plot_buffer} 
#' (via \code{get_buffered_bbox()}).
#'
#' @param data Data frame or tibble with one row per location.
#' @param id_col Character. Column with the individual ID; one movement path is drawn per ID.
#'   Default \code{"id"}.
#' @param lat_col Character. Name of column containing latitudes (in decimal degrees, WGS84).
#'   Default \code{"lat"}.
#' @param lon_col Character. Name of column containing longitudes (in decimal degrees, WGS84).
#'   Default \code{"lon"}.
#' @param date_col Character or \code{NULL}. Column with timestamp information
#'   for each location. If given, the data are automatically sorted by ID and date 
#'   before drawing, so the paths connect the locations in time order. Not needed
#'   if the data are already arranged by id and timestamp. Default \code{NULL}: 
#'   the rows are drawn in their current order.
#' @param colour_by Character. Column that sets the colour of the paths (and of the points
#'   with \code{point_col_by_group = TRUE}), e.g. the ID or sex. Default: \code{id_col}.
#'   If not left at default, the param must be a character and cannot be an object. 
#'   A numeric column gives a continuous colour gradient.
#' @param colours Optional colours for \code{colour_by}. If the variable you colour by 
#'   is categorical: provide a vector with one colour per group, ideally 
#'   named, e.g. \code{c(F = "#E9BE00", M = "#9E3230")}. If the variable you colour by
#'   is numerical, provide the colours of the gradient. 
#'   Default is \code{NULL}: which uses colours from \code{col_range}.
#' @param col_range Used when \code{colours = NULL}. Either the name of a viridis palette
#'   (\code{"viridis"}, \code{"magma"}, \code{"inferno"}, \code{"plasma"},
#'   \code{"cividis"}, \code{"rocket"}, \code{"mako"}, \code{"turbo"}; via
#'   \code{viridisLite::viridis()}), or a character vector of 2 to 4 colours (start colour,
#'   optional 1-2 middle colours, and end colour; via \code{my_color_range()}).
#'   Please also see documentation of \code{my_color_range()}. If \code{colour_by} 
#'   is categorical: one colour per group; if numeric: gradient. Default \code{"viridis"}
#' @param legend_title Character. Title of the colour legend. Default: \code{colour_by}.
#'   If you specify \code{colour_by} it needs to be a character string, and not
#'   an object.
#' @param legend_labels Labels of the colour legend, e.g. \code{c("female", "male")}.
#'   Default \code{ggplot2::waiver()} (i.e. automatic use of the values of \code{colour_by}).
#' @param track_legend Logical. Default \code{TRUE}: legend for \code{colour_by}
#'   (tracks and, with \code{point_col_by_group = TRUE}, points). If \code{FALSE}: no legend
#'   for the tracks is drawn. The depth legend is set separately with \code{bathy_legend}.
#' @param legend_position Position of all legends: Default \code{"right"}. Other options are
#'   \code{"left"}, \code{"top"}, \code{"bottom"}, or \code{"inside"} (then set
#'   \code{theme(legend.position.inside = c(x, y))} afterwards) or \code{"none"} (no
#'   legends at all).
#' @param point_col Fill colour of the location points. Default \code{"black"}.
#' @param point_outline Outline colour of the location points (shape 21), kept for any
#'   fill colour. Default \code{"black"}.
#' @param point_col_by_group Logical. Default \code{FALSE}. If \code{TRUE}: points 
#'   are filled with the colour of their path (\code{colour_by}), with the outline 
#'   from \code{point_outline}; \code{point_col} is then ignored. Together 
#'   with \code{add_bathy = TRUE} or \code{add_topo = TRUE} this needs the package
#'   \code{ggnewscale}, because the bathymetry/topography rasters already use the fill scale.
#' @param point_size Size of the location points. Default \code{1.15}.
#' @param path_linewidth Line width of the paths. Default \code{0.5}.
#' @param plot_buffer Numeric. Must be >= 0. Degrees added on every side of the 
#'   bounding box of the locations (\code{buffer} of \code{get_buffered_bbox()}). 
#'   Default \code{1}. Ignored when \code{bbox} is given.
#'   Please also see documentation for \code{get_buffered_bbox()}.
#' @param bbox Optional fixed map extent: a list (or named vector) with \code{lon1},
#'   \code{lon2}, \code{lat1}, \code{lat2}, e.g. from \code{get_buffered_bbox()} on all
#'   individuals. Use it for several maps with the same extent (e.g. one map per
#'   individual): bathymetry and EEZ are then downloaded once and read from
#'   \code{cache_dir} for all maps. Locations outside \code{bbox} give a warning.
#'   \code{NULL} (default): extent from \code{data} plus \code{plot_buffer}.
#' @param map_crs Map projection. Default \code{NULL}: no projection, longitude/latitude
#'   (WGS84, EPSG:4326). If set as \code{"aeqd"}: azimuthal equidistant projection centred on the
#'   map; distances from the map centre are true and the scale is nearly constant 
#'   across regional maps. Or any CRS that \code{sf::st_crs()} understands, 
#'   e.g. \code{32612} or \code{"EPSG:32612"} (UTM zone 12N). A projection is 
#'   recommended with \code{add_scalebar = TRUE} on maps that span
#'   more than a few degrees of latitude (see Details). Axis labels stay in degrees.
#' @param add_bathy Logical. Default \code{TRUE}: a bathymetry raster from NOAA (ETOPO 2022)
#'   via \code{marmap::getNOAA.bathy()} is added as a basemap; needs internet 
#'   connection the first time the function is run.
#' @param bathy_res Numeric. Resolution of the bathymetry in arc-minutes (1 arc-minute is
#'   about 1.85 km). Default \code{1}. Please also see documentation of 
#'   \code{marmap::getNOAA.bathy()}.
#' @param bathy_cols Character vector. Provide two colours from deep to shallow. 
#'   Default \code{c("#090B6A", "#AFDCF4")}.
#' @param bathy_legend Logical. Default \code{FALSE}. If \code{TRUE}: legend colour 
#'   bar for depth is added. 
#' @param bathy_legend_title Character. Title of the depth legend. Default
#'   \code{"Depth [m]"}.
#' @param add_topo Logical. Default \code{FALSE}. If \code{TRUE}: a topography raster
#'   (elevation above sea level, values > 0 m) is added on land, e.g. for seals or
#'   terrestrial animals. Can be combined with \code{add_bathy = TRUE} (ocean depth and
#'   land elevation get separate colour scales; needs \code{ggnewscale}). With
#'   \code{add_topo = TRUE} the land layer from \code{add_land} is drawn without fill
#'   (coastline and borders only, \code{land_fill} is ignored), so the topography stays
#'   visible. See Details.
#' @param topo_source Character. Source of the topography. Default \code{"etopo"}: land
#'   values of the same NOAA ETOPO 2022 download as the bathymetry (via
#'   \code{marmap::getNOAA.bathy()}, resolution \code{bathy_res}); no extra package or
#'   download when \code{add_bathy = TRUE}. \code{"elevatr"}: AWS Terrain Tiles via
#'   \code{elevatr::get_elev_raster()}. \code{"elevatr"} allows for much finer resolution
#'   on land (see \code{topo_zoom}) but needs the R package \code{elevatr} and internet the first time.
#'   Please see documentation of \code{elevatr::get_elev_raster()}.
#' @param topo_zoom Numeric. Zoom level (1 to 14) for \code{topo_source = "elevatr"}.
#'   The higher the value the finer, and the download grows about 4 times with every step. 
#'   Cell size is about 1.2 km at zoom 7, 300 m at zoom 9 and 75 m at zoom 11 (at the equator, smaller
#'   towards the poles). Default \code{7}. The zoom and latitude will determine
#'   the resolution of the elevation raster. Ignored with \code{topo_source = "etopo"}.
#'   This corresponds to the parameter 'z' in \code{elevatr::get_elev_raster()}.
#' @param topo_cols Character vector. Two or more colours from low to high elevation.
#'   Default \code{c("#7A9A65", "#E0D5A4", "#9C7A54", "#F2EFE9")} (green, sand, brown,
#'   light grey).
#' @param topo_legend Logical. Default \code{FALSE}. If \code{TRUE}: legend colour bar
#'   for elevation is added.
#' @param topo_legend_title Character. Title of the elevation legend. Default
#'   \code{"Elevation [m]"}.
#' @param bg_col Background colour of the map panel, visible where there is no bathymetry
#'   i.e. if (\code{add_bathy = FALSE}, or outside the raster). Default \code{"white"}.
#' @param add_land Logical. Default \code{TRUE}: land layer from Natural Earth is
#'   added. Please see documentation for \code{rnaturalearth::ne_countries()}.
#' @param land_res Resolution/scale of the Natural Earth land layer. Default \code{10}
#'   (1:10m, most detailed, for regional maps), \code{50} (1:50m) or \code{110}
#'   (1:110m, coarse, for ocean-basin or world maps; small islands are missing).
#'   Please also see documentation for \code{ne_countries()} in \code{rnaturalearth}.
#' @param land_borders Logical. Default \code{TRUE}: print land layer with country borders.
#'   If \code{FALSE}: landmasses without borders only.
#' @param land_on_top Logical. Default \code{FALSE}:
#'   land is drawn below the tracks, so tracks on land are visible (e.g. seals, turtles
#'   that will go on land to nest, terrestrial animals such as wolves). 
#'   If \code{TRUE}: the land layer is drawn on top of the tracks, so locations 
#'   and paths on land are hidden (e.g. for marine animals, where positions on 
#'   land are location errors or paths cut across land). Ignored with \code{add_land = FALSE}.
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
#'   or \code{"minimal"}. See \code{ggspatial::north_arrow_*()} for the different styles).
#' @param northarrow_size Numeric. Height and width of the north arrow in cm. Default \code{1.0}.
#' @param title Character. Optional map title. Default \code{NULL} (i.e. no title).
#' @param title_size Numeric. Font size of the title. Default \code{16}.
#' @param axis_text_size Numeric. Font size of the axis labels. Default \code{15}.
#' @param legend_title_size Font size of the legend titles. Defaults \code{12}.
#' @param legend_text_size Font size of the legend labels. Defaults \code{10}.
#' @param font_family Font of all text, including scale bar and north arrow. Default
#'   \code{"sans"}.
#' @param save_map Logical. \code{TRUE}: the map is also saved as a file with
#'   \code{ggplot2::ggsave()}. Default \code{FALSE}.
#' @param savedir Directory to save the map in. Default \code{tempdir()}, i.e. 
#'   lost when R closes; change to your own folder, e.g. \code{file.path("save_here", "Maps")}. 
#'   No terminal slash needed (removed if given). Auto-created if it doesn't exist.
#' @param filesavename Character. File name including extension. The extension sets the file type (e.g.
#'   \code{".png"}, \code{".tiff"}, \code{".pdf"}). Default is set as today's date +
#'   \code{"_track-map.png"}, e.g. \code{"2026-11-24_track-map.png"}. An existing file
#'   with the same name is overwritten.
#' @param save_width Numeric. Width of the saved file. Default \code{21}. 
#'   Unit is set by \code{save_units}.
#' @param save_height Numeric. Height of the saved file. Default \code{21}.
#'   Unit is set by \code{save_units}.
#' @param save_units Character. Unit of \code{save_width} and \code{save_height}.
#'   Default \code{"cm"}
#' @param save_dpi Numeric. Resolution of the saved file as dpi. Default \code{150}.
#' @param cache_dir Folder where downloads (bathymetry, EEZ, land) are stored and looked
#'   up again. Default \code{tempdir()}. The downloads are reused within the same R session
#'   but deleted when R closes. For a permanent cache (e.g. for offline use, reproducibility) use
#'   your own folder, e.g. \code{file.path(project, "Data_input", "Map_layers")}. No
#'   terminal slash needed (removed if given). Auto-created if it doesn't exist.
#' @param cite Logical. Print citation information for dependencies and downloaded files. 
#'   Default \code{TRUE}: a message lists the citations of the
#'   downloaded data used in the map (with download date taken from the cached file, grid
#'   resolution and layer name) and, for reproducibility, the map extent and the versions
#'   of R and of the packages used. Switch off with \code{FALSE} or \code{suppressMessages()}.
#'
#' @return A \code{ggplot} object. It is not printed, so further layers or \code{theme()}
#'   settings can be added. With \code{save_map = TRUE} the map is also written to
#'   \code{savedir}; layers added afterwards are not in that file (save again with
#'   \code{ggplot2::ggsave()} in that case).
#'
#' @details
#'   1. Order of the different layers from bottom to top is: bathymetry raster,
#'   topography raster, EEZ lines, landmasses, movement points, movement paths. Land is
#'   drawn below the tracks, so locations and paths on land are visible. With
#'   \code{land_on_top = TRUE} the order is: bathymetry raster, topography raster, EEZ
#'   lines, movement points, movement paths, landmasses, so tracks on land are hidden.
#'   With \code{add_topo = TRUE} the landmasses are outlines only, so with
#'   \code{land_on_top = TRUE} only coastlines and borders are drawn over the tracks.
#'
#'   2. Axis labels. Longitudes are labelled W/E and latitudes S/N (e.g. -110 is
#'   "110 degrees W"), so the function works anywhere on the globe.
#'
#'   3. Map extent. Using \code{get_buffered_bbox()} plus \code{plot_buffer}, 
#'   the map extent is clipped to -180 to 180 and -90 to 90. Tracks that cross 
#'   the antimeridian (180 degrees) are not supported.
#'
#'   4. Several maps, e.g. one per individual each call only sees the individuals in its
#'   own \code{data}. Two consequences:
#'   \itemize{
#'     \item Extent: each map gets its own extent and therefore its own bathymetry and EEZ
#'       download. Give all maps the same \code{bbox} (e.g. \code{get_buffered_bbox()} on
#'       all individuals) to download once and keep the same extent.
#'     \item Colours: with \code{colours = NULL}, the colours from \code{col_range} are
#'       recalculated for every call. A map with one individual always gets the first
#'       colour of the range (with the default viridis: dark purple), so an individual
#'       has a different colour in its own map than in the map of all individuals. To
#'       keep the colours consistent, calculate them once for all individuals (e.g. with
#'       \code{viridisLite::viridis()} or \code{my_color_range()}), name them by ID and
#'       pass them to \code{colours} (see examples).
#'   }
#'
#'   5. Bathymetry raster download. \code{marmap::getNOAA.bathy()} saves its download as
#'   \code{tmp.tif} in the working directory. The function therefore switches the working
#'   directory to \code{cache_dir} during the download and back afterwards (also on error),
#'   because in synced or network folders the file can be corrupted while it is read
#'   ("GDAL error 1", "[readValues] cannot read values"). Keep \code{cache_dir} on a local,
#'   non-synced drive (the default \code{tempdir()} is). \code{getNOAA.bathy()} rounds the
#'   requested area to 0.1 degree, which can cut up to 0.05 degree off a side; the area is
#'   therefore rounded outward and widened by 0.1 degree on each side, so the bathymetry
#'   always fills the map (no white strips or corners). The map limits are not changed.
#'
#'   6. Coordinate system and scale bar. Without \code{map_crs} the map is drawn in
#'   longitude/latitude (WGS84, EPSG:4326). There, one degree of longitude gets shorter
#'   towards the poles (about 107 km at 15 degrees N, 91 km at 35 degrees N), so a scale bar
#'   is only correct at its own latitude; on maps spanning many degrees of latitude
#'   the R package \code{ggspatial} reports "Scale on map varies by more than 10\%, 
#'   scale bar may be inaccurate". With \code{map_crs} (e.g. \code{"aeqd"} or a UTM zone)
#'   all layers are projected: tracks and EEZ with \code{sf::st_transform()}, 
#'   land after cropping to the map area, bathymetry with \code{terra::project()} (bilinear). 
#'   The map then shows the smallest rectangle around the requested lon/lat extent, 
#'   and bathymetry, EEZ and landmasses are downloaded for the lon/lat range of that 
#'   rectangle (slightly larger than without projection, so a separate cache file). 
#'   If neither land nor EEZ is drawn, the CRS is set explicitly so that scale bar 
#'   and north arrow work; ggplot2 then draws the bathymetry raster as rectangles, 
#'   which is slower (message "Falling back to drawing as geom_rect()") but looks the same.
#'
#'   7. Bathymetry values. Values >= 0 m (land) are not drawn. The depth legend shows positive
#'   depths (e.g. 2000 instead of -2000), deep at the bottom. The download is stored as
#'   \code{marmap_coord_...csv} in \code{cache_dir}; an identical request (same extent and
#'   resolution) is read from that file.
#'
#'   8. Borders for the Exclusive Economic Zones (EEZ) are downloaded from the 
#'   Marine Regions web service (WFS) for the map extent only and stored as
#'   \code{eez_boundaries_<extent>.geojson} in \code{cache_dir}. Besides EEZ limits
#'   (200 NM lines, treaty and median lines, etc.) this layer contains straight and
#'   archipelagic baselines (\code{line_type}), which are only drawn with
#'   \code{eez_baseline_col}.
#'
#'   9. Landmasses. Land layers are downloaded with \code{rnaturalearth::ne_download()}, 
#'   which does not need the package \code{rnaturalearthhires}, and stored as GPKG 
#'   in \code{cache_dir}; later calls read it with \code{ne_load()}.
#'   If the download fails (e.g. offline), the local countries layer is used if 
#'   the matching package is installed (only for \code{land_borders = TRUE}): 
#'   \code{rnaturalearthhires} for \code{land_res = 10}, \code{rnaturalearthdata} 
#'   for \code{50}, \code{rnaturalearth} itself for \code{110}.
#'
#'   10. Required functions. \code{get_buffered_bbox()} must be loaded, e.g. with
#'   \code{source("Rfun_get_buffered_bbox.R")}. \code{my_color_range()}
#'   (\code{source("Rfun_my_color_range.R")}) is only needed when \code{col_range} is a set
#'   of own colours instead of a viridis palette name.
#'
#'   11. Dependencies:
#'   \itemize{
#'     \item Always: R >= 4.1.0; \code{ggplot2} >= 3.5.0 (legend frame/ticks via
#'       \code{guide_colourbar(theme = )}, \code{legend.position = "inside"}); \code{sf}
#'       (with \code{map_crs} also \code{st_transform()}, \code{st_crop()},
#'       \code{st_make_valid()}, \code{sf_use_s2()}; \code{s2} is installed with sf);
#'       the base packages \code{grid}, \code{stats}, \code{utils}; \code{viridisLite} for
#'       the default colours (installed together with ggplot2).
#'     \item Only when the option is used: \code{marmap} (\code{add_bathy = TRUE}, or
#'       \code{add_topo = TRUE} with \code{topo_source = "etopo"});
#'       \code{rnaturalearth} (\code{add_land = TRUE}); \code{ggspatial} >= 1.1.0
#'       (\code{add_scalebar}, \code{add_northarrow}; uses \code{text_cex},
#'       \code{line_width}, \code{bar_cols}, \code{text_family}); \code{ggnewscale}
#'       (\code{point_col_by_group = TRUE} with \code{add_bathy = TRUE} or
#'       \code{add_topo = TRUE}, and \code{add_bathy = TRUE} with \code{add_topo = TRUE});
#'       \code{terra} (\code{map_crs} together with \code{add_bathy = TRUE} or
#'       \code{add_topo = TRUE}, and \code{topo_source = "elevatr"}: \code{terra::rast()},
#'       \code{terra::project()}, \code{terra::writeRaster()}) and \code{raster}
#'       (\code{marmap::as.raster()} and \code{elevatr::get_elev_raster()} return a
#'       raster object; installed together with marmap and elevatr); \code{elevatr}
#'       (\code{topo_source = "elevatr"}); for
#'       \code{save_map = TRUE} with \code{".svg"} the package \code{svglite}.
#'     \item Optional: \code{rnaturalearthhires} (\code{land_res = 10}) or
#'       \code{rnaturalearthdata} (\code{land_res = 50}), only as offline fallback for the
#'       land layer.
#'   }
#'   The function stops with a clear message if a needed package is missing. Tested with
#'   R 4.4.1, ggplot2 4.0.3, sf 1.1.1, marmap 1.0.12, rnaturalearth 1.2.0,
#'   ggspatial 1.1.10, ggnewscale 0.5.0, viridisLite 0.4.3, terra 1.9.34, raster 3.6.32,
#'   elevatr 0.99.1.
#'
#'   12. Citations (listed by the message with \code{cite = TRUE}):
#'   \itemize{
#'     \item Bathymetry: NOAA National Centers for Environmental Information (2022). ETOPO
#'       2022 15 Arc-Second Global Relief Model. https://doi.org/10.25921/fd45-gt74
#'       (CC0 1.0; not for navigation), plus the \code{marmap} citation from
#'       \code{citation("marmap")}.
#'     \item EEZ: Flanders Marine Institute (2023). Maritime Boundaries Geodatabase:
#'       Maritime Boundaries and Exclusive Economic Zones (200NM), version 12.
#'       https://doi.org/10.14284/632 (CC-BY 4.0).
#'     \item Land: Made with Natural Earth (naturalearthdata.com).
#'     \item Topography with \code{topo_source = "etopo"}: as bathymetry (ETOPO 2022).
#'     \item Topography with \code{topo_source = "elevatr"}: AWS Terrain Tiles
#'       (https://registry.opendata.aws/terrain-tiles/), which contain 3DEP, SRTM and
#'       GMTED2010 content courtesy of the U.S. Geological Survey and ETOPO1 content
#'       courtesy of NOAA, plus the \code{elevatr} citation from
#'       \code{citation("elevatr")}.
#'   }
#'
#'   13. Topography. \code{add_topo = TRUE} draws only values > 0 m (above sea level);
#'   the bathymetry draws only values < 0 m, so both together cover land and ocean
#'   without overlap. The rasters and the \code{rnaturalearth} coastline come from different
#'   sources, so along the coast small gaps or overlaps of up to about one raster cell
#'   are possible; the coastline drawn on top hides most of them. With both
#'   \code{add_bathy = TRUE} and \code{add_topo = TRUE}, land cells of the bathymetry
#'   are drawn in the shallowest depth colour below the topography, so cells where the
#'   sources disagree (e.g. lagoons, salt flats at 0 m) are not left white. With
#'   \code{topo_source = "elevatr"} the raster is downloaded for the map extent with
#'   \code{clip = "bbox"} and stored as \code{elevatr_aws_z<zoom>_<extent>.tif} in
#'   \code{cache_dir}; an identical request is read from that file. Keep
#'   \code{topo_zoom} moderate for large areas: high zoom levels over a whole region
#'   mean large downloads and many raster cells which causes slow plotting.
#'
#' @author Vital Heim
#'
#' @seealso \code{get_buffered_bbox()}, \code{my_color_range()},
#'   \code{\link[marmap]{getNOAA.bathy}}, \code{\link[rnaturalearth]{ne_download}},
#'   \code{\link[ggspatial]{annotation_scale}}
#'
#' @examples
#' \dontrun{
#' # needs internet the first time
#' source("Rfun_get_buffered_bbox.R")
#' source("Rfun_my_color_range.R")
#' 
#' # three sharks in the Gulf of Mexico, 50 daily locations each: straight lines between
#' # a few waypoints, plus a small regular wiggle (no random numbers, same data everywhere)
#' wp <- list(
#'   A = data.frame(lon = c(-83.6, -85.5, -87.5, -89.8, -91.5),   # Tampa to off Louisiana
#'                  lat = c( 27.5,  28.2,  28.8,  28.5,  27.9)),
#'   B = data.frame(lon = c(-96.5, -96.4, -96.6, -94.0, -92.5),   # off Texas to Campeche
#'                  lat = c( 27.0,  24.5,  21.5,  20.0,  21.0)),
#'   C = data.frame(lon = c(-85.8, -86.5, -87.0, -89.5, -90.5),   # Yucatan Channel, Loop Current
#'                  lat = c( 21.8,  24.0,  26.0,  25.5,  23.5))
#' )
#' trk <- do.call(rbind, lapply(names(wp), function(id) {
#'   w <- wp[[id]]; k <- seq(1, nrow(w), length.out = 50)
#'   data.frame(shark = id,
#'              time  = as.POSIXct("2025-01-01", tz = "UTC") + (0:49) * 86400,
#'              lat   = approx(seq_len(nrow(w)), w$lat, k)$y + 0.08 * sin(1:50),
#'              lon   = approx(seq_len(nrow(w)), w$lon, k)$y + 0.08 * cos(1:50),
#'              sex   = if (id == "B") "M" else "F")
#' }))
#'
#' # map with one colour per shark, with scale bar and north arrow
#' plot_track_map(trk, id_col = "shark", date_col = "time", legend_title = "Shark-ID",
#'                add_scalebar = TRUE, add_northarrow = TRUE)
#'
#' # projected (azimuthal equidistant) map: accurate scale bar on large maps
#' plot_track_map(trk, id_col = "shark", date_col = "time", map_crs = "aeqd",
#'                add_scalebar = TRUE, add_northarrow = TRUE)
#'
#' # map with title, larger axis labels, other north arrow, and saved as png
#' plot_track_map(trk, id_col = "shark", date_col = "time", legend_title = "Shark-ID",
#'                title = "Shark tracks in colour", title_size = 16, axis_text_size = 12,
#'                add_northarrow = TRUE, northarrow_style = "fancy_orienteering",
#'                save_map = TRUE, savedir = tempdir(),
#'                filesavename = paste0(Sys.Date(), "_shark_tracks.png"))
#' # the map is saved in the temporary folder of the R session:
#' file.path(tempdir(), paste0(Sys.Date(), "_shark_tracks.png"))
#'
#' # map with tracks by sex, land without borders, no bathymetry, depth legend off
#' plot_track_map(trk, id_col = "shark", date_col = "time", colour_by = "sex",
#'                colours = c(F = "#E9BE00", M = "#9E3230"),
#'                legend_title = "Sex", legend_labels = c("female", "male"),
#'                add_bathy = FALSE, land_borders = FALSE)
#'
#' # tracks on land visible, ocean depth plus land elevation (ETOPO, no extra download)
#' plot_track_map(trk, id_col = "shark", date_col = "time",
#'                add_topo = TRUE, topo_legend = TRUE, bathy_legend = TRUE)
#'
#' # finer topography from elevatr (AWS Terrain Tiles), zoom 8
#' plot_track_map(trk, id_col = "shark", date_col = "time",
#'                add_topo = TRUE, topo_source = "elevatr", topo_zoom = 8)
#'
#' # one map per shark, all with the same extent and the same colour per shark:
#' # 1. extent from all sharks so that bathymetry/EEZ downloaded only once
#' bb_all <- get_buffered_bbox(trk, buffer = 1)
#' # 2. colours for all sharks, named by ID so that each shark keeps its colour in every map
#' ids <- sort(unique(trk$shark))
#' shark_cols <- setNames(viridisLite::viridis(length(ids)), ids)
#' # or own colours: setNames(my_color_range("#FFFFCC", "#800026", n_colors = length(ids),
#' #                         colrange_mid1 = "#FEB24C", colrange_mid2 = "#E31A1C"), ids)
#' # 3. one map per shark
#' maps <- lapply(split(trk, trk$shark), plot_track_map, id_col = "shark",
#'                date_col = "time", bbox = bb_all, colours = shark_cols,
#'                legend_title = "Shark-ID", cite = FALSE)
#' maps[["A"]]
#' }
#'
#' @export
plot_track_map <- function(data,
                           id_col = "id", 
                           lat_col = "lat", 
                           lon_col = "lon", 
                           date_col = NULL,
                           colour_by = id_col, 
                           colours = NULL,
                           col_range = "viridis",
                           legend_title = colour_by, 
                           legend_labels = ggplot2::waiver(),
                           track_legend = TRUE, 
                           legend_position = "right",
                           point_col = "black", 
                           point_outline = "black",
                           point_col_by_group = FALSE,
                           point_size = 1.15, 
                           path_linewidth = 0.5,
                           plot_buffer = 1, 
                           bbox = NULL, 
                           map_crs = NULL,
                           add_bathy = TRUE, 
                           bathy_res = 1,
                           bathy_cols = c("#090B6A", "#AFDCF4"),
                           bathy_legend = FALSE, 
                           bathy_legend_title = "Depth [m]",
                           add_topo = FALSE, 
                           topo_source = c("etopo", "elevatr"),
                           topo_zoom = 7,
                           topo_cols = c("#7A9A65", "#E0D5A4", "#9C7A54", "#F2EFE9"),
                           topo_legend = FALSE, 
                           topo_legend_title = "Elevation [m]",
                           bg_col = "white",
                           add_land = TRUE, 
                           land_res = 10, 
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
                           filesavename = paste0(Sys.Date(), "_track-map.png"),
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
  ## ggplot2 and sf are always required, other packages are only checked
  ## when their layer is switched on
  need_pkg("ggplot2", "for plotting")
  need_pkg("sf", "for the map (coord_sf, geom_sf)")

  ## (b) input checks ----
  ### check that all argument requirements are met, columns are present, and
  ### coordinates in correct format.
  if (!is.data.frame(data))
    stop("`data` must be a data frame or tibble.")

  args <- list(id_col = id_col, lat_col = lat_col, lon_col = lon_col, colour_by = colour_by)
  if (!is.null(date_col)) args$date_col <- date_col
  bad_arg <- !vapply(args, function(a) is.character(a) && length(a) == 1 && !is.na(a),
                     logical(1)) # all args must be exactly one character string
  if (any(bad_arg)) # each of the names must exist as a column in data
    stop("`", paste(names(args)[bad_arg], collapse = "`, `"),
         "` must be a single column name (character).")
  cols <- unlist(args)
  missing_col <- !cols %in% names(data)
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
  
  ### logical switches: these arguments must be either TRUE or FALSE
  flags <- list(track_legend = track_legend,
                point_col_by_group = point_col_by_group, add_bathy = add_bathy,
                bathy_legend = bathy_legend, add_topo = add_topo, topo_legend = topo_legend,
                add_land = add_land, land_borders = land_borders,
                land_on_top = land_on_top,
                add_eez = add_eez, add_scalebar = add_scalebar,
                add_northarrow = add_northarrow, save_map = save_map, cite = cite)
  bad_flag <- !vapply(flags, function(f) is.logical(f) && length(f) == 1 && !is.na(f),
                      logical(1))
  if (any(bad_flag))
    stop("`", paste(names(flags)[bad_flag], collapse = "`, `"), "` must be TRUE or FALSE.")
  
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
  ### landmass, resolution must be either 10, 50, 110
  if (add_land && !(is.numeric(land_res) && length(land_res) == 1 && land_res %in% c(10, 50, 110)))
    stop("`land_res` must be 10, 50 or 110 (Natural Earth scale 1:10m, 1:50m, 1:110m).")
  ### bathymetry and topography, define source for topo
  topo_source <- match.arg(topo_source) # topo_source must be "etopo" or "elevatr"
  # match.arg() takes the first value "etopo" as default
  use_etopo <- add_bathy || (add_topo && topo_source == "etopo") # marmap download needed
  if (use_etopo && (!is.numeric(bathy_res) || length(bathy_res) != 1 || is.na(bathy_res) ||
                    bathy_res <= 0)) # use_etopo is true when noaa download is needed,
    # only then must bathy_res be > 0
    stop("`bathy_res` must be a single number > 0 (arc-minutes).")
  ### topography from elevatr
  if (add_topo && topo_source == "elevatr" &&
      !(is.numeric(topo_zoom) && length(topo_zoom) == 1 && !is.na(topo_zoom) &&
        topo_zoom %in% 1:14)) # topo_zoom must be whole nr. 1-14. checked when add_topo = T 
    # with topo_source "elevatr" - zoom and colour input checks
    stop("`topo_zoom` must be a whole number from 1 to 14.")
  if (add_topo && !(is.character(topo_cols) && length(topo_cols) >= 2))
    stop("`topo_cols` must be 2 or more colours (low to high elevation).")

  ### EEZ baselines input check: NULL or NA (default, not drawn) or a single valid colour
  draw_baselines <- !(is.null(eez_baseline_col) ||
                        (length(eez_baseline_col) == 1 && is.na(eez_baseline_col)))
  if (draw_baselines && !(length(eez_baseline_col) == 1 &&
                          !inherits(try(grDevices::col2rgb(eez_baseline_col), silent = TRUE),
                                    "try-error")))
    stop("`eez_baseline_col` must be NULL (baselines not drawn) or a single colour, ",
         "e.g. \"gray45\".")

  ### Movement path colours input check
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
  sizes <- list(scalebar_width = scalebar_width, scalebar_linewidth = scalebar_linewidth,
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
           "\"2025-01-01_track-map.png\" (the extension sets the file type).")
  }
  
  ### Needed helper functions - availability checks
  if (!exists("get_buffered_bbox", mode = "function"))
    stop("Function get_buffered_bbox() not found: source Rfun_get_buffered_bbox.R first.")
  colour_is_num <- is.numeric(data[[colour_by]])
  if (!colour_is_num && is.null(colours) && !col_is_viridis &&
      !exists("my_color_range", mode = "function"))
    stop("Function my_color_range() not found: source Rfun_my_color_range.R first, ",
         "or give `colours`, or use a viridis palette in `col_range`.")
  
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

  ## *(e1): NOAA ETOPO 2022 via marmap (bathymetry, and topography "etopo") ----
  if (use_etopo) {
    need_pkg("marmap", "for `add_bathy = TRUE` or `topo_source = \"etopo\"`")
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
    ## get bathymetry raster from NOAA/ETOPO
    b <- marmap::getNOAA.bathy(lon1 = bdl$lon1, lon2 = bdl$lon2, lat1 = bdl$lat1,
                               lat2 = bdl$lat2, resolution = bathy_res, 
                               keep = TRUE, # saves info into cache_dir, so the next function call
                               # with the same area does not require re-download
                               path = cache_dir)
    setwd(old_wd)
    if (projected) { # reproject the raster to the map CRS. Without projection
      # we can directly make a xyz table using marmap::fortify.bathy()
      need_pkg("terra", "for `add_bathy`/`add_topo` together with `map_crs`")
      need_pkg("raster", paste("for `add_bathy`/`add_topo` together with `map_crs`",
                               "- should be installed with marmap"))
      r <- terra::rast(marmap::as.raster(b)) # convert grid to terra raster
      r <- terra::project(r, crs_out$wkt, method = "bilinear")
      etopo_df <- rast_df(r)
    } else {
      etopo_df <- marmap::fortify.bathy(b) # create table with columns x (lon), y (lat), z (elevation, m)
    }
    bathy_file <- file.path(cache_dir, paste0("marmap_coord_", bdl$lon1, ";", bdl$lat1, ";",
                                              bdl$lon2, ";", bdl$lat2, "_res_", bathy_res, ".csv"))
    etopo_what <- if (add_bathy && add_topo && topo_source == "etopo") "Bathymetry and topography"
                  else if (add_bathy) "Bathymetry" else "Topography"
    sources <- c(sources, paste0(
      "- ", etopo_what, ": NOAA National Centers for Environmental Information (2022). ETOPO 2022 ",
      "15 Arc-Second Global Relief Model. https://doi.org/10.25921/fd45-gt74 (CC0 1.0). ",
      "Grid resolution ", bathy_res, " arc-minute(s), downloaded ", dl_date(bathy_file),
      " with marmap::getNOAA.bathy(). marmap: ",
      gsub("\\s+", " ",                                   # one line, no line breaks
           gsub("_([^_]+)_", "\\1",                        # remove markdown italics _..._
                paste(format(utils::citation("marmap"), style = "text"), collapse = " ")))))
  }

  ## **(e1.1): add bathymetry layer (ocean, values < 0 m) ----
  if (add_bathy) {
    b_df <- etopo_df
    ## land not drawn; with switched on topography, land cells get 0 m (shallowest colour) instead,
    ## so coastal cells where the two sources disagree (e.g. lagoons) are not white
    b_df$z[b_df$z >= 0] <- if (add_topo) 0 else NA
    bathy_guide <- if (bathy_legend) { # legend added as framed colour bar in legend position 2
      ggplot2::guide_colourbar(order = 2,
                               theme = ggplot2::theme(
                                 legend.frame = ggplot2::element_rect(colour = "black"),
                                 legend.ticks = ggplot2::element_line(colour = "black")))
    } else "none"
    p <- p +
      ggplot2::geom_raster(data = b_df, # add the raster
                           ggplot2::aes(x = .data[["x"]], y = .data[["y"]], fill = .data[["z"]])) +
      ggplot2::scale_fill_gradientn(colours = bathy_cols, na.value = "transparent",
                                    name = bathy_legend_title,
                                    labels = function(x) abs(x), # abs() changes so 
                                    # depth is e.g. 2000 instead of -2000
                                    guide = bathy_guide)
  }

  ## **(e1.2): topography layer (land, values > 0 m): ETOPO or elevatr (AWS Terrain Tiles) ----
  if (add_topo) {
    if (topo_source == "etopo") {
      t_df <- etopo_df
    } else {
      need_pkg("elevatr", "for `topo_source = \"elevatr\"`")
      need_pkg("terra", "for `topo_source = \"elevatr\"`")
      need_pkg("raster", "for `topo_source = \"elevatr\"`")
      topo_file <- file.path(cache_dir, paste0( #filename built from zoom and extent
        "elevatr_aws_z", topo_zoom, "_",
        paste(round(c(dl$lon1, dl$lat1, dl$lon2, dl$lat2), 4), collapse = "_"), ".tif"))
      if (!file.exists(topo_file)) { # if file does not yet exist, new download
        ## two corner points in lon/lat; clip = "bbox" cuts the tiles to their bounding box
        loc <- data.frame(x = c(dl$lon1, dl$lon2), y = c(dl$lat1, dl$lat2))
        tr <- tryCatch(
          suppressMessages(elevatr::get_elev_raster(locations = loc, z = topo_zoom,
                                                    prj = "EPSG:4326", src = "aws",
                                                    clip = "bbox", verbose = FALSE)),
          error = function(e)
            stop("Could not download the topography with elevatr (no internet?). ",
                 "Use `topo_source = \"etopo\"` or `add_topo = FALSE`.\n",
                 "Original error: ", conditionMessage(e), call. = FALSE))
        terra::writeRaster(terra::rast(tr), topo_file, overwrite = TRUE)
      }
      r <- terra::rast(topo_file) # create terra raster and project
      if (projected) r <- terra::project(r, crs_out$wkt, method = "bilinear")
      t_df <- rast_df(r)
      sources <- c(sources, paste0( # add citations for the end message
        "- Topography: AWS Terrain Tiles (https://registry.opendata.aws/terrain-tiles/), ",
        "zoom ", topo_zoom, ", downloaded ", dl_date(topo_file),
        " with elevatr::get_elev_raster(); contains 3DEP, SRTM and GMTED2010 content ",
        "courtesy of the U.S. Geological Survey and ETOPO1 content courtesy of NOAA. elevatr: ",
        gsub("\\s+", " ",
             gsub("_([^_]+)_", "\\1",
                  paste(format(utils::citation("elevatr"), style = "text"), collapse = " ")))))
    }
    t_df$z[t_df$z <= 0] <- NA # ocean not drawn, since we only want topo
    if (add_bathy) { # however, fill is already used by the bathymetry, need new fill scale
      need_pkg("ggnewscale", "for `add_bathy = TRUE` together with `add_topo = TRUE`")
      p <- p + ggnewscale::new_scale_fill()
    }
    topo_guide <- if (topo_legend) { # if true, topo legend added as framed bar in legend position 3
      ggplot2::guide_colourbar(order = 3,
                               theme = ggplot2::theme(
                                 legend.frame = ggplot2::element_rect(colour = "black"),
                                 legend.ticks = ggplot2::element_line(colour = "black")))
    } else "none"
    p <- p +
      ggplot2::geom_raster(data = t_df,
                           ggplot2::aes(x = .data[["x"]], y = .data[["y"]], fill = .data[["z"]])) +
      ggplot2::scale_fill_gradientn(colours = topo_cols, na.value = "transparent",
                                    name = topo_legend_title, guide = topo_guide)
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

  ## *(e3): select colours for colour_by ----
  if (!colour_is_num && is.null(colours)) {
    grp <- data[[colour_by]]
    lv <- if (is.factor(grp)) levels(droplevels(grp)) else sort(unique(stats::na.omit(grp)))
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
  if (colour_is_num && is.null(colours))
    colours <- if (col_is_viridis) viridisLite::viridis(256, option = col_range) else col_range
  ## same scale for path colour and point fill; identical name/labels/values/guide
  ## make ggplot2 merge both into one legend
  track_scale <- function(aesthetic) {
    if (colour_is_num) {
      ggplot2::scale_colour_gradientn(colours = colours, name = legend_title,
                                      labels = legend_labels, aesthetics = aesthetic,
                                      guide = if (track_legend)
                                        ggplot2::guide_colourbar(order = 1) else "none")
    } else {
      ggplot2::scale_colour_manual(values = colours, name = legend_title,
                                   labels = legend_labels, drop = FALSE,
                                   aesthetics = aesthetic,
                                   guide = if (track_legend)
                                     ggplot2::guide_legend(order = 1) else "none")
    }
  }

  ## *(e4): add landmasses (from rnaturalearth: define scale via land_res) ----
  ## land_on_top = TRUE: land is added after the tracks (hides tracks on land);
  ## see below.
  ## FALSE (default): land is added here, below the tracks (e.g. seals, terrestrial animals)
  if (add_land) {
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
    ## if add_topo = TRUE, we want land outlines only (coastline, borders), 
    ## so the topography stays visible
    land_layer <- ggplot2::geom_sf(data = land, fill = if (add_topo) NA else land_fill,
                                   colour = land_col, linewidth = land_linewidth,
                                   inherit.aes = FALSE)
    if (!land_on_top) p <- p + land_layer # add the land below the tracks
    sources <- c(sources, paste0( # prepare citation for message at end
      "- Land: Made with Natural Earth (naturalearthdata.com), 1:", land_res, "m layer '",
      ne_layer, "', ",
      if (land_src == "local") paste0("local copy from package ", ne_local_pkg, ".")
      else paste0("downloaded ", dl_date(ne_file), ".")))
  }

  ## *(e5): prepare tracks: coordinates in the map CRS ----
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

  ## *(e6): add and colour tracks: points (shape 21: fill + outline) and paths ----
  if (point_col_by_group) {
    if (add_bathy || add_topo) {     # fill is already used by the rasters: new fill scale
      need_pkg("ggnewscale", paste("for `point_col_by_group = TRUE` together with",
                                   "`add_bathy = TRUE` or `add_topo = TRUE`"))
      p <- p + ggnewscale::new_scale_fill()
    }
    p <- p +
      ggplot2::geom_point(data = data,
                          ggplot2::aes(x = .data[[x_col]], y = .data[[y_col]],
                                       fill = .data[[colour_by]]),
                          shape = 21, colour = point_outline, size = point_size) +
      track_scale("fill")
  } else {
    p <- p + ggplot2::geom_point(data = data,
                                 ggplot2::aes(x = .data[[x_col]], y = .data[[y_col]]),
                                 shape = 21, fill = point_col, colour = point_outline,
                                 size = point_size)
  }
  p <- p +
    ggplot2::geom_path(data = data,
                       ggplot2::aes(x = .data[[x_col]], y = .data[[y_col]],
                                    group = .data[[id_col]],
                                    colour = .data[[colour_by]]),
                       linewidth = path_linewidth) +
    track_scale("colour")

  ## *(e7): if land_on_top = TRUE, add land on top of the tracks now ----
  if (add_land && land_on_top) p <- p + land_layer

  ## *(e8): specify extent, deal with axis labels (W/E, S/N), and adjust theme ----
  ## CRS: taken from the sf layers (land, EEZ). Without any sf layer it must be set
  ## explicitly, otherwise scale bar and north arrow will fail. Not set otherwise, because an
  ## explicit CRS makes ggplot2 draw the bathymetry raster as slow rectangles.
  ## Non-sf layers (raster, tracks) are already in map units (default_crs = NULL).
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

###
# The figures of the publication, redrawn from a publication dataset build.
#   Carver et al. (2026) Plants People Planet, doi 10.1002/ppp3.70246
#
#   Rscript work2026/figureData/regenerateFigures.R <stamp> [parts]
#     stamp : build stamp, e.g. 20261118_genus -> data/datasetsForPublication_<stamp>/
#     parts : comma list of fig1,fig2,fig3,fig4,supp (default: all)
#
#   Figure 1  predicted taxonomic richness map                    speciesrichness_1km.tif
#   Figure 2  (a) annual mean temperature, (b) annual             environementalDataForBoxPlots.csv
#             precipitation at the occurrences; G records in red
#   Figure 3  gap analysis scores per taxon                       gapAnalysisSummary-sheet6.csv
#   Figure 4  richness map with protected areas: without Vitis    speciesrichness_1km.tif,
#             occurrences, with occurrences, prioritized set      pointsInProtectedAreasUpdate.csv,
#             numbered in the order of the optimal-areas sheet    optimalProtectedAreas-sheet10.csv, WDPA vector
#   Figure S2 Figure 2's plot for every predictor (one page each)
#   Figures S3-S6 ex situ / in situ, geographic / ecological gap  grsEX_map, ersexRichness, grsIn_map, ersinRichness
#             richness maps (order assumed from the text; the SI file was not to hand)
#   Not drawn: Figure S1 (occurrence clusters) and Figure S7 (buffer sizes), whose layout is unknown.
#
# Output: data/figures_<stamp>/ as PNG (300 dpi) and PDF, plus figureIndex.csv. Nothing is computed
# here beyond display: every value drawn comes from the build folder. Taxa follow the build: species
# assessed through their varieties (V. aestivalis, V. cinerea) are not drawn in Figures 2 and 3, as
# in the published figures.
###
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(stringr)
  library(ggplot2); library(terra); library(tidyterra); library(sf); library(patchwork)
})
terra::terraOptions(progress = 0); sf_use_s2(FALSE)

args  <- commandArgs(trailingOnly = TRUE)
stamp <- if (length(args) >= 1) args[1] else stop("give a build stamp, e.g. 20261118_genus")
parts <- if (length(args) >= 2) strsplit(args[2], ",")[[1]] else c("fig1", "fig2", "fig3", "fig4", "supp")
inDir  <- paste0("data/datasetsForPublication_", stamp)
outDir <- paste0("data/figures_", stamp)
if (!dir.exists(inDir)) stop("no build folder: ", inDir)
dir.create(outDir, showWarnings = FALSE)
inFile <- function(f) file.path(inDir, f)
index <- list()
saveFig <- function(p, name, width, height, inputs, what) {
  ggsave(file.path(outDir, paste0(name, ".png")), p, width = width, height = height, dpi = 300, bg = "white")
  ggsave(file.path(outDir, paste0(name, ".pdf")), p, width = width, height = height, bg = "white")
  index[[name]] <<- tibble(figure = name, shows = what, inputs = paste(inputs, collapse = "; "))
  message("wrote ", name)
}
pooledSpecies <- c("Vitis aestivalis", "Vitis cinerea")     # represented by their varieties

# ---- shared map pieces -----------------------------------------------------------------------
mapCRS <- "+proj=laea +lat_0=25 +lon_0=-95 +datum=WGS84 +units=m"
xlim <- c(-3.35e6, 3.95e6); ylim <- c(-2.25e6, 3.05e6)
# classes of the published legend (1 to 10)
taxaPal <- c("#ffffb2", "#fecc5c", "#fd8d3c", "#f03b20", "#e31a1c", "#bd0026", "#800026", "#5c0a22", "#4a1486", "#2a0845")
needMaps <- any(c("fig1", "fig4", "supp") %in% parts)
if (needMaps) {
  land  <- rnaturalearth::ne_countries(scale = 50, returnclass = "sf") |> st_geometry() |>
    st_crop(c(xmin = -170, xmax = -30, ymin = -15, ymax = 75)) |> st_transform(mapCRS)
  admin <- rnaturalearth::ne_states(country = c("united states of america", "canada", "mexico"), returnclass = "sf") |>
    st_geometry() |> st_transform(mapCRS)
}
# 30 arc-second layers are drawn at 2.5 arc-minutes keeping the cell maximum, then projected
readMap <- function(f) {
  r <- terra::rast(inFile(f))
  if (terra::res(r)[1] < 0.02) r <- terra::aggregate(r, fact = 5, fun = "max", na.rm = TRUE)
  r[r == 0] <- NA
  r <- terra::project(terra::trim(r), mapCRS, method = "near", res = 5000)
  terra::as.factor(r)
}
scaleBar <- function(x0, y0) {
  km <- c(0, 500, 1000)
  list(annotate("segment", x = x0, xend = x0 + 1e6, y = y0, yend = y0, linewidth = 0.4),
       annotate("segment", x = x0 + km * 1000, xend = x0 + km * 1000, y = y0, yend = y0 + 6e4, linewidth = 0.4),
       annotate("text", x = x0 + km * 1000, y = y0 + 1.5e5, label = c("0", "500", "1,000 km"), size = 2.9, hjust = c(0.5, 0.5, 0.3)))
}
baseMap <- function(r, legendTitle = "Potential number of taxa") {
  lv <- as.integer(as.character(terra::levels(r)[[1]][, 2]))
  ggplot() +
    geom_sf(data = land, fill = "grey85", colour = NA) +
    geom_spatraster(data = r, maxcell = 5e6) +
    scale_fill_manual(values = setNames(taxaPal[pmin(lv, 10)], lv), na.value = NA, na.translate = FALSE, name = legendTitle,
                      guide = guide_legend(order = 1, keywidth = unit(0.45, "cm"), keyheight = unit(0.33, "cm"))) +
    geom_sf(data = admin, fill = NA, colour = "grey70", linewidth = 0.08) +
    geom_sf(data = land, fill = NA, colour = "grey60", linewidth = 0.12)
}
mapTheme <- function(legendPos = c(0.02, 0.30)) list(
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE, datum = NA),
  theme_void(base_size = 9),
  theme(legend.position = "inside", legend.position.inside = legendPos, legend.justification = c(0, 1),
        legend.title = element_text(face = "bold", size = 9), legend.text = element_text(size = 8),
        legend.spacing.y = unit(0.15, "cm"), panel.background = element_rect(fill = "white", colour = NA)))
mapW <- 7.5; mapH <- mapW * diff(ylim) / diff(xlim)

# ---- Figure 1 --------------------------------------------------------------------------------
if ("fig1" %in% parts) {
  f <- "speciesrichness_1km.tif"
  nTaxa <- tryCatch(nrow(read_csv(inFile("speciesUsed_speciesrichness.csv"), show_col_types = FALSE)), error = function(e) NA)
  p <- baseMap(readMap(f)) + scaleBar(-2.2e6, -1.75e6) + mapTheme()
  saveFig(p, "Figure1_predictedRichness", mapW, mapH, f, paste0("Predicted taxonomic richness; ", nTaxa, " distributions combined"))
}

# ---- Figure 2 and Figure S2 ------------------------------------------------------------------
if (any(c("fig2", "supp") %in% parts)) {
  f <- "environementalDataForBoxPlots.csv"
  d <- read_csv(inFile(f), show_col_types = FALSE) |> filter(presence == 1, !taxon %in% pooledSpecies)
  taxa <- sort(unique(d$taxon))
  d$taxon <- factor(d$taxon, levels = rev(taxa))                       # alphabetical, top to bottom
  boxFill <- setNames(grDevices::colorRampPalette(c("#7fc4c4", "#b9dcc9", "#f3f3cf"))(length(taxa)), taxa)
  vn <- read_csv(inFile("modelVaraible-sheet2.csv"), show_col_types = FALSE); names(vn) <- c("var", "title")
  axisLab <- function(v) {
    n <- suppressWarnings(as.integer(str_extract(v, "(?<=bio_)\\d+")))
    if (is.na(n)) return(NULL)
    if (n %in% c(1, 2, 5:11)) "Temperature (°C)" else if (n %in% c(12:14, 16:19)) "Precipitation (mm)" else NULL
  }
  boxPlot <- function(v, title = NULL, tag = NULL) {
    if (is.null(title)) title <- if (v %in% vn$var) vn$title[vn$var == v] else v
    ggplot(d, aes(.data[[v]], taxon)) +
      geom_jitter(data = filter(d, type != "G"), colour = "grey60", alpha = 0.35, size = 0.5, height = 0.25, width = 0, stroke = 0) +
      geom_boxplot(aes(fill = taxon), outlier.shape = NA, linewidth = 0.3, width = 0.7) +
      geom_jitter(data = filter(d, type == "G"), colour = "#e41a1c", alpha = 0.85, size = 0.7, height = 0.25, width = 0, stroke = 0) +
      scale_fill_manual(values = boxFill, guide = "none") +
      scale_x_continuous(labels = scales::comma) +
      labs(title = title, x = axisLab(v), y = NULL, tag = tag) + theme_bw(base_size = 9) +
      theme(plot.title = element_text(face = "bold", hjust = 0.5, size = 12), axis.title.x = element_text(face = "bold"),
            axis.text.y = element_text(face = "italic", size = 7.5, colour = "black"), plot.tag = element_text(face = "bold"),
            plot.tag.position = c(0.02, 0.985), panel.grid.minor = element_blank())
  }
  if ("fig2" %in% parts) {
    p <- boxPlot("bio_1", "Annual mean temperature", "(a)") / boxPlot("bio_12", "Annual mean precipitation", "(b)")
    saveFig(p, "Figure2_ecogeographic", 7.5, 9.6, f, "Annual mean temperature and annual precipitation at the occurrences per taxon; germplasm records in red")
  }
  if ("supp" %in% parts) {
    vars <- setdiff(names(d), c("presence", "type", "geometry", "taxon"))
    pdf(file.path(outDir, "FigureS2_allPredictors.pdf"), width = 7.5, height = 5.2)
    for (v in vars) print(boxPlot(v))
    dev.off()
    index[["FigureS2_allPredictors"]] <- tibble(figure = "FigureS2_allPredictors", inputs = f,
      shows = paste0("Figure 2's plot for each of the ", length(vars), " predictors, one page each"))
    message("wrote FigureS2_allPredictors (", length(vars), " pages)")
  }
}

# ---- Figure 3 --------------------------------------------------------------------------------
if ("fig3" %in% parts) {
  f <- "gapAnalysisSummary-sheet6.csv"
  s <- read_csv(inFile(f), show_col_types = FALSE) |> filter(!ID %in% pooledSpecies)
  lv <- c("FCSc-mean", "FCS ex situ", "SRS ex situ", "GRS ex situ", "ERS ex situ", "FCS in situ", "SRS in situ", "GRS in situ", "ERS in situ")
  long <- s |>
    transmute(taxon = ID, `FCSc-mean` = `FCSc mean`,
              `FCS ex situ` = `FCS exsitu score`, `SRS ex situ` = `SRS exsitu`, `GRS ex situ` = `GRS exsitu`, `ERS ex situ` = `ERS exsitu`,
              `FCS in situ` = `FCS insitu score`, `SRS in situ` = `SRS insitu`, `GRS in situ` = `GRS insitu`, `ERS in situ` = `ERS insitu`) |>
    pivot_longer(-taxon, names_to = "score", values_to = "value") |>
    mutate(score = factor(score, lv), taxon = factor(taxon, levels = rev(sort(unique(taxon))))) |>   # every taxon keeps its row
    filter(!is.na(value))
  # small component scores first, the final scores and the mean on top
  long <- arrange(long, score %in% c("FCS ex situ", "FCS in situ"), score == "FCSc-mean")
  bands <- tibble(xmin = c(0, 25, 50, 75), xmax = c(25, 50, 75, 100), fill = c("#ffb4b3", "#ffd380", "#ffff80", "#a8d2a8"),
                  label = c("Urgent\nPriority", "High\nPriority", "Medium\nPriority", "Low\nPriority"))
  n <- nlevels(long$taxon)
  cols   <- setNames(c("red", "black", "blue", "purple", "forestgreen", "black", "blue", "purple", "forestgreen"), lv)
  shapes <- setNames(c(18, 16, 16, 16, 16, 17, 17, 17, 17), lv)
  sizes  <- setNames(c(4.2, 2.6, 1.4, 1.4, 1.4, 2.6, 1.4, 1.4, 1.4), lv)
  p <- ggplot() +
    geom_rect(data = bands, aes(xmin = xmin, xmax = xmax), ymin = 0.3, ymax = n + 2.3, fill = bands$fill) +
    geom_hline(yintercept = seq_len(n), colour = "grey55", linewidth = 0.15) +
    geom_vline(xintercept = c(0, 25, 50, 75, 100), linewidth = 0.5) +
    annotate("segment", x = 0, xend = 100, y = c(0.3, n + 2.3), yend = c(0.3, n + 2.3), linewidth = 0.5) +
    geom_text(data = bands, aes(x = (xmin + xmax) / 2, label = label), y = n + 1.35, fontface = "bold", size = 3, lineheight = 0.9) +
    geom_point(data = long, aes(value, taxon, colour = score, shape = score, size = score)) +
    scale_colour_manual(values = cols, name = "Conservation\nStatus") + scale_shape_manual(values = shapes, name = "Conservation\nStatus") +
    scale_size_manual(values = sizes, name = "Conservation\nStatus") +
    scale_x_continuous(limits = c(-0.5, 100.5), breaks = seq(0, 100, 25), expand = c(0, 0)) +
    scale_y_discrete(drop = FALSE, expand = expansion(add = c(0.7, 2.3))) + coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL) + theme_minimal(base_size = 9) +
    guides(colour = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(size = c(3.6, rep(2.4, 8))))) +
    theme(axis.text.y = element_text(face = "italic", colour = "black", size = 7.5), axis.text.x = element_text(colour = "black"),
          panel.grid = element_blank(), legend.position = "bottom", legend.title = element_text(face = "bold", size = 8),
          legend.text = element_text(size = 7), legend.key.spacing.x = unit(0, "cm"), legend.key.width = unit(0.3, "cm"),
          legend.box.margin = margin(0, 0, 0, -90), plot.margin = margin(6, 10, 4, 4))
  saveFig(p, "Figure3_gapAnalysisScores", 6.6, 9.4, f, paste0("Ex situ (circles), in situ (triangles) and combined (diamond) scores for ", n, " taxa"))
}

# ---- Figure 4 --------------------------------------------------------------------------------
if ("fig4" %in% parts) {
  fr <- "speciesrichness_1km.tif"; fp <- "pointsInProtectedAreasUpdate.csv"; fo <- "optimalProtectedAreas-sheet10.csv"
  # protected areas of the range countries (the layer behind the published tables), simplified once
  # for display and kept beside the figure folders
  wdpaSrc <- "data/geospatial_datasets/protectedLands/vect_Vitis_run08282025_1k.gpkg"
  cache <- "data/figures_cache/wdpa_display_laea.gpkg"
  if (!file.exists(cache)) {
    message("simplifying the protected-area layer for display (one-off, a few minutes)")
    dir.create(dirname(cache), showWarnings = FALSE)
    w <- st_read(wdpaSrc, query = paste0("SELECT WDPAID, geom FROM \"", st_layers(wdpaSrc)$name[1], "\""), quiet = TRUE) |>
      st_make_valid() |> st_crop(c(xmin = -170, xmax = -30, ymin = -15, ymax = 75)) |> st_transform(mapCRS)
    w <- w[as.numeric(st_area(w)) > 2.5e7, ]                       # under 25 km2 is not visible at this scale
    w <- st_simplify(w, dTolerance = 2000); w <- w[!st_is_empty(w), ]
    st_write(w, cache, quiet = TRUE)
  }
  w <- st_read(cache, quiet = TRUE)
  withPts <- read_csv(inFile(fp), show_col_types = FALSE, guess_max = 1e5) |> filter(any_present %in% TRUE) |> pull(WDPAID) |> unique()
  opt <- read_csv(inFile(fo), show_col_types = FALSE) |> distinct(WDPAID, NAME) |> mutate(number = row_number())
  classLv <- c("Prioritized protected areas with Vitis occurrences", "Protected areas with Vitis occurrences", "Protected areas without Vitis occurrences")
  w$class <- factor(ifelse(w$WDPAID %in% opt$WDPAID, classLv[1], ifelse(w$WDPAID %in% withPts, classLv[2], classLv[3])), levels = classLv)
  # the prioritized areas are drawn from the full-resolution layer so that small ones are not lost
  ids <- paste(format(opt$WDPAID, scientific = FALSE, trim = TRUE), collapse = ",")
  pri <- st_read(wdpaSrc, query = paste0("SELECT WDPAID, geom FROM \"", st_layers(wdpaSrc)$name[1], "\" WHERE WDPAID IN (", ids, ")"), quiet = TRUE) |>
    st_make_valid() |> st_transform(mapCRS) |> group_by(WDPAID) |> summarise(.groups = "drop") |> left_join(opt, by = "WDPAID")
  lab <- suppressWarnings(st_point_on_surface(pri)); xy <- st_coordinates(lab)
  lab <- tibble(number = pri$number, x = xy[, 1], y = xy[, 2])
  paPal <- setNames(c("#1a9641", "#e377b0", "#7a93ab"), classLv)
  # the protected-area classes use the colour scale (fill is taken by the richness classes); each
  # class is one layer with its fill fixed, and the legend keys are filled to match
  paLayer <- function(d, cl, lw = 0.05) geom_sf(data = d, aes(colour = factor(cl, classLv)), fill = paPal[[cl]], linewidth = lw, key_glyph = "rect")
  halo <- expand.grid(dx = c(-1, 0, 1), dy = c(-1, 0, 1)) |> filter(dx != 0 | dy != 0)
  p <- baseMap(readMap(fr)) +
    paLayer(w[w$class == classLv[3], ], classLv[3]) + paLayer(w[w$class == classLv[2], ], classLv[2]) + paLayer(pri, classLv[1], 0.5) +
    scale_colour_manual(values = paPal, drop = FALSE, limits = classLv, name = "Protected areas",
                        labels = c(expression("Prioritized protected areas with " * italic("Vitis") * " occurrences"),
                                   expression("Protected areas with " * italic("Vitis") * " occurrences"),
                                   expression("Protected areas without " * italic("Vitis") * " occurrences")),
                        guide = guide_legend(order = 2, keywidth = unit(0.45, "cm"), keyheight = unit(0.33, "cm"),
                                             override.aes = list(fill = unname(paPal), linewidth = 0))) +
    lapply(seq_len(nrow(halo)), function(i) geom_text(data = lab, aes(x + halo$dx[i] * 1.6e4, y + halo$dy[i] * 1.6e4, label = number), colour = "black", fontface = "bold", size = 3.4)) +
    geom_text(data = lab, aes(x, y, label = number), colour = "white", fontface = "bold", size = 3.4) +
    scaleBar(2.2e6, 0.55e6) + mapTheme(c(0.02, 0.47)) + theme(legend.text = element_text(hjust = 0))
  saveFig(p, "Figure4_protectedAreas", mapW, mapH, c(fr, fp, fo, wdpaSrc),
          paste0("Protected areas over predicted richness; ", nrow(opt), " prioritized areas numbered in the order of the optimal-areas sheet"))
  write_csv(opt, file.path(outDir, "Figure4_prioritizedAreaNumbers.csv"))
}

# ---- Figures S3 to S6 ------------------------------------------------------------------------
if ("supp" %in% parts) {
  gaps <- tribble(~name, ~file, ~what,
    "FigureS3_exsituGeographicGaps", "grsEX_map.tif",     "Geographic ex situ gap richness: predicted range more than 50 km from a germplasm accession",
    "FigureS4_exsituEcologicalGaps", "ersexRichness.tif", "Ecological ex situ gap richness: ecoregions of the range with no accession within 50 km",
    "FigureS5_insituGeographicGaps", "grsIn_map.tif",     "Geographic in situ gap richness: predicted range outside protected areas",
    "FigureS6_insituEcologicalGaps", "ersinRichness.tif", "Ecological in situ gap richness: ecoregions of the range with no protected area")
  for (i in seq_len(nrow(gaps))) {
    if (!file.exists(inFile(gaps$file[i]))) { message("skipped ", gaps$name[i]); next }
    p <- baseMap(readMap(gaps$file[i]), "Number of taxa") + scaleBar(-2.2e6, -1.75e6) + mapTheme()
    saveFig(p, gaps$name[i], mapW, mapH, gaps$file[i], gaps$what[i])
  }
}

idx <- bind_rows(index); idxFile <- file.path(outDir, "figureIndex.csv")
if (file.exists(idxFile)) idx <- bind_rows(idx, read_csv(idxFile, show_col_types = FALSE) |> select(-any_of("build")) |> filter(!figure %in% idx$figure))
write_csv(arrange(idx, figure) |> mutate(build = inDir), idxFile)
message("figures in ", outDir)

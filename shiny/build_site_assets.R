# build_site_assets.R
# ---------------------------------------------------------------------------
# Run ONCE in RStudio from output/shiny (and again whenever the data change).
# Produces everything the shinylive app needs:
#
#   app_shinylive/data_app.rds     slim timeseries data (bundled into the app)
#   app_shinylive/map_lookup.rds   cleaned lookup: filter combo -> PNG name
#   site_maps/*.png                pre-rendered maps (one shared colour scale)
#
# Why: in shinylive everything runs in the visitor's browser (WebAssembly).
# A ggplotly map with ~680k tiles would freeze the tab for minutes there.
# A PNG is loaded by the browser directly and costs R nothing.
# ---------------------------------------------------------------------------

library(dplyr)
library(ggplot2)
library(scales)

# >>> CHOOSE THE DATA VERSION THAT MATCHES THE ACCEPTED PAPER <<<
TS_FILE     <- "data_rev1_2000-2024.rds"   # timeseries (country x LU x intensity x crop x year)
LOOKUP_FILE <- "raster_lookup.rds"
RASTER_DIR  <- "croptype_df"

dir.create("app_shinylive", showWarnings = FALSE)
dir.create("site_maps",     showWarnings = FALSE)

# 1) Timeseries data ---------------------------------------------------------
ts <- readRDS(TS_FILE) |>
  mutate(
    across(c(crop_group, crop_type, LU_type, country, country_group), trimws),
    intensity  = ifelse(is.na(intensity), "Abandoned", intensity),
    crop_group = ifelse(is.na(crop_group), LU_type, crop_group),
    crop_type  = ifelse(is.na(crop_type),  LU_type, crop_type)
  ) |>
  select(country, country_group, year, LU_type, intensity,
         crop_group, crop_type, impact) |>
  mutate(across(c(country, country_group, LU_type, intensity,
                  crop_group, crop_type), as.factor),
         year = as.integer(year))

saveRDS(ts, "app_shinylive/data_app.rds", compress = "gzip")
message("data_app.rds: ", round(file.size("app_shinylive/data_app.rds") / 1e6, 1), " MB, ",
        nrow(ts), " rows")

# 2) Clean lookup ------------------------------------------------------------
# Fixes: (a) "vegetables,_melons_and_root/tuber_crops" in the file column does
# not match the real file name, (b) app sent "other_cereals" while the lookup
# says "other cereals", (c) trailing spaces ("oilpalm ").
clean_name <- function(x) {
  x <- gsub(",", "", x)
  sub("^(crop_group/change_group_.*)/(.*)$", "\\1_\\2", x)   # "root/tuber" -> "root_tuber"
}

lk <- readRDS(LOOKUP_FILE) |>
  mutate(across(everything(), trimws),
         file = ifelse(file.exists(file.path(RASTER_DIR, file)),
                       file, clean_name(file)),
         png  = paste0(tools::file_path_sans_ext(basename(file)), ".png"))

missing <- lk$file[!file.exists(file.path(RASTER_DIR, lk$file))]
if (length(missing)) warning("Raster files still missing:\n", paste(unique(missing), collapse = "\n"))

saveRDS(select(lk, landuse, crop_group, intensity, png), "app_shinylive/map_lookup.rds")

# 3) PNG maps with ONE shared colour scale -----------------------------------
coolwarm_hcl <- c("#002F70","#1A4F97","#336BB8","#4F87D0","#6AA1DE",
                  "#86B9E8","#A3CDED","#BDDDF0","#D4E8F2","#DCE6ED",
                  "lightgrey",
                  "#FCFDBFFF","#FDE992","#FEC98DFF","#FD9567FF","#FA815FFF",
                  "#F4685CFF","#E85362FF","#D6456CFF","#C03A76FF","#AB337CFF")
brks <- c(-1e-09, -1e-10, -1e-11, 0, 1e-11, 1e-10, 1e-09)

files   <- unique(lk$file[file.exists(file.path(RASTER_DIR, lk$file))])
rasters <- setNames(lapply(file.path(RASTER_DIR, files), readRDS), files)
lims    <- range(unlist(lapply(rasters, `[[`, "impact")), na.rm = TRUE)

for (f in files) {
  p <- ggplot(rasters[[f]], aes(x, y, fill = impact)) +
    geom_tile() +
    coord_equal() +
    scale_fill_gradientn(colors = coolwarm_hcl, na.value = "white",
                         trans = pseudo_log_trans(sigma = 1e-13),
                         breaks = brks, limits = lims,
                         name = expression(Delta * PSL["glo"])) +
    theme_void(base_size = 11) +
    theme(legend.position = "bottom",
          legend.key.width = unit(2.5, "cm"),
          plot.margin = margin(2, 2, 2, 2))
  out <- file.path("site_maps", paste0(tools::file_path_sans_ext(basename(f)), ".png"))
  ggsave(out, p, width = 10, height = 5.6, dpi = 110, bg = "white")
}
message(length(files), " PNGs written to site_maps/ (",
        round(sum(file.size(list.files("site_maps", full.names = TRUE))) / 1e6, 1), " MB)")

# 4) Small example charts for the static start page ---------------------------
dir.create("site_img", showWarnings = FALSE)
examples <- list(
  cocoa  = c(country = "Ivory Coast",                      group = "cocoa"),
  banana = c(country = "Democratic Republic of the Congo", group = "bananas"),
  palm   = c(country = "Indonesia",                        group = "oilpalm")
)
int_cols <- c(High = "#01665e", Medium = "#35978f", Low = "#80cdc1")

for (nm in names(examples)) {
  e <- examples[[nm]]
  d <- ts |>
    filter(country == e["country"], crop_group == e["group"]) |>
    group_by(year, intensity) |>
    summarise(impact = sum(impact), .groups = "drop") |>
    mutate(intensity = factor(intensity, levels = c("Low", "Medium", "High")))
  idx <- d |> group_by(year) |> summarise(impact = sum(impact))
  message(nm, ": change 2000->", max(idx$year), " = ",
          round((idx$impact[idx$year == max(idx$year)] / idx$impact[idx$year == 2000] - 1) * 100), " %")
  p <- ggplot(d, aes(year, impact / idx$impact[idx$year == 2000][1], fill = intensity)) +
    geom_col(width = 0.85) +
    geom_hline(yintercept = 1, linetype = 2, linewidth = 0.3) +
    scale_fill_manual(values = int_cols, name = NULL) +
    scale_y_continuous(labels = function(x) paste0(x, "x"), expand = expansion(c(0, 0.05))) +
    scale_x_continuous(breaks = c(2000, 2010, 2020)) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "top", panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank())
  ggsave(file.path("site_img", paste0(nm, ".png")), p, width = 4.2, height = 3, dpi = 150, bg = "white")
}

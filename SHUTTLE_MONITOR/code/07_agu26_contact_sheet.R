## 07_agu26_contact_sheet.R -- contact sheet of the eight AGU 2026 townhall figures
##
## Side project, NOT part of the paper pipeline. Tiles the existing PNGs in
## figures/agu26_townhall/ (made by 05_townhall_dario.R: G1-G4, and
## 06_townhall_G_ic.R: G1i, G1c, G3i, G3c) into one sheet. Nothing is
## re-rendered; the PNGs are read as images.
##
## Run from the repo root: Rscript SHUTTLE_MONITOR/code/07_agu26_contact_sheet.R

source("SHUTTLE_MONITOR/code/00_config.R")

DIR    <- file.path(SM_ROOT, "figures", "agu26_townhall")
SCRIPT <- "SHUTTLE_MONITOR/code/07_agu26_contact_sheet.R"
BASES <- c(G1 = "cand_G1_sites_added_by_hub", G2 = "cand_G2_siteyears_added_by_hub",
           G3 = "cand_G3_siteyears_by_hub_from_14apr", G4 = "cand_G4_sites_by_hub_from_14apr",
           G1i = "cand_G1i_sites_added_by_igbp", G1c = "cand_G1c_sites_added_by_country",
           G3i = "cand_G3i_siteyears_by_igbp_from_14apr", G3c = "cand_G3c_siteyears_by_country_from_14apr")
pngs <- file.path(DIR, paste0(BASES, ".png"))
stopifnot(all(file.exists(pngs)))
FIG_W <- 10; FIG_H <- 5.6; INK <- "#2B2B2B"

cs_path <- sm_assert_writable(file.path(DIR, "contact_sheet_agu26_townhall.png"))
grDevices::png(cs_path, width = 16, height = 19.6, units = "in", res = 120, bg = "white")
grid::grid.newpage()
grid::pushViewport(grid::viewport(layout = grid::grid.layout(4, 2)))
for (k in seq_along(BASES)) {
  img <- png::readPNG(pngs[k])
  grid::pushViewport(grid::viewport(layout.pos.row = (k - 1) %/% 2 + 1, layout.pos.col = (k - 1) %% 2 + 1))
  th_w <- 8 * 0.94; th_h <- th_w * FIG_H / FIG_W
  grid::grid.raster(img, x = 0.5, y = 0.46, width = grid::unit(th_w, "in"), height = grid::unit(th_h, "in"))
  grid::grid.rect(x = 0.5, y = 0.46, width = grid::unit(th_w, "in"), height = grid::unit(th_h, "in"),
                  gp = grid::gpar(col = "#BBBBBB", fill = NA, lwd = 0.8))
  grid::grid.text(paste0(names(BASES)[k], "  ", BASES[[k]]), x = 0.03, y = 0.955, hjust = 0,
                  gp = grid::gpar(fontsize = 16, fontface = "bold", col = INK))
  grid::popViewport()
}
invisible(grDevices::dev.off())
write_meta(cs_path, c(pngs, SCRIPT),
           notes = "Contact sheet of the eight AGU 2026 townhall figures (G1-G4, G1i, G1c, G3i, G3c), tiled from the existing PNGs; nothing re-rendered.")
cat("wrote", cs_path, "\n")

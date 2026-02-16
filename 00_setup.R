# =============================================================================
# 00_setup.R
# ASPIRElevel: Libraries, Paths, Helper Functions, Common Theme
# =============================================================================

library(readxl)
library(writexl)
library(tidyverse)
library(ggpubr)
library(car)
library(gtsummary)

# --- Paths ---

DATA_DIR = ".."
OUTPUT_DIR = "output"
FIGURES_DIR = "figures"
dir.create(OUTPUT_DIR, showWarnings = FALSE)
dir.create(FIGURES_DIR, showWarnings = FALSE)

# --- Helper Functions ---

save_table = function(df, filename) {
  write.csv(df, file.path(OUTPUT_DIR, filename), row.names = FALSE)
}

save_figure = function(plot, filename, width = 17.46, height = 16.06) {
  ggsave(
    filename = filename,
    plot = plot,
    path = FIGURES_DIR,
    width = width, height = height, units = "cm",
    device = "tiff", dpi = 600, compression = "lzw"
  )
}

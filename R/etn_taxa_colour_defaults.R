# Default class colours ####

default_class_colors <- c(
  "Chondrostei"    = "#8B521E",
  "Teleostei"      = "#9DC7C9",
  "Malacostraca"   = "#AA3626",
  "Elasmobranchii" = "#2A6C82",
  "Petromyzonti"   = "#868965",
  "Mammalia"       = "#7773A6",
  "other"          = "#B5B5B5"
)

# Default taxonomic overrides ####

default_etn_taxa_overrides <- tibble::tribble(
  ~scientific_name,             ~lookup_name,                ~family,       ~class,
  "Salmo t. trutta",            "Salmo trutta",              NA_character_, NA_character_,
  "Salmo salar/Salmo trutta",   "Salmo salar/Salmo trutta", "Salmonidae",  "Teleostei",
  "Castor fiber",               "Castor fiber",              "Castoridae",  "Mammalia",
  "Homo sapiens sapiens",       "Homo sapiens sapiens",      "Hominidae",   "Mammalia"
)
#
# etn_animals_taxa <- get_etn_animals_taxa(animals = animals)
# # checks
# etn_animals_taxa |> dplyr::filter(scientific_name %in% c("Liza ramada", "Chelon ramada")) |> dplyr::group_by(scientific_name) |> dplyr::count()
#
# p_main <- etn_plot_sunburst(animals = etn_animals_taxa, year_mode = "only", year = 2026, threshold = 75, level = "family", main_plot = T)
# p_main
#
# p_sub <- etn_plot_sunburst(animals = etn_animals_taxa, year_mode = "only", year = 2026, threshold = 75, level = "family", main_plot = F)
# p_sub

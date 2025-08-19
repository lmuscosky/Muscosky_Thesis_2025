library(dplyr)
library(fs)

#extract 50 random files for each site for manual verification
sites_species$site_name <- trimws(as.character(sites_species$site_name))
unique_categories <- unique(sites_species$site_name)
n_sample <- 50

#initialize an empty list to store results
sampled_list_garden <- list()

for (cat in unique_categories) {
  subset <- sites_species %>% filter(SPECIES.GROUP == cat)
  
  if (nrow(subset) == 0) next  #skip empty categories
  
  sampled <- if (nrow(subset) < n_sample) subset else slice_sample(subset, n = n_sample)
  
  sampled_list[[cat]] <- sampled  #store sampled df for each category
}

#combine all sampled rows into one data frame
sampled_all <- bind_rows(sampled_list, .id = "ID_category_group")

all_files <- dir_ls(path = ".", recurse = TRUE, regexp = "\\.wav$")
sampled_all$IN.FILE <- sapply(sampled_all$IN.FILE, function(f) {
  match <- all_files[basename(all_files) == basename(f)]
  if (length(match) > 0) match[1] else NA
})

destination_folder <- "Verification"
dir_create(destination_folder)

lapply(sampled_all$IN.FILE, function(f) {
  if (!is.na(f) && file_exists(f)) {
    #original target filename
    base <- path_file(f)
    target_path <- path(destination_folder, base)
    
    #if file already exists, add numeric suffix
    suffix <- 1
    while (file_exists(target_path)) {
      ext <- path_ext(base)
      stem <- path_ext_remove(base)
      new_name <- paste0(stem, "_copy", suffix, ".", ext)
      target_path <- path(destination_folder, new_name)
      suffix <- suffix + 1
    }
    
    file_copy(f, target_path)
  } else {
    message("Missing or unmatched file: ", f)
  }
})

#compare manual ID and auto ID results
manual_results<- read.csv("id.csv")
manual_results <- manual_results%>%rename(SPECIES.GROUP = MANUAL.ID)

sampled_all <- sampled_all%>%mutate(clean_name = tools::file_path_sans_ext(basename(IN.FILE)))
manual_results <- manual_results%>%mutate(clean_name = tools::file_path_sans_ext(basename(IN.FILE.)))
manual_results_clean <- manual_results%>%select(clean_name, SPECIES.GROUP)
sampled_all_clean <- sampled_all%>%select(clean_name, SPECIES.GROUP)

comparison <- manual_results_clean %>%
  inner_join(sampled_all_clean, by = "clean_name")

comparison <- comparison %>%
  mutate(match = SPECIES.GROUP.x == SPECIES.GROUP.y)
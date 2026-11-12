# Helper script for the studies of the appendix

library(MetaExtractR)

setwd("~/GitHub/data")

# Folders (only the first time)
dir.create("data/full_text_screening/JSON_files_appendix_snowballing")
dir.create("data/effect_sizes/IRFs_appendix_snowballing")

key <- "9N5Y9K52"

# Create
MetaExtractR::create_json_file(
  key = key,
  rid = "dr",
  codebook = "codebook.csv",
  folder_path = "data/full_text_screening/JSON_files_appendix_snowballing"
)


file <- paste0("data/full_text_screening/JSON_files_appendix_snowballing/", key, ".json")
file.edit(here::here(file))



library(countrycode)
# Countrycodes
countries <- c("United States")
countrycode::countrycode(
  sourcevar = countries,
  origin = "country.name",
  destination = "iso2c"
)


# Check
df <- MetaExtractR::parse_study_json(
  json_file = paste0(key, ".json"),
  json_path = "data/full_text_screening/JSON_files_appendix_snowballing",
  view_data = F)

View(df)


# create folder structure to save the IRF screenshots

setwd("~/GitHub/data/data/effect_sizes/IRFs_appendix_snowballing")
# Define the main folder name
mainFolder <- key

# Create the main folder
dir.create(mainFolder)

# Variant 1: the same outcome variables in all models
# Define the number of subfolders
numSubfolders <- 3

# Define the subfolder names
subsubfolders <- c("log_m_ip","lev_m_une_rate","log_m_cpi","rate")

# Create subfolders within the main folder
for (i in 1:numSubfolders) {
subfolder <- paste0("model_", i)
dir.create(file.path(mainFolder, subfolder))
# Create subsubfolders within each subfolder
for (subsubfolder in subsubfolders) {
  dir.create(file.path(mainFolder, subfolder, subsubfolder))
}
}

# Variant 2: different outcome variables by model
# Define the list of subfolder names
subfolderList <- list(
  "model_1" = c("log_m_ip", "lev_m_une_rate", "log_m_cpi","rate"),
  "model_2" = c("log_m_ip", "lev_m_une_rate", "log_m_cpi","rate"),
  "model_3" = c("log_m_ip", "lev_m_une_rate", "log_m_cpi","rate"),
  "model_4" = c("log_m_ip", "log_m_cpi","rate")
)


# Create subfolders within the main folder based on the list
for (model in names(subfolderList)) {
subfolder <- file.path(mainFolder, model)
dir.create(subfolder)

# Create subsubfolders within each subfolder
subsubfolders <- subfolderList[[model]]

for (subsubfolder in subsubfolders) {
  dir.create(file.path(subfolder, subsubfolder))
}
}


### Rename folders and pictures (only if needed)

setwd("~/GitHub/data/data/effect_sizes/IRFs_appendix_snowballing")

mainFolder <- key

numSubfolders <- 1
subsubfolders <- c("logdiff_q_cpi")
periodicity <- "_a_"

for (i in 1:numSubfolders) {
  subfolder <- paste0("model_", i)

  # Create subsubfolders within each subfolder
  for (subsubfolder in subsubfolders) {

    # Rename specific files within each subsubfolder
    oldFilePath <- file.path(mainFolder, subfolder, subsubfolder,
                             paste0(subfolder,"_",subsubfolder,".png"))
    newFilePath <- file.path(mainFolder, subfolder, subsubfolder,
                             paste0(subfolder,"_", gsub("logdiff_q", paste0("logdiff", periodicity), subsubfolder), ".png"))

    # Remove extra underscores in the file name
    newFilePath <- gsub("_+", "_", newFilePath)

    file.rename(oldFilePath, newFilePath)

    # Rename specific files within each subsubfolder
    oldFilePath <- file.path(mainFolder, subfolder, subsubfolder,
                             paste0(subfolder,"_",subsubfolder,".tar"))
    newFilePath <- file.path(mainFolder, subfolder, subsubfolder,
                             paste0(subfolder,"_", gsub("logdiff_q", paste0("logdiff", periodicity), subsubfolder), ".tar"))

    # Remove extra underscores in the file name
    newFilePath <- gsub("_+", "_", newFilePath)

    file.rename(oldFilePath, newFilePath)

    # Print the renamed file
    print(paste("Renamed file:", newFilePath))

    # Rename the subsubfolder itself
    oldSubsubfolderPath  <- file.path(mainFolder, subfolder, subsubfolder)
    newSubsubfolderPath <- file.path(mainFolder, subfolder,
                                     gsub("_+", "_", gsub("logdiff_q", paste0("logdiff", periodicity), subsubfolder)))
    file.rename(oldSubsubfolderPath, newSubsubfolderPath)

    # Print the renamed subsubfolder
    print(paste("Renamed subsubfolder:", newSubsubfolderPath))
  }
}


# Join (after the screenshots and WebPlotDigitizer)
setwd("~/GitHub/data")
json.irf.join <- MetaExtractR::final_join(json_path = "data/full_text_screening/JSON_files_appendix_snowballing", irf_path = "data/effect_sizes/IRFs_appendix_snowballing/", only_json = FALSE, investigate=key)

View(json.irf.join)

# ****************************************************************************** 
# Download the datasets from BEXIS
# ******************************************************************************
# Creator: Rémy Beugnon, Bedassa Cheneka, Stijn Van de Vondel
# Contact: remy.beugnon@cefe.cnrs.fr

#### 1. Setup environment #### 
# Cleaning environment
rm(list = ls())

# Load required libraries
library(jsonlite)
library(XML)
library(xml2)
library(curl)
library(tidyverse)

# Database dredentials
userpwd = getPass::getPass(msg = 'USER:PWD')

# Local data storage
setwd("")

# BEXIS credentials 
h <- new_handle()
handle_setopt(
  handle = h,
  httpauth = 1,
  userpwd = userpwd
)

#### 2. Identify the datasets ####
# Creating the tracking table (only the first time)
need.df.process = F
if(need.df.process == T){
  data.frame(bexis.max = 0, 
             downloaded = 0, 
             processed = 0) |>
    write.csv('processing-records.csv', row.names = F)
}

# Open tracking table
df.process = read.csv(file = 'processing-records.csv')

# Identify the datasets available (need one to be priorly identify on BEXIS system)
list.of.datasets <- fromJSON("https://database.soilbon.org/api/Metadata")
list.of.attachment <- fromJSON("https://database.soilbon.org/api/Attachment/")$Attachments

# Identify datasets with MBD datasets
listing.bexis = 
  map_df(.x = 1:nrow(list.of.datasets),
         .f = ~{
           resp = curl:: curl_fetch_memory(
             url = paste0("https://database.soilbon.org/api/Metadata/", list.of.datasets$DatasetId[.x]), 
             handle = h)
           
           L = resp$content |> 
             rawToChar() |> 
             read_xml() |> 
             xmlParse() |> 
             xmlToList()
           
           L.attachments = list.of.attachment[[.x]]
           
           tibble(
             dataset = list.of.datasets$DatasetId[.x],
             DOI <- purrr::pluck(
               L,
               "general",
               "generalType",
               "DOI",
               "stringEmptyShort",
               "text",
               .default = NA_character_
             ),
             project = L$general$generalType$projectTitle$projectTitleType$text,
             attachment.id = L.attachments$Id,
             attachment.name = L.attachments$Name)
         })

MDB.listing = 
  listing.bexis |>
  # Only select datasets related the Microcliamte DataBase
  filter(project %in% c("MDB")) |>
  # Ignore empty or half filled submission
  filter(!is.na(attachment.name)) |>
  filter(!is.na(attachment.id))

# Save the listing
write.csv(MDB.listing, 'listing-bexis.csv', row.names = F)

# Check last download
df.process$bexis.max = max(MDB.listing$dataset)
# Save the tacking system
write.csv(df.process, file = 'processing-records.csv', row.names = F)

#### 3. Download the datasets ####
# Download all the pdf reports
pdf.files = MDB.listing[grep('.pdf', MDB.listing$attachment.name),]
map(.x = (nrow(pdf.files[pdf.files$dataset<=df.process$downloaded,])+1):nrow(pdf.files),
    .f = ~{
      curl_download(url = paste0("https://database.soilbon.org/api/Attachment/", 
                                 pdf.files$dataset[.x], '/',
                                 pdf.files$attachment.id[.x]
      ),
      destfile = paste0('dataset-', pdf.files$dataset[.x], '_report.pdf'),
      handle = h)
    }
)

# Downloading all datasets from BEXIS
zip.files = MDB.listing[grep('.zip', MDB.listing$attachment.name),]
map(.x = (nrow(zip.files[zip.files$dataset<=df.process$downloaded,])+1):nrow(zip.files),
    .f = ~{
      curl_download(url = paste0("https://database.soilbon.org/api/Attachment/", 
                                 zip.files$dataset[.x], '/',
                                 zip.files$attachment.id[.x]
      ),
      destfile = paste0('dataset-', zip.files$dataset[.x], 
                        ifelse(grepl('BEXIS',zip.files$attachment.name[.x]),
                               '_BEXIS.zip',
                               '_data.zip') 
      ),
      handle = h)
    }
)

df.process$downloaded = max(zip.files$dataset)
write.csv(df.process, file = 'processing-records.csv', row.names = F)

#### END ####
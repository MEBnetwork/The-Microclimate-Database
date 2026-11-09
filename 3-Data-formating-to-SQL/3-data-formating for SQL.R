# ****************************************************************************** 
# Format the BEXIS-downloaded datasets to he SQL-database format
# ******************************************************************************
# Rémy Beugnon, Bedassa Cheneka, Stijn Van de Vondel
# Contact: remy.beugnon@cefe.cnrs.fr

#### 1. Setup environment #### 
# Load required libraries
library(tidyverse)
library(trustedtimestamping)
library(openssl)
library(lubridate)
library(lubridate)
# Encryption key


#### 2. Set up the local storage folder ####
# Data folder
data.path = ""
# BEXIS listing
listing.bexis = read.csv(paste0(data.path, 'listing-bexis.csv'))
list.files = list.files(data.path)
list.zip.files = list.files[grep('BEXIS.zip', list.files)]

#### 3. Formating function ####
formate.dataset.to.sql = 
  function(i,list.zip.files, listing.bexis, data.path){
    
    # Create decryption key
    passphrase <- charToRaw("ENCRYPETION KEY")
    key <- openssl::sha256(passphrase)
    
    # Dataset ID
    dataset.id <- list.zip.files[i] |>
      stringr::str_remove("dataset-") |>
      stringr::str_remove("_BEXIS.zip") |>
      as.numeric()
    
    # Dataset DOI
    dataset.doi <- listing.bexis$DOI[
      listing.bexis$dataset == dataset.id &
        grepl("BEXIS.zip", listing.bexis$attachment.name)
    ]
    
    # Read, decrypt, decompress and deserialize
    dataRDS <- paste0(
      data.path,
      list.zip.files[i]
    ) |>
      unzip() |>
      readr::read_rds() |>
      openssl::aes_cbc_decrypt(key = key) |>
      memDecompress(type = "gzip") |>
      unserialize()
    
    #### > 3.1. Prepare dataset for push ####
    #### >> People table ####
    people_data <- data.frame(
      ppl_firstname = dataRDS$DATA$PEOPLE$FIRSTNAME |> as.character(),
      ppl_middlename_initials = dataRDS$DATA$PEOPLE$MIDDLENAME_INITIALS|> as.character(),
      ppl_lastname = dataRDS$DATA$PEOPLE$LASTNAME |> as.character(),
      ppl_coauthor_name = dataRDS$DATA$PEOPLE$COAUTHOR_NAME |> as.character(),
      ppl_email = dataRDS$DATA$PEOPLE$EMAIL |> as.character(),
      ppl_second_email = dataRDS$DATA$PEOPLE$SECOND_EMAIL |> as.character(),
      ppl_orcid = dataRDS$DATA$PEOPLE$ORCID |> as.character(),
      ppl_bexis_id = dataset.id |> as.integer(),
      ppl_soiltemp_update = dataRDS$DATA$PEOPLE$SOILTEMP_UPDATE |> as.logical(),
      ppl_update = 'NO'|> as.character()
    )
    
    #### >> Locations table ####
    locations_data <- data.frame(
      loc_long = dataRDS$DATA$METADATA$LONGITUDE |>as.numeric(),
      loc_lat = dataRDS$DATA$METADATA$LATITUDE |>as.numeric(),
      loc_alt = dataRDS$DATA$METADATA$ELEVATION |>as.numeric(),
      loc_country = dataRDS$DATA$METADATA$COUNTRY_CODE |> as.character(),
      loc_update = 'NO' |> as.character()
    ) |> 
      distinct()
    
    #### >> Experiments table ####
    experiments_data <- data.frame(
      exp_name = dataRDS$DATA$METADATA$EXPERIMENT_NAME |> as.character(),
      exp_manip = dataRDS$DATA$METADATA$EXPERIMENTAL_MANIPULATION |> as.logical(),
      exp_insitu = dataRDS$DATA$METADATA$EXPERIMENT_INSITU |> as.logical(),
      exp_clim_manip = dataRDS$DATA$METADATA$EXPERIMENT_CLIMATE |> as.logical(),
      exp_citizen = dataRDS$DATA$METADATA$EXPERIMENT_CITIZENS |> as.logical(),
      exp_design = dataRDS$DATA$METADATA$EXPERIMENT_DESIGN |> as.character(),
      exp_doi = dataRDS$DATA$METADATA$EXPERIMENT_DOI |> as.character(),
      exp_bexis_id = dataset.id |> as.integer(),
      exp_comment = dataRDS$DATA$METADATA$EXPERIMENT_COMMENT |> as.character(),
      exp_update = 'NO' |> as.character()
    ) |> 
      distinct()
    
    #### >> Sites table ####
    sites_data <- data.frame(
      exp_id = dataRDS$DATA$METADATA$EXPERIMENT_NAME |> as.character(),
      loc_long = dataRDS$DATA$METADATA$LONGITUDE |>as.numeric(),
      loc_lat = dataRDS$DATA$METADATA$LATITUDE |>as.numeric(), 
      sif_id = 9999 |> as.integer(),
      site_owner_id    = if ("SITE_OWNER_ID" %in% names(dataRDS$DATA$METADATA)) {
        as.character(dataRDS$DATA$METADATA$SITE_OWNER_ID)
      } else {
        as.character(dataRDS$DATA$METADATA$SITE_ID)
      },
      site_spatial_res = dataRDS$DATA$METADATA$GPS_ACCURACY |> as.integer(),
      site_long = dataRDS$DATA$METADATA$LONGITUDE |> as.numeric(),
      site_lat = dataRDS$DATA$METADATA$LATITUDE |> as.numeric(),
      site_alt = dataRDS$DATA$METADATA$ELEVATION |> as.numeric(),
      site_habitat = dataRDS$DATA$METADATA$HABITAT_TYPE |> as.integer(),
      site_subhabitat = dataRDS$DATA$METADATA$HABITAT_SUB_TYPE |> as.integer(),
      site_bexis_id = dataset.id |> as.integer(),
      site_comment = dataRDS$DATA$METADATA$SITE_COMMENTS |> as.character(),
      site_update = 'NO' |> as.character()
    ) |>
      distinct()
    
    #### >> Loggers table ####
    loggers_data <- data.frame(
      lgf_id = 9999 |> as.integer(), 
      log_owner_id = dataRDS$DATA$METADATA$LOGGER_CODE |> as.character(),
      log_serial_number = dataRDS$DATA$METADATA$LOGGER_SERIAL_NUMBER |> as.character(),
      log_brand = dataRDS$DATA$METADATA$LOGGER_BRAND |> as.character(),
      log_type = dataRDS$DATA$METADATA$LOGGER_TYPE |> as.character(),
      log_age = dataRDS$DATA$METADATA$LOGGER_AGE |> as.character(),
      log_bexis_id = dataset.id |> as.integer(),
      log_comment = dataRDS$DATA$METADATA$LOGGER_COMMENT |> as.character(),
      log_update = 'NO' |> as.character()
    ) |> 
      distinct()
    
    #### >> Meta_ts table ####
    meta_ts_sensor_height_range <- dataRDS$DATA$METADATA$SENSOR_LENGTH
    meta_ts_sensor_height_range <- gsub("[^0-9.]", "", meta_ts_sensor_height_range)  # Remove non-numeric characters
    meta_ts_sensor_height_range[meta_ts_sensor_height_range == ""] <- NA            # Replace empty strings with NA
    meta_ts_sensor_height_range <- as.numeric(meta_ts_sensor_height_range)     
    meta_ts_data <- data.frame(
      site_id = as.character(dataRDS$DATA$METADATA$SITE_ID),
      log_id = dataRDS$DATA$METADATA$LOGGER_CODE,
      mtf_id = 9999 |> as.integer(),
      mts_owner_id = dataRDS$DATA$METADATA$RAW_DATA_IDENTIFIER |> as.character(),
      mts_sensor_code  = dataRDS$DATA$METADATA$SENSOR_CODE |> as.character(),
      mts_sensor_shielding = dataRDS$DATA$METADATA$SENSOR_SHIELDING |> as.logical(),
      mts_homemade_shield = dataRDS$DATA$METADATA$SENSOR_SHIELDING_TYPE |> as.logical(),
      mts_clim_variable = dataRDS$DATA$METADATA$MICROCLIMATE_MEASUREMENT |> as.character(),
      mts_clim_unit = dataRDS$DATA$METADATA$UNIT |> as.character(),
      mts_clim_accuracy = dataRDS$DATA$METADATA$SENSOR_ACCURACY |> as.character(),
      mts_clim_temporal_res = dataRDS$DATA$METADATA$TEMPORAL_RESOLUTION |> as.character(),
      mts_sensor_height = dataRDS$DATA$METADATA$SENSOR_HEIGHT |> as.numeric(),
      mts_sensor_height_range =   meta_ts_sensor_height_range |> as.numeric(),
      mts_timezone_utc_offset = dataRDS$DATA$METADATA$TIME_DIFFERENCE |>as.numeric(),
      mts_date_start <- dataRDS$DATA$METADATA %>%
        mutate(mts_date_start = make_date(START_DATE_YEAR, START_DATE_MONTH, START_DATE_DAY))%>%
        dplyr:: select(mts_date_start),
      mts_date_stop<- dataRDS$DATA$METADATA %>%
        mutate(mts_date_stop = make_date(END_DATE_YEAR, END_DATE_MONTH, END_DATE_DAY))%>%
        dplyr::select(mts_date_stop),
      mts_licence = dataRDS$DATA$METADATA$LICENCE |> as.character(),
      mts_doi = dataset.doi |> as.character(),
      mts_bexis_id = dataset.id |> as.integer(),
      mts_ts_comment = dataRDS$DATA$METADATA$SENSOR_COMMENTS |> as.character(),
      mts_update = 'NO' |> as.character()
    )
    
    #### >> Clim_ts table ####
    cts_timestamp <- dataRDS$DATA$TIMESERIES %>%
      mutate(
        # Build datetime string as "YYYY-MM-DD HH:MM:SS"
        datetime_str = paste(YEAR, MONTH, DAY, TIME),
        
        # Convert to POSIXct
        cts_timestamp = as.POSIXct(datetime_str, format = "%Y %m %d %H:%M:%S", tz = "UTC")
      ) %>%
      pull(cts_timestamp)
    
    # Build data frame
    clim_ts_data <- data.frame(
      ctf_id = rep(9999L, length(cts_timestamp)),
      cts_timestamp = cts_timestamp,
      cts_value = as.numeric(dataRDS$DATA$TIMESERIES$CTS_VALUES),
      cts_sensor_id = as.character(dataRDS$DATA$TIMESERIES$RAW_DATA_IDENTIFIER),
      cts_update = rep("NO", length(cts_timestamp)),
      cts_bexis_id = dataset.id |> as.integer(),
      stringsAsFactors = FALSE
    )
    
    head(clim_ts_data)
    
    get_column <- function(df, column_name, default = NA) {
      
      if (column_name %in% names(df)) {
        return(df[[column_name]])
      }
      
      rep(default, nrow(df))
    }
    
    #### >> Metadata vegetation survey ####
    
    veg_meta <- dataRDS$DATA$VEGETATION.METADATA
    
    if (!is.null(veg_meta) &&
        is.data.frame(veg_meta) &&
        nrow(veg_meta) > 0) {
      
      meta_vega_surveys_data <- data.frame(
        
        site_id = get_column(
          veg_meta,
          "SITE_ID"
        ),
        
        mvs_date = as.Date(
          get_column(veg_meta, "DATE")
        ),
        
        mvs_plot_size = as.numeric(
          get_column(veg_meta, "PLOT_SIZE")
        ),
        
        mvs_method_short = as.character(
          get_column(veg_meta, "SURVEY_METHOD_SHORT")
        ),
        
        mvs_method_long = as.character(
          get_column(veg_meta, "SURVEY_METHOD_LONG")
        ),
        
        mvs_tax_ref = as.character(
          get_column(
            veg_meta,
            "TAXONOMIC REFERENCE"
          )
        ),
        
        mvs_multilayer_vegetation = as.logical(
          get_column(
            veg_meta,
            "MULTILAYER VEGETATION"
          )
        ),
        
        mvs_other = as.character(
          get_column(
            veg_meta,
            "OTHER"
          )
        ),
        
        mvs_unit = as.character(
          get_column(
            veg_meta,
            "OTHER UNIT"
          )
        ),
        
        mvs_doi = as.character(
          get_column(veg_meta, "DOI")
        ),
        
        mvs_licence = as.character(
          get_column(veg_meta, "LICENCE")
        ),
        
        mvs_bexis_id = rep(
          as.integer(dataset.id),
          nrow(veg_meta)
        ),
        
        mvs_comment = as.character(
          get_column(veg_meta, "COMMENT")
        ),
        
        mvs_update = rep(
          "NO",
          nrow(veg_meta)
        ),
        
        stringsAsFactors = FALSE
      )
      
    } else {
      
      meta_vega_surveys_data <- NA
      
    }
    
    #### >> vegetation survey traits table ####
    get_column <- function(df, column_name) {
      
      if (column_name %in% names(df)) {
        df[[column_name]]
      } else {
        rep(NA, nrow(df))
      }
    }
    make_trait <- function(
    veg,
    trait_name,
    value_column,
    unit = NA_character_,
    unit_column = NULL,
    dataset.id
    ) {
      
      n <- nrow(veg)
      
      # Trait values
      value <- suppressWarnings(
        as.numeric(get_column(veg, value_column))
      )
      
      # Trait units
      if (!is.null(unit_column)) {
        
        trait_unit <- as.character(
          get_column(veg, unit_column)
        )
        
      } else {
        
        trait_unit <- rep(unit, n)
      }
      
      data.frame(
        vsf_id = rep(as.integer(9999), n),
        mvs_id = as.integer(
          get_column(veg, "SURVEY_ID")
        ),
        vst_trait = rep(trait_name, n),
        vst_trait_unit = trait_unit,
        vst_trait_value = value,
        vst_trait_bexis_id = rep(
          as.integer(dataset.id),
          n
        ),
        vst_update = rep("NO", n),
        stringsAsFactors = FALSE
      )
    }
    
    veg <- dataRDS$DATA$VEGETATION.METADATA
    
    if (!is.null(veg) &&
        is.data.frame(veg) &&
        nrow(veg) > 0) {
      
      veg_surveys_traits_data <- dplyr::bind_rows(
        
        make_trait(
          veg,
          trait_name = "TOTAL BIOMASS",
          value_column = "TOTAL BIOMASS",
          unit_column = "TOTAL BIOMASS UNIT",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "TOTAL PLANT COVER",
          value_column = "TOTAL PLANT COVER",
          unit_column = "COVER UNIT",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "COVER E3: TREE LAYER",
          value_column = "COVER E3: TREE LAYER",
          unit_column = "COVER UNIT",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "COVER E2: SHRUB LAYER",
          value_column = "COVER E2: SHRUB LAYER",
          unit_column = "COVER UNIT",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "COVER E1: HERB LAYER",
          value_column = "COVER E1: HERB LAYER",
          unit_column = "COVER UNIT",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "COVER E0: MOSS LAYER",
          value_column = "COVER E0: MOSS LAYER",
          unit_column = "COVER UNIT",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "COVER ROCK",
          value_column = "COVER ROCK",
          unit_column = "COVER UNIT",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "COVER BARESOIL",
          value_column = "COVER BARESOIL",
          unit_column = "COVER UNIT",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "LAI",
          value_column = "LAI",
          unit_column = "LAI UNIT",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "SPECIES RICHNESS",
          value_column = "SPECIES RICHNESS",
          unit = "# of species",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "HEIGHT E3: TREE LAYER",
          value_column = "HEIGHT E3: TREE LAYER",
          unit = "m",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "HEIGHT E2: SHRUB LAYER",
          value_column = "HEIGHT E2: SHRUB LAYER",
          unit = "m",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "HEIGHT E1: HERB LAYER",
          value_column = "HEIGHT E1: HERB LAYER",
          unit = "m",
          dataset.id = dataset.id
        ),
        
        make_trait(
          veg,
          trait_name = "SOIL BULK DENSITY",
          value_column = "SOIL BULK DENSITY",
          unit_column = "SOIL BULK DENSITY UNIT",
          dataset.id = dataset.id
        )
        
      ) %>%
        dplyr::filter(!is.na(vst_trait_value))
      
    } else {
      
      veg_surveys_traits_data <- NA
    }
    
    #### >> Species table ####
    if (!is.null(dataRDS$DATA$VEGETATION.DATA) &&
        is.data.frame(dataRDS$DATA$VEGETATION.DATA) &&
        nrow(dataRDS$DATA$VEGETATION.DATA) > 0) {
      species_data <- data.frame(
        spc_name = dataRDS$DATA$VEGETATION.DATA$SPECIES_NAME |> as.character(),
        spc_bexis_id = dataset.id |> as.integer(),
        spc_comment = dataRDS$DATA$VEGETATION.DATA$COMMENTS |> as.character(),
        spc_update = "NO" |> as.character()
      )
    }else{
      species_data = NA
    }
    
    # SAFE HANDLERS (minimal additions)
    safe_num <- function(x) {
      if (is.null(x) || length(x) == 0) return(NA_real_)
      as.numeric(x)
    }
    
    safe_char <- function(x) {
      if (is.null(x) || length(x) == 0) return(NA_character_)
      as.character(x)
    }
    
    safe_int <- function(x) {
      if (is.null(x) || length(x) == 0) return(NA_integer_)
      as.integer(x)
    }
    
    #### >> Species trait table ####
    spt_trait <- dataRDS$DATA$SPECIES.DETAILS$SPECIES_TRAIT |> as.character()
    spt_trait_unit <- dataRDS$DATA$SPECIES.DETAILS$SPECIES_TRAIT_UNIT |> as.character()
    
    spt_trait_value <- gsub("[^0-9.]", "", dataRDS$DATA$SPECIES.DETAILS$SPECIES_TRAIT_VALUE)
    spt_trait_value[spt_trait_value == ""] <- NA
    spt_trait_value <- as.numeric(spt_trait_value)
    
    spt_trait_bexis_id <- dataset.id |> as.integer()
    
    # handle NULL / length 0 safely
    if (is.null(spt_trait) || length(spt_trait) == 0) spt_trait <- NA_character_
    if (is.null(spt_trait_unit) || length(spt_trait_unit) == 0) spt_trait_unit <- NA_character_
    if (is.null(spt_trait_value) || length(spt_trait_value) == 0) spt_trait_value <- NA_real_
    if (is.null(spt_trait_bexis_id) || length(spt_trait_bexis_id) == 0) spt_trait_bexis_id <- NA_integer_
    
    # pad to same length
    max_length <- max(
      length(spt_trait),
      length(spt_trait_unit),
      length(spt_trait_value),
      length(spt_trait_bexis_id)
    )
    
    spt_trait <- c(spt_trait, rep(NA, max_length - length(spt_trait)))
    spt_trait_unit <- c(spt_trait_unit, rep(NA, max_length - length(spt_trait_unit)))
    spt_trait_value <- c(spt_trait_value, rep(NA_real_, max_length - length(spt_trait_value)))
    spt_trait_bexis_id <- c(spt_trait_bexis_id, rep(NA_integer_, max_length - length(spt_trait_bexis_id)))
    
    #### >>> MAIN TRAITS TABLE ####
    if (!is.null(dataRDS$DATA$SPECIES.DETAILS) &&
        nrow(dataRDS$DATA$SPECIES.DETAILS) > 0) {
      
      species_traits_data <- data.frame(
        spt_trait = spt_trait |> as.character(),
        spt_trait_unit = spt_trait_unit |> as.character(),
        spt_trait_value = spt_trait_value |> as.numeric(),
        spt_trait_bexis_id = spt_trait_bexis_id |> as.integer(),
        spt_update = rep("NO", max_length) |> as.character(),
        stringsAsFactors = FALSE
      ) |>
        
        #### >>>> PRESENCE ####
      rbind(
        data.frame(
          spt_trait = "PRESENCE" |> as.character(),
          spt_trait_unit = "T/F" |> as.character(),
          spt_trait_value = safe_num(dataRDS$DATA$VEGETATION.DATA$PRESENCE),
          spt_trait_bexis_id = safe_int(dataset.id),
          spt_update = "NO" |> as.character()
        )
      ) |>
        
        #### >>>> BIOMASS ####
      rbind(
        data.frame(
          spt_trait = "BIOMASS" |> as.character(),
          spt_trait_unit = safe_char(dataRDS$DATA$VEGETATION.DATA$BIOMASS_UNIT),
          spt_trait_value = safe_num(dataRDS$DATA$VEGETATION.DATA$BIOMASS),
          spt_trait_bexis_id = safe_int(dataset.id),
          spt_update = "NO" |> as.character()
        )
      ) |>
        
        #### >>>> COVER ####
      rbind(
        data.frame(
          spt_trait = "COVER" |> as.character(),
          spt_trait_unit = safe_char(dataRDS$DATA$VEGETATION.DATA$COVER_UNIT),
          spt_trait_value = safe_num(dataRDS$DATA$VEGETATION.DATA$COVER),
          spt_trait_bexis_id = safe_int(dataset.id),
          spt_update = "NO" |> as.character()
        )
      ) |>
        
        #### >>>> LAI ####
      rbind(
        data.frame(
          spt_trait = "LAI" |> as.character(),
          spt_trait_unit = "%" |> as.character(),
          spt_trait_value = safe_num(dataRDS$DATA$VEGETATION.DATA$LAI),
          spt_trait_bexis_id = safe_int(dataset.id),
          spt_update = "NO" |> as.character()
        )
      ) |>
        
        #### >>>> DENSITY ####
      rbind(
        data.frame(
          spt_trait = "DENSITY" |> as.character(),
          spt_trait_unit = safe_char(dataRDS$DATA$VEGETATION.DATA$DENSITY_UNIT),
          spt_trait_value = safe_num(dataRDS$DATA$VEGETATION.DATA$DENSITY),
          spt_trait_bexis_id = safe_int(dataset.id),
          spt_update = "NO" |> as.character()
        )
      ) |>
        
        # final cleanup
        dplyr::filter(!is.na(spt_trait_value))
      
    } else {
      species_traits_data <- NA
    }
    
    #### >> meta_ts_people table ####
    
    meta_ts_people_data <- data.frame(
      mts_id = dataRDS$DATA$PEOPLE$META_ID,
      mtp_status = dataRDS$DATA$PEOPLE$STATUS_TIMESERIES |> str_to_upper() |> as.character(),
      mtp_bexis_id = dataset.id |> as.integer(),
      mtp_update = 'NO' |> as.character()
    ) |> 
      mutate(mts_id = str_remove_all(mts_id, pattern = ' ')) |> 
      mutate(start = str_split(mts_id,"-")[[1]][1]) |> 
      mutate(stop = str_split(mts_id,"-")[[1]][2]) |>
      rowwise() |> 
      mutate(mts_id = list(start:stop)) |> 
      unnest(cols = c(mts_id)) |>
      dplyr::select(
        mts_id,
        mtp_status,
        mtp_bexis_id,
        mtp_update)
    
    #### >> meta_vege_people table ####
    
    if (!is.null(dataRDS$DATA$PEOPLE) &&
        !is.null(dataRDS$DATA$VEGETATION.METADATA) &&
        nrow(dataRDS$DATA$PEOPLE) > 0 &&
        nrow(dataRDS$DATA$VEGETATION.METADATA) > 0) {
      survey_people_data <- data.frame(
        mvs_id = dataRDS$DATA$PEOPLE$SURVEY_ID,
        spl_status = dataRDS$DATA$PEOPLE$STATUS_SPECIES_DATA |> str_to_upper() |> as.character(),
        spl_bexis_id = dataset.id |> as.integer(),
        spl_update = 'NO' |> as.character()
      ) |> 
        mutate(mvs_id = str_remove_all(mvs_id, pattern = ' ')) |> 
        mutate(start = str_split(mvs_id,"-")[[1]][1]) |> 
        mutate(stop = str_split(mvs_id,"-")[[1]][2]) |>
        rowwise() |> 
        mutate(mvs_id = list(start:stop)) |> 
        unnest(cols = c(mvs_id)) |>
        dplyr:: select(
          spl_status,
          spl_bexis_id,
          spl_update)
    }else{
      survey_people_data = NA
    }
    
    #### > 3.2. Main dataset ready ####
    DATASETS <- list(
      people = people_data,
      location = locations_data,
      experiments = experiments_data,
      sites = sites_data,
      loggers = loggers_data,
      meta_ts = meta_ts_data,
      clim_ts = clim_ts_data,
      
      meta_vega = if (exists("meta_vega_surveys_data")) meta_vega_surveys_data else NULL,
      veg_surveys_traits_data = if (exists("veg_surveys_traits_data")) veg_surveys_traits_data else NULL,
      species_data = if (exists("species_data")) species_data else NULL,
      species_traits_data = if (exists("species_traits_data")) species_traits_data else NULL,
      meta_st = if (exists("meta_ts_people_data")) meta_ts_people_data else NULL,
      survey_people = if (exists("survey_people_data")) survey_people_data else NULL
    )
    return(DATASETS)
  }

#### 4. Load a dataset ####
# To open a dataset: 
DATASETS = formate.dataset.to.sql(i=1, list.zip.files, listing.bexis, data.path)

#### END ####
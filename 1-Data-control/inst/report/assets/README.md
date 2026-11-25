# Reference tables

The app reads the tables in this folder when it cleans and checks a submission. This file states the source and content of each table.

## country_elevation.csv

The lowest and highest point of each country, in metres, with the name of each place. validate_elevation() in validate_elevation.R uses it to flag an ELEVATION that is impossible in the declared country.

Source: Wikipedia, "List of elevation extremes by country", the revision of 23 October 2026 (https://en.wikipedia.org/w/index.php?title=List_of_elevation_extremes_by_country&oldid=1381548721). The numbers and names are copied verbatim, including decimals and accents. If more than one place for a point is given, all of them are retained, separated by " / ". Israel is the one exception: the table uses only Mount Meron, the first of the two highest points the list gives. Some rows in that revision cite their own reference, e.g., the statistical yearbook of Poland.

The list counts islands that belong to a country. The highest point of the Netherlands is therefore Mount Scenery on Saba (870 m), and that of Spain is the Teide on Tenerife.

## timezone_abbrev_offsets.csv

Time zone abbreviations with their offset from UTC (in hours). clean_values.R uses it when a submitter writes a TIMEZONE with the offset in brackets, e.g., "EST (UTC-5)": the brackets are only removed if the abbreviation and the offset are in agreement.

Source: Wikipedia, "List of time zone abbreviations", the revision of 1 September 2026 (https://en.wikipedia.org/w/index.php?title=List_of_time_zone_abbreviations&oldid=1372573323). Every abbreviation and offset in the table is on that list. Some abbreviations have more than one meaning there, e.g., CST. The notes column then says which meaning the table uses. The notes are our own text, and are not read by the code.

## iucn_habitat_subtypes.csv

The habitat types and sub-types a submitter can choose from, with their respective labels. validate_habitat() in validate_habitat.R uses it to check that a given HABITAT_SUB_TYPE belongs to the declared HABITAT_TYPE.

Source: the IUCN Red List Habitats Classification Scheme, Version 3.1 (https://www.iucnredlist.org/resources/habitat-classification-scheme, read on 8 November 2026). The rows were taken from the "APP Habitat types" sheet of the SoilTemp 2.0 data submission template, which follows this scheme down to the second level. Two rows come from the template and are not on the IUCN page: 3.9 "Shrubland - Heathlands" and 14.7 "Roadsides". The label of 4.1 also comes from the template, which gives it as "Grassland – Tundra (alpine/Arctic)" where IUCN has "Grassland – Tundra".

## column_descriptions.csv

Our own definitions of the SENSOR_HEIGHT and SENSOR_LENGTH columns. column_descriptions.R reads this table, but the app does not show these texts yet: only a test uses them, to check that our definitions and the template stay in step. The template_text column quotes the instruction row of the Metadata sheet of the SoilTemp 2.0 data submission template word for word. The description column is our own wording. More meaning is added to SENSOR_LENGTH, i.e., the length is the span over which the sensor measures, not the length of the visible housing, and it stays empty for a sensor that measures at a single point.

## sensor_length_lookup.csv

The SENSOR_LENGTH to expect for a known device and measurement. validate_sensor_length() in validate_sensor_length.R uses it to flag a length that is missing, out of range, or given for a sensor that measures at a single point.

Sources:
- Our own measurement of a physical TMS-4: 16.4 cm from the middle temperature sensor (T2) to the tip, and 11.5 cm for the green section of the probe. The range of 11 to 17 cm covers both lengths, with some room for rounding.
- The figure of the logger in Wild, J., et al. (2019), Climate at ecologically relevant scales: A new temperature and soil moisture logger for long-term microclimate measurement, Agricultural and Forest Meteorology 268, 40-47 (https://doi.org/10.1016/j.agrformet.2018.12.018). It shows where the soil moisture sensor measures and where the three temperature sensors sit.
- The two TMS-NB rows are the same as the TMS-4 rows, because the TMS-NB has the same probe dimensions, as confirmed by the package authors.

## logger_type_canon.csv

A rule of our own, not data from a source. A LOGGER_TYPE of TMS5 or higher is read as TMS4, because TOMST makes no TMS5 or higher: its numbered TMS loggers stop at the TMS-4, and TMS1 to TMS3 are older generations. A higher number is almost always Excel counting up a "TMS4" cell when it is dragged down a column. canonicalise_logger_type() in clean_values.R applies the rule.

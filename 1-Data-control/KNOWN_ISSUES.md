# Known issues in mebr 0.9.103

These are the main issues we know of in mebr version 0.9.103 (the app version that is part of the paper's submission). Each of these issues can let wrong or unchecked data reach the database without being stopped by a Critical finding, or can cause silent data loss.

The app gives each finding a level. Critical findings block a file's submission. Major and Minor findings are intended as advice, and a file with only those still passes. Under most items, "What you can do" says how to avoid the problem when you prepare a file.

## Measurements, dates and times

**Rows without a sensor name can be assigned to an incorrect logger, and are not always checked.**
Some of the app's checks only inspect rows that have a sensor name. Rows without one are filled with the first sensor name on the sheet, but only after the checks have run. This is a problem when files give the Raw_data_identifier only on the first row of a time series sheet and leave the other rows blank. When one sheet holds several loggers, most measurements of the other loggers are assigned the first logger's identifier. Some files also contain the text NA in empty sensor-name cells. Depending on a sheet's length, a file may pass with rows not checked, or get a FAIL with a message that does not clearly report on the missing sensor names.
What you can do: fill the sensor name on every row before uploading (copy it down in Excel).

**YEAR, MONTH and DAY values can result in an incorrect date.**
Whenever YEAR/MONTH/DAY cells are formatted as dates in Excel (e.g., '2' is shown as '1900-01-02'), the app will convert them back into numbers. However, months/days can then move by 1, or the year back by 1. All dates in the file may shift as a result, even when a file receives the 'Pass' verdict. The report says the dates were recovered, but not that they moved. Decimal values (e.g., MONTH '3.7') are cut to whole numbers (e.g., MONTH '3') without a finding that reports on this.
What you can do: format YEAR, MONTH and DAY as plain whole numbers (Format Cells, Number) before uploading.

**End-of-day timestamps are moved to the beginning of the same day (or not read at all).**
By convention, a timestamp of 24:00 on 5 June means midnight at the end of 5 June (00:00 on 6 June). The app changes these timestamps to 00:00 but keeps the original date, so the measurement is labelled 24 hours too early, which happens without a finding. The dotted form '24.00.00' is not read at all, and those measurements lose their time. The app stops a file when such unreadable times affect more than 1% of all readings or 5% of one sensor's readings. Below this threshold, the measurements are packaged without a time and the file is not blocked. When the sensor name is filled only on the first row (see the first item), the finding is only Minor and the file can pass well above that limit.
What you can do: write these readings as 00:00 of the next day before uploading.

**Columns with number values that aren't measurements are packaged as sensor series.**
When the package is built, every column on a time series sheet other than the sensor name, the date parts and the time is treated as a series of measurements. If the sheet contains other values, such as a row counter or a battery voltage, these go into the archive as separate sensor series. The checks give them either a Major finding or none at all, so they don't block a submission. When there is such a 'non-measurement' column on the sheet, the actual measurements are also packaged under a changed name that no longer matches the sensor name in the Metadata.
What you can do: keep only the sensor name, the date parts, the time and the measurements on a time series sheet, and give the time difference in Metadata (the Time_difference column).

**Most microclimate measurements have no value-range check, and some of the temperature checks are incomplete.**
Only temperature and relative humidity values are checked against reasonable limits, while snow depth, precipitation, pressure, wind, radiation, soil water potential and oxygen are not. For example, this causes the app to 'allow' negative precipitation. Soil moisture is only checked for a wrong measurement unit, so negative values, or values just above 100%, pass without a finding. In the temperature checks, a soil or surface sensor that is 'stuck' (the same value over and over) from the start, or for less than about a month, is not reported. A jump of 30 °C or less between two consecutive readings is not caught either, whatever the time between them. There is also no check for slow drift (readings that move away from the true value over weeks or months, for example as a sensor ages).
What you can do: look at the plots in the PDF report for flat measurement stretches and values that cannot be right, and evaluate whether the measurements look correct and realistic.

**Columns with decimal-comma values (e.g. 12,3) that contain at least one non-number are not checked.**
If a value column uses decimal commas ("22,6") and also holds one entry that is not a number (such as "err"), the checks skip the entire column. On a long sheet, where one column contains measurements of all sensors, this causes every sensor on the sheet to be skipped. Once the package is built, the commas are still correctly turned into decimal points, while the non-number silently becomes an empty cell. That column therefore goes into the archive without any range or spike check.
What you can do: remove entries that are not numbers from value columns, or use decimal points.

**Measurements without a usable time are packaged without timestamps, while two different values on such a day are not reported as a conflict.**
Sometimes a sensor has several readings on a single day whose order is unclear (due to faulty timestamps, e.g., always 00:00, blank, or unreadable dates). When such measurements are no more than 1% of the dataset and 5% of each sensor, the app reports this as a Major finding and packages the rows without a timestamp. Two different values on such a day, e.g., 5 °C and 25 °C, count toward that same finding, so the file can pass with two contradictory values for one sensor on one day. Rows with a broken date (a month of 13, for example) get only a Major finding when they make up at most one row in ten of the time series, and they are then processed with the date left empty, although the finding says they will be dropped.
What you can do: give every reading a full date and time, and treat a TS_TIME_NOT_DISTINCT or TS_DATE_USABILITY finding as something to fix before you send the file.

**Swapped Month and Day columns can be processed unnoticed, and the implemented date and time auto-fixes are non-exhaustive.**
When every Month and Day value is 12 or less, Month and Day columns the wrong way round are not flagged, and the file passes with dates that may be incorrect. When some Month value is above 12, those dates cannot be read and the file fails, as is the case for a 12-hour clock without AM/PM and hours that lost their first digit. The app does not yet offer a repair for these, so the submitter has to fix the file and upload again.
What you can do: check that Month and Day are in the right columns before uploading.

**One sensor name used for several sensors is repaired automatically, but the repair is not always safe.**
The app tries to make the names unique by adding the sensor code, where each sensor lines up with one Metadata row. When the time series sheets have different column layouts, the app does not test whether this repair works, and the rows can end up packaged without a measurement type, and thus without value checks. Two series under one name (for example one logger read out twice) get no question of their own on the Review tab.
What you can do: give each sensor its own Raw_data_identifier.

**Temperature checks assume degrees Celsius.**
The app does not look at the size of the values to see whether the unit is wrong, and it does not auto-convert temperature values. Fahrenheit values (declared as Celsius) that happen to fall in the Celsius range may therefore pass. A sensor correctly declared in Fahrenheit or kelvin is still checked against the Celsius limits, so a kelvin series gets an out-of-range finding on every row.
What you can do: give temperatures in °C.

**The check that compares Metadata dates with the readings is weak.**
A single check compares the start and end dates in Metadata with the first and last reading dates on the first time series sheet, and gives at most a Major finding. The check is triggered only when a Metadata date lies more than 90 days outside the measured period, not when readings lie outside the Metadata period, and other time series sheets are not looked at. A series that is shifted by a month, or readings years before the declared start, can therefore pass without a finding.
What you can do: compare the first and last reading of each sensor with its Metadata dates.

## Sites, sensors and other Metadata

**Sensor heights can be processed wrongly.**
The app asks for the unit of the sensor heights, because some submitters give heights in mm or m even though the template asks for cm. The answer converts the whole column. If a submitter answers "metres" for heights that are really centimetres, every height is multiplied by 100. Only results between 5 and 10 m then raise a question; results above 10 m get only a Minor finding, and results below 5 m get none. When no sensor height was declared, the app asks the submitter for one number, which is written to all missing sensor heights, as the app currently does not support sensor- or group-specific heights.
A sensor recorded as TEMPERATURE may be above or below ground, so a soil thermometer recorded above ground is processed without issue. A height of exactly 0 is accepted regardless of sensor type. When the app offers to switch the sign on a humidity sensor (i.e., from below ground to above ground), it cannot tell whether a soil-moisture probe was recorded as humidity by mistake, and such a probe would then end up above ground.
What you can do: check the converted heights in the "Sensor height unit" summary (use Undo if they look wrong), enter heights in the Metadata sheet rather than through the app's question, and make sure every sensor recorded as humidity really is one.

**Readings of a sensor without a measurement type are packaged without value checks.**
If a Metadata row has a blank measurement type (the MICROCLIMATE_MEASUREMENT column), that sensor's readings are packaged without one. None of the value checks then run on these measurements, so impossible values pass without any finding to notify the submitter. More generally, most required columns are only reported when they are empty on every row (a few, such as the unit, the licence and the sensor height, are checked row by row). Blank cells in the coordinates, the start and end dates, the site name, the country code or a person's last name or e-mail are not flagged, and the file passes.
What you can do: fill the measurement type, the coordinates, the start and end dates and the People names, e-mails and roles on every row.

**Coordinates on another sheet replace the Metadata coordinates in the location checks.**
If a sheet other than Metadata also has columns named exactly Latitude and Longitude (e.g., plot coordinates on the vegetation sheet), the location checks are run on that sheet only. The Metadata coordinates, which are the ones used in the submission package, are then not checked for impossible values, for the country, or for sites far from the others. The location checks also need the exact template headers. With "LATITUDE" they are skipped and the coordinates are packaged unchecked, and with "Country code" there is no country check.
What you can do: keep coordinates only on the Metadata sheet, and use the template headers exactly as written.

**When a file uses multiple coordinate systems, only the first one is used (and applied to all other rows).**
The template requires an EPSG code (coordinate reference system) per row. Currently, only the first declared valid EPSG is used for location checks. If the first rows are in metres and later rows in degrees, the rows in degrees are interpreted as metres and likely land in locations that do not make sense. When they are no more than one in five of the Metadata rows, they get at most a Minor finding that a site lies far from the others; above that, a Major country finding. In both cases the file can pass. When it is the other way round, the whole file gets a Critical finding, with the suggested fix of changing the EPSG code (which would, in turn, break rows that were entered correctly). The app also does not offer the auto-fix for coordinates in metres that lost their decimal mark when the first Metadata row has a blank country code or a country name instead of a code.
What you can do: use one coordinate system per file, fix the rows listed under the out-of-range finding rather than the EPSG code, and fill the country code on every Metadata row.

**A site can be located outside its declared country, or in the sea, without it being reported.**
The country check only reports something when fewer than 80% of all Metadata rows, or of the rows declared for one country, lie inside it. This means one site in five can lie in another country or in the sea without a country finding, and the PDF report can still say the coordinates passed all location checks. Sites within about 5 km of their declared country's coast or border are not flagged at all, because the country outlines we use are simplified and can be a few kilometres off. Sites with a country code we have no outline for (such as UK instead of GB), or with a blank code, are skipped, although the reports still say the country check passed when the other sites are compared.
What you can do: look at the map in the PDF for single misplaced sites, and use two-letter ISO country codes (GB for the United Kingdom) on every row.

## How your file is read

**Real rows on small sheets are removed as "comment rows" without notification.**
Before any check takes place, the app removes rows it takes for notes, such as help text left on a sheet. On a sheet of 5 to 200 rows, a row is removed when it has few filled cells (5 or fewer, or a quarter of a typical row if that is more) and one value of 40 or more characters (meant to catch long notes or help text). On sheets with relatively few columns (People, Vegetation data, Species details) that can be a real row with a long comment, a species name with its author, or a long email address. In the current collection this removed 90 real rows in 6 files, including two whole Vegetation data sheets. On sheets with more than 200 rows the reverse happens, and note/comment rows are not removed. They are either checked as data, which can give Critical or Major findings, or processed to become part of the submission package.
What you can do: keep values on the People and vegetation sheets under 40 characters, and remove note rows before uploading.

**Template help texts and example rows left in a sheet sometimes end up removing real data or add fake ones.**
If the first row of data still contains template help text (e.g., "Comments when necessary"), or three of its short ones (such as "m" in three unit columns), the whole row is removed silently. On Metadata this may remove an actual sensor, and the submitter then gets a confusing Critical finding that its time series has no Metadata row. The template's example rows (such as Plot3 or Achillea millefolium) are only removed when every cell is unchanged, and if a cell or two was overwritten, the row is packaged as a real plot, species or sensor.
What you can do: remove all template help texts from your data rows, and delete the example rows completely instead of overwriting them.

**A sensor-name column with another header is processed unchecked, or its sheet is left out.**
The checks only treat a sheet as a time series when it has a column named Raw_data_identifier. When the submission package is built, however, the app also accepts a column headed Logger, Sensor, Device or Station if its values match the Metadata sensor names. A second time series sheet with such a header is reported as left out with a Major finding, but it is still packaged without any value checks. A sheet without a sensor-name column is omitted, and when it holds more readings of a logger that also appears on another sheet, the file passes with those readings missing from the archive. A header written "Raw data identifier" with spaces leads to a rejection that does not clearly say what the cause is. An extra column such as "Note on raw data identifier" placed before the real one is taken as the sensor-name column, and the file fails with Critical findings as the notes are interpreted as actual sensor names.
What you can do: head the sensor-name column Raw_data_identifier, written exactly so, on every time series sheet, fill it on every row, and avoid extra columns whose names contain a template column name.

**In case of a 'broken line' in csv/txt, the file read is stopped and the remainder of the file lost.**
For .csv, .txt and .tsv uploads, a line with a different number of fields than the header (for example a comma inside an unquoted comment, or a blank line in the middle) ends the reading. That line and every following row are dropped without a finding, and the file can pass. For files that use semicolons, tabs or the | sign between columns, the app guesses from the first 50 lines whether commas are decimal marks, so "1,234" meant as 1234 can be read as 1.234 without a warning. In tabular parquet files, rows with an empty SheetName column are also lost, and the app does not report them.
What you can do: in csv and txt files, put quotes around text that contains the separator, remove blank lines, and use decimal points without thousands separators. In parquet files, fill SheetName on every row.

## Limits of the service

**Resubmissions and data already in the database are not yet detected.**
We check each submission on its own, without comparing it with the data in the database. The same dataset sent twice, possibly reformatted, or an extra year that overlaps data already in the database, therefore counts as 'new'. There is also no route in the app for corrections to a published dataset, or for vegetation data sent later.
What you can do: tell the MDB team when you send data that was sent before, in whole or in part, or a correction to a published dataset.

**A file can pass while nothing is packaged, or while the package is incomplete.**
We know of two problems that make the app fail while it builds the package, after the submitted file has received a Pass: a time series sheet with a second time column written as text (e.g., "Time UTC" next to the local time), and a second time series sheet whose sensor-name header has extra text, such as "Raw_data_identifier (logger)". In such cases no submission archive is built, and no message says that this step failed. When the encryption or zip step fails (because of a full disk, for example), the app still says "Your submission package is ready".
What you can do: use one time column per time series sheet and the plain header Raw_data_identifier. A download without a file ending in -BEXIS.zip, or a PDF with the red "could not be built" banner, is not ready to send. In that case, contact the MDB team.

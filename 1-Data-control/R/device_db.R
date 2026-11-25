# =============================================================================
# device_db.R
#
# Logger-device recognition.
#
# The LOGGER_BRAND and LOGGER_TYPE fields of a submission are free text and
# messy: real product names sit next to serial numbers, self-assigned ids and
# short descriptions (e.g., "TMS12", "B123C4", "Custom made/Maxim integrated
# DS18B24", "Data logger"). This module recognises the device family behind such
# a string by matching manufacturer patterns, not exact names. It returns what
# we know about that family. That is a normalised model, whether the string
# names a real product, the placement sign class (soil sensors sit below ground,
# air instruments above it), a lenient height envelope where we have one, and a
# short note for the question card.
#
# Design:
#   * The authority is the manufacturers' product lines, not the submitted strings. Submitted strings inform the recognition patterns and the observed envelopes, but are never taken as proof that a device exists.
#   * There is no tight geometry and no height is filled in. Even a TMS-4 varies (bodies differ, heights are measured by hand), so the only envelope is a lenient one. It exists only for the one family we have calibrated against submitted heights (TMS). Every other family gets a sign class and a request to confirm the height instead of a guessed range.
#   * The per-measurement sign check in validate_microclimate (.MEASUREMENT_HEIGHT_DOMAIN) is the main sign signal. The device sign class is returned as secondary context, but no check or card reads it yet: the card shows only the family's note. It would mainly help when the measurement itself is ambiguous (e.g., TEMPERATURE on a buried soil probe).
#   * A safe miss (falling back to "confirm the value") is preferred over a risky match: a string wrongly claimed by a family is as bad as one not recognised.
#
# The family table and its patterns were checked against the manufacturers'
# specifications and many real logger strings. This settled the exact tokens. It
# also separated devices that had been attributed to the wrong manufacturer
# (HygroVUE is Campbell, not Vaisala; HydraProbe is Stevens and Drill&Drop is
# Sentek, not METER; RC-4 and RC-5 are Elitech, not Lascar). It confirmed that
# generic bare sensors (Pt100, thermocouples, thermistors) are deliberately left
# unrecognised.
#
# This module only recognises devices: it raises no flag and blocks nothing. It
# is the shared base that the question cards read, so it must stay free of side
# effects.
# =============================================================================


# =============================================================================
# CONFIGURATION - the family table
# =============================================================================

# The one lenient height envelope (cm) we have, for TMS loggers. Most submitted
# TMS heights are between -30 and +15 cm. Of the heights we have seen, those
# outside -100 to +100 cm were all genuine errors, such as unit slips to 150 or
# 200 cm and gross values like 2980 cm. It is kept wide on purpose, because deep
# installs and hand-measured spacing are real. recognise_device() returns it,
# but no check reads it yet.
.TMS_ENVELOPE <- c(-100, 100)

# No envelope. Used for every family we have not calibrated: an unusual height
# is confirmed with the submitter instead of being judged against a guessed
# range for the family.
.NO_ENVELOPE <- c(NA_real_, NA_real_)

# Families are tested in order, and the first pattern that matches wins. Two
# ordering rules matter:
#   * TOMST Thermologger comes before TMS: a "TOMST Thermologger" string contains the TOMST token, and the Thermologger is a separate product, so it must be claimed before the broad TMS/TOMST pattern can.
#   * Campbell comes last: its bare-number tokens (107, 105) are the only tokens in the table that can belong to more than one manufacturer, so every more specific family (including an Onset UA-105 pendant or a Maxim ...-107 serial) gets to claim a string before Campbell's bare numbers can.
# Patterns run with perl = TRUE against the normalised upper-case brand+type
# string (see .device_key).
#
# sign: "below" is soil-buried, "above" is air-mounted, and "any" is mixed or
# left to the measurement-first check. envelope: only TMS is calibrated.
.DEVICE_FAMILIES <- list(
  list(
    key = "THERMOLOGGER", label = "TOMST Thermologger",
    pattern = "\\bTHERMOLOGGER\\b",
    sign = "above", envelope = .NO_ENVELOPE,
    note = paste("This looks like a TOMST Thermologger, an air-temperature",
                 "logger usually hung above ground. It is a separate product",
                 "from the TMS soil loggers.")
  ),
  list(
    key = "TMS", label = "TOMST TMS",
    pattern = "\\bTMS\\b|\\bTMS-?[0-9]|TOMST",
    sign = "any", envelope = .TMS_ENVELOPE,
    note = paste("This looks like a TOMST TMS logger. TMS units are usually",
                 "installed close to or in the ground, so their sensor heights",
                 "sit within roughly a metre of the surface.")
  ),
  list(
    key = "VAISALA", label = "Vaisala",
    pattern = "VAISALA|\\bHMP-?[0-9]|\\bPTU(200|30[0-9])|\\bQMT[0-9]|\\bWXT[0-9]",
    sign = "above", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Vaisala air probe (temperature / humidity),",
                 "usually mounted above ground.")
  ),
  list(
    key = "GEOPRECISION", label = "GeoPrecision",
    pattern = "GEOPRECISION|\\bM-?LOG ?[0-9]|\\bMLOG[0-9]",
    sign = "below", envelope = .NO_ENVELOPE,
    note = paste("This looks like a GeoPrecision M-Log soil logger, usually",
                 "installed below ground.")
  ),
  list(
    key = "METER", label = "METER / Decagon",
    pattern = paste0("METER GROUP|DECAGON|\\b5TM\\b|\\b5TE\\b|TEROS|\\bEC-?5\\b|",
                     "\\bEC-?10\\b|\\bEM5[0-3]\\b|\\b10HS\\b|\\bGS1\\b|\\bZL6\\b|",
                     "\\bMPS-?6|\\bVP4\\b|\\bRT-?1\\b"),
    sign = "any", envelope = .NO_ENVELOPE,
    note = paste("This looks like a METER / Decagon device. Their soil probes",
                 "(5TM, TEROS, EC-5) sit below ground; the EM50 / ZL6 loggers",
                 "can be anywhere.")
  ),
  list(
    key = "LASCAR", label = "Lascar EasyLog",
    pattern = "LASCAR|\\bEL-?USB|EASYLOG",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like a Lascar EasyLog USB logger."
  ),
  list(
    key = "GEMINI", label = "Gemini Tinytag",
    pattern = "TINYTAG|GEMINI|\\bTGP-?[0-9]|\\bTG-?3[0-9]|\\bTK-?00",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like a Gemini Tinytag logger."
  ),
  list(
    key = "HOBO", label = "Onset HOBO",
    pattern = paste0("HOBO|ONSET|\\bU23\\b|\\bU12\\b|\\bUA[ -]?00|\\bH21\\b|",
                     "\\bH0?8\\b|\\bMX[0-9]{4}[A-Z]?\\b|TIDBIT|TIDBID|PENDANT|",
                     "UTBI|\\bUTB1\\b|S-TMB|S-THB|S-SM"),
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like an Onset HOBO logger."
  ),
  list(
    key = "IBUTTON", label = "Maxim iButton",
    pattern = paste0("\\bDS19[0-9][0-9]|\\bDS18B[0-9]|\\bDS2422\\b|\\b192[0-35]L\\b|",
                     "IBUTTON|1-?WIRE|MAXIM|THERMOCHRON"),
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like a Maxim iButton temperature logger."
  ),

  # ---- Extended families (verified real manufacturers; recognition only, no
  # calibrated envelope). Their tokens are distinctive and, among the logger
  # strings we have seen, do not overlap with the core set or with each other.
  # ----
  list(
    key = "DAVIS", label = "Davis Instruments",
    pattern = "VANTAGE|DAVIS INSTRUMENT|PRO2 ISS",
    sign = "above", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Davis Instruments Vantage weather station,",
                 "usually mounted above ground on a mast.")
  ),
  list(
    key = "DELTAT", label = "Delta-T Devices",
    pattern = "DELTA-?T|\\bML-?2X?\\b|\\bML3\\b|\\bSM300\\b|\\bSMEC300\\b|\\bGP1\\b",
    sign = "any", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Delta-T Devices instrument. Their ThetaProbe",
                 "and SM soil probes sit below ground; the GP loggers can be",
                 "anywhere.")
  ),
  list(
    key = "ELITECH", label = "Elitech",
    pattern = "ELITECH|\\bRC-?4H?C?\\b|\\bRC-?5[0-9]?H?\\b",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like an Elitech RC-series USB logger."
  ),
  list(
    key = "EMS", label = "EMS Brno",
    pattern = "EMS ?BRNO|\\bEMS-? ?33|MICROLOG",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like an EMS Brno logger (EMS33 / MicroLog)."
  ),
  list(
    key = "TESTO", label = "Testo",
    pattern = "TESTO|\\b174-?[TH]\\b|\\b175-? ?[TH]",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like a Testo logger."
  ),
  list(
    key = "SIGNATROL", label = "Signatrol",
    pattern = "SIGNATROL|\\bSL5[0-9][A-Z]{1,2}\\b|\\bSL6[0-9][A-Z]{1,2}\\b",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like a Signatrol button logger."
  ),
  list(
    key = "SKYE", label = "Skye Instruments",
    pattern = "SKYE|\\bSP1110\\b|\\bSKS1110\\b|\\bSK[PSU][0-9]",
    sign = "above", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Skye Instruments radiation sensor, which",
                 "faces the sky above ground.")
  ),
  list(
    key = "IMKO", label = "IMKO TRIME",
    pattern = "IMKO|TRIME",
    sign = "below", envelope = .NO_ENVELOPE,
    note = paste("This looks like an IMKO TRIME soil-moisture probe, installed",
                 "below ground.")
  ),
  list(
    key = "STEVENS", label = "Stevens HydraProbe",
    pattern = "HYDRAPROBE|HYDRA PROBE|\\bSTEVENS\\b",
    sign = "below", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Stevens HydraProbe soil sensor, installed",
                 "below ground.")
  ),
  list(
    key = "SENTEK", label = "Sentek",
    pattern = "DRILL ?& ?DROP|DRILL AND DROP|\\bSENTEK\\b",
    sign = "below", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Sentek Drill and Drop soil profile probe,",
                 "installed below ground.")
  ),
  list(
    key = "DATATAKER", label = "dataTaker",
    pattern = "DATATAKER|\\bDT-? ?8[0-5][A-Z]?\\b",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like a dataTaker logger."
  ),
  list(
    key = "UNIT", label = "UNI-T",
    pattern = "\\bUNI-?T\\b|\\bUT330[A-Z]*\\b",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like a UNI-T data logger."
  ),
  list(
    key = "TRUEBNER", label = "Truebner",
    pattern = "TRUEBNER|TRUPRN|\\bSMT100\\b",
    sign = "below", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Truebner SMT soil sensor, installed below",
                 "ground.")
  ),
  list(
    key = "ACCLIMA", label = "Acclima",
    pattern = "ACCLIMA|\\bTDT\\b|\\bTDR-?3[0-9][0-9]\\b",
    sign = "below", envelope = .NO_ENVELOPE,
    note = paste("This looks like an Acclima soil-moisture probe, installed",
                 "below ground.")
  ),
  list(
    key = "SOLINST", label = "Solinst",
    pattern = "SOLINST|LEVELOGGER|BAROLOGGER",
    sign = "any", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Solinst Levelogger water-level and",
                 "temperature logger.")
  ),
  list(
    key = "GEOTEST", label = "GEOTEST UTL",
    pattern = "GEOTEST|\\bUTL-?[123]\\b",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like a GEOTEST UTL temperature logger."
  ),
  list(
    key = "ELECTRICBLUE", label = "ElectricBlue EnvLogger",
    pattern = "ELECTRICBLUE|ENVLOGGER",
    sign = "any", envelope = .NO_ENVELOPE,
    note = "This looks like an ElectricBlue EnvLogger."
  ),
  list(
    key = "ROTRONIC", label = "Rotronic HygroClip",
    pattern = "ROTRONIC|HYGROCLIP|\\bHC2-?S",
    sign = "above", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Rotronic HygroClip air temperature and",
                 "humidity probe, usually mounted above ground.")
  ),

  # ---- Campbell goes last: its bare 107 / 105 tokens are the only ones that
  # can belong to more than one manufacturer, so every more specific family gets
  # to claim a string first (see the ordering note above .DEVICE_FAMILIES). ----
  list(
    key = "CAMPBELL", label = "Campbell Scientific",
    pattern = paste0("CAMPBEL|\\bCR[0-9]|\\b107\\b|\\bT-?107\\b|\\b105[ET]?\\b|",
                     "\\bT-?105\\b|\\bCS ?6[0-9][0-9]\\b|\\bCS ?2[0-9][0-9]\\b|",
                     "\\bCS ?451\\b|\\bCS ?515\\b|CSAT|\\bTCAV\\b|\\bNR01\\b|",
                     "\\bIR-?100\\b|HYGROVUE"),
    sign = "any", envelope = .NO_ENVELOPE,
    note = paste("This looks like a Campbell Scientific device. Their 107 / 105",
                 "temperature probes are often buried; the CR-series are loggers",
                 "that can be anywhere.")
  )
)

# Strings that describe a home-made or unspecified device instead of naming a
# product. When such a string also matches a family, it is still assigned to
# that family, for context, but with is_real = FALSE so the card can ask the
# submitter to record the real model. The TMS family is the exception: its
# is_real comes from .device_tms_model(), so a "Custom TMS" string stays is_real
# = TRUE.
.DEVICE_NOT_REAL_RE <- "CUSTOM|AD ?HOC|SELF ?MADE|HOME ?MADE|\\bUNKNOWN\\b"

# A bare Maxim 1-Wire sensor chip (DS18B20 and siblings) is a sensing element
# soldered into a home-made logger, not a finished iButton product, so it is
# assigned to the IBUTTON family for context but marked is_real = FALSE.
.IBUTTON_BARE_CHIP_RE <- "DS18B[0-9]"


# =============================================================================
# HELPERS
# =============================================================================

# Normalises brand + type into one upper-case key for pattern matching. Any
# non-ASCII character (submissions carry garbled characters, known as mojibake)
# and anything else that is not a letter, a digit or one of the model-token
# characters (the hyphen, slash, ampersand and full stop) becomes a space.
# Whitespace is then collapsed and the text is upper-cased. The underscore is
# deliberately not kept: submitters use it as a separator (e.g.,
# "Logger_H21-USB", "Integrated_DS18B20"), and because perl treats "_" as a word
# character, a kept underscore would defeat the \b anchors in the patterns.
.device_key <- function(brand = NA_character_, type = NA_character_) {
  parts <- c(as.character(brand), as.character(type))
  parts <- parts[!is.na(parts) & nzchar(trimws(parts))]
  if (!length(parts)) return("")
  s <- paste(parts, collapse = " ")
  s <- tryCatch({ Encoding(s) <- "UTF-8"; iconv(s, "UTF-8", "ASCII", sub = " ") },
                error = function(e) s)
  s <- toupper(s)
  s <- gsub("[^A-Z0-9 /&.-]", " ", s)
  trimws(gsub("[[:space:]]+", " ", s))
}

# The "unrecognised" profile, for a device we cannot place. The fallback is to
# ask the submitter to confirm the value and unit, not to invent a range.
.device_unknown <- function() {
  list(family = NA_character_, family_label = NA_character_,
       model = NA_character_, sign_class = NA_character_,
       envelope = .NO_ENVELOPE, is_real = NA, recognised = FALSE,
       note = paste("This logger is not in our device list yet. Please confirm",
                    "the sensor height is correct and recorded in centimetres."))
}

# Normalises a TMS string to a model. TOMST's TMS product line is TMS-1, TMS-2,
# TMS-3, TMS-4, TMS-4-Extreme and TMS-NB. The Thermologger is a separate product
# with its own family, claimed before TMS. The Dendrometer is also separate but
# has no family of its own, so a TOMST string with no TMS number (e.g., "TOMST
# Dendrometer") reaches this function and becomes TMS-4 with is_real = TRUE.
# "TMS5" to "TMS32" are not real products. They are serial numbers or
# self-assigned ids placed in LOGGER_TYPE, so they are normalised to TMS-4 for
# the sensor-length check and marked is_real = FALSE, so that the card can ask
# for the true model.
#
# TMS-2 is kept as its own model on purpose. If it were folded onto TMS-4
# (marked is_real = FALSE), validate_sensor_length would judge a TMS-2 row
# against the TMS-4 range and say so by name. It does so because it looks up its
# probe range by model. As its own model, TMS-2 is skipped there, like TMS-1 and
# TMS-3, because their geometry is unconfirmed. TMS-2 is also already treated as
# a real legacy generation in clean_values.R (the LOGGER_TYPE canonicaliser) and
# in logger_type_canon.csv.
.device_tms_model <- function(s) {
  if (grepl("EXTREME", s)) return(list(model = "TMS-4-Extreme", real = TRUE))
  # Physically distinct TMS-4 variants are kept as their own models, so nothing
  # that is keyed on the model can assert TMS-4 hardware facts about them. The
  # Large / Long variant moves the top sensor ("+xx cm" in TOMST's own listing).
  # The Buriable puts the third temperature sensor on a separate logger unit. So
  # neither has the TMS-4's sensor spacing. Their moisture probe is very likely
  # the same buried part, but that is unconfirmed, and a plausible guess is not
  # worth the risk of a wrong statement about published data.
  if (grepl("\\bBURIABLE\\b|\\bBURYABLE\\b", s)) {
    return(list(model = "TMS-4-Buriable", real = TRUE))
  }
  if (grepl("\\bLONG\\b|\\bLARGE\\b", s)) {
    return(list(model = "TMS-4-Long", real = TRUE))
  }
  if (grepl("\\bTMS-?NB\\b", s)) return(list(model = "TMS-NB", real = TRUE))
  m <- regmatches(s, regexpr("TMS-?([0-9]+)", s, perl = TRUE))
  if (length(m) && nzchar(m)) {
    n <- suppressWarnings(as.integer(sub(".*TMS-?", "", m)))
    if (!is.na(n)) {
      if (n %in% c(1L, 2L, 3L, 4L)) {
        return(list(model = paste0("TMS-", n), real = TRUE))
      }
      # 5..32 and anything higher: not a real product -> TMS-4.
      return(list(model = "TMS-4", real = FALSE))
    }
  }
  # A bare "TMS" or "Standard TMS unit" is a real TMS with the model
  # unspecified, so it is treated as the current TMS-4. "Buriable TMS" is
  # matched above instead, because it is a physically different arrangement.
  list(model = "TMS-4", real = TRUE)
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Recognise the logger device behind a LOGGER_BRAND / LOGGER_TYPE pair.
#'
#' Pattern-matches manufacturer families (not exact names) and returns what we
#' know about the family. Recognition only: emits no flag, gates nothing.
#'
#' @param brand LOGGER_BRAND value (character scalar; NA / "" allowed).
#' @param type  LOGGER_TYPE value (character scalar; NA / "" allowed).
#' @return list(family, family_label, model, sign_class, envelope, is_real,
#'   recognised, note). family / model / sign_class are NA and recognised FALSE
#'   when nothing matches; envelope is c(NA, NA) unless the family is calibrated
#'   (currently TMS only).
#' @noRd
recognise_device <- function(brand = NA_character_, type = NA_character_) {
  s <- .device_key(brand, type)
  if (!nzchar(s)) return(.device_unknown())

  fam <- NULL
  for (f in .DEVICE_FAMILIES) {
    if (grepl(f$pattern, s, perl = TRUE)) { fam <- f; break }
  }
  if (is.null(fam)) return(.device_unknown())

  if (identical(fam$key, "TMS")) {
    tm <- .device_tms_model(s)
    model <- tm$model
    is_real <- tm$real
  } else {
    # Display model = the raw type token if given, else the family label.
    model <- if (!is.na(type) && nzchar(trimws(type))) trimws(as.character(type))
             else fam$label
    is_real <- !grepl(.DEVICE_NOT_REAL_RE, s, perl = TRUE)
    if (is_real && identical(fam$key, "IBUTTON") &&
        grepl(.IBUTTON_BARE_CHIP_RE, s, perl = TRUE)) {
      is_real <- FALSE
    }
  }

  list(family = fam$key, family_label = fam$label, model = model,
       sign_class = fam$sign, envelope = fam$envelope, is_real = is_real,
       recognised = TRUE, note = fam$note)
}

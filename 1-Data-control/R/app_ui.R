# =============================================================================
# app_ui.R
#
# app_ui(): the Shiny UI for the submission app, a bslib page with a sidebar.
#   - The sidebar holds the input controls: the file upload, the "Check" button
#     and the "Keep my screen on" switch, plus the panels that show what the
#     app understood of the file, including the role it gave each sheet.
#   - The main area shows the results: the verdict banner, which has the verdict
#     and the number of findings per severity, the progress stepper, and a card
#     of tabs. The tabs are Findings, Review, Locations, Visual overview,
#     Timeseries findings, Data tables, and "Your file" when it is enabled.
# The page is not fillable, so it scrolls normally. It is one flat UI, without
# Shiny modules.
# =============================================================================

#' @noRd
app_ui <- function(max_upload_mb = 100, contact = NULL, show_run_log = FALSE) {
  # The address used by every contact line below. mdb_run_app() has already
  # checked the address the caller passed in. Anything else falls back to the
  # address in effect.
  if (!.mdb_contact_ok(contact)) contact <- .mdb_contact()
  # The upload limit in bytes, for the page's script (0 = none known): the browser
  # keeps a file over it from being sent at all (see the 'change.mebrGuard' handler).
  max_bytes_js <- if (length(max_upload_mb) == 1L && is.numeric(max_upload_mb) &&
                      is.finite(max_upload_mb) && max_upload_mb > 0)
    sprintf("%.0f", max_upload_mb * 1024^2) else "0"
  # The MEB brand (the colour palette and the Montserrat and Libre Baskerville
  # fonts) is taken from _brand.yml when bslib can read it, which needs bslib >=
  # 0.9 and the brand.yml package. Otherwise the brand colours are set directly
  # here, so the app still has them.
  brand <- system.file("app", "_brand.yml", package = "mebr")
  branded <- nzchar(brand) && requireNamespace("brand.yml", quietly = TRUE)
  theme <- if (branded) {
    bslib::bs_theme(version = 5, brand = brand)
  } else {
    bslib::bs_theme(version = 5, primary = "#0F4476", secondary = "#89BF47")
  }
  # The two brand fonts come from the package itself (inst/app/fonts), never from
  # a font server, so the page loads on a machine with no outbound access.
  # fonts.css holds the @font-face rules; the font files sit next to it.
  font_dir <- system.file("app", "fonts", package = "mebr")
  font_dep <- if (branded && nzchar(font_dir)) {
    htmltools::htmlDependency(
      "mebr-fonts", as.character(utils::packageVersion("mebr")),
      src = font_dir, stylesheet = "fonts.css", all_files = TRUE)
  }
  bslib::page_sidebar(
    title = shiny::div(
      class = "d-flex align-items-center w-100",
      shiny::img(src = "mebr/meb_logo.png", height = "44px",
                 style = "margin-right:10px;vertical-align:middle;"),
      shiny::tags$span("MDB submission check", class = "meb-title"),
      # The beta label, which is on every screen without extra text.
      shiny::tags$span("Beta", class = "meb-beta"),
      # A light/dark toggle.
      shiny::div(class = "ms-auto fs-6 fw-normal",
                 bslib::input_dark_mode(id = "dark_mode"))
    ),
    # The browser tab title is set explicitly. Otherwise it would be derived
    # from `title` and would also contain the text of the dark-mode toggle's
    # script dependency (e.g., "... bslib-component-js 0.11.0 ..."). The beta
    # label follows the title after a middle dot, so the tab reads "MDB
    # submission check · Beta".
    window_title = "MDB submission check · Beta",
    theme = theme,
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 340,
      shiny::uiOutput("reset_ui"),       # "Start over", once a file is loaded
      shiny::div(class = "side-h", "Your submission"),
      shiny::fileInput("file", NULL, multiple = TRUE,
        accept = c(".xlsx", ".ods", ".csv", ".txt", ".parquet"),
        buttonLabel = "Browse...",
        placeholder = "One file, or several for a split submission"),
      shiny::uiOutput("upload_note"),
      shiny::uiOutput("upload_issue"),   # a file refused for its size, a failed upload
      # The "Check" button sits directly under the file input and stays where it
      # is: the file card and the submission name render below it, so the button
      # does not slide down the sidebar while the file is read. It only changes
      # in place from a disabled placeholder to the live button. It is shown
      # from the start, and hidden once a verdict exists or while a run is in
      # progress (the banner shows the live state then). The "Re-check" button
      # for a split submission is rendered by the server.
      shiny::conditionalPanel(
        # Normally the button is hidden once a verdict exists, but it is shown
        # again when a new file is waiting after the submitter chose "Keep
        # current results", so that file can still be checked.
        condition = "(!output.checked || output.has_staged_file) && !output.running",
        # The button has four states in the same place, so there is never a
        # silent greyed-out button between choosing a file and being able to
        # check it. The two middle states each cover a window the submitter
        # would otherwise read as "stuck":
        #   receiving: from the moment the file is chosen until Shiny has
        #     finished the upload on the server. The browser's own progress bar
        #     fills during this and then sits full with the filename while the
        #     server finishes; without this state that wait is dead air.
        #   reading: the app is opening the file to work out its structure. On a
        #     large file that read blocks the R process for several seconds, so
        #     this state is painted before the read starts; nothing can repaint
        #     until it ends.
        shiny::conditionalPanel(
          condition = "!output.upload_ready && !output.reading && !output.receiving",
          shiny::tags$button(type = "button", class = "btn btn-primary", disabled = NA,
            shiny::icon("circle-check"), " Check my submission")),
        shiny::conditionalPanel(
          condition = "output.receiving",
          shiny::tags$button(type = "button", class = "btn btn-primary", disabled = NA,
            shiny::tags$span(class = "spinner-border spinner-border-sm me-1",
                             role = "status", `aria-hidden` = "true"),
            " Receiving your file…")),
        shiny::conditionalPanel(
          condition = "output.reading",
          shiny::tags$button(type = "button", class = "btn btn-primary", disabled = NA,
            shiny::tags$span(class = "spinner-border spinner-border-sm me-1",
                             role = "status", `aria-hidden` = "true"),
            " Reading your file…")),
        shiny::conditionalPanel(
          condition = "output.upload_ready",
          shiny::actionButton("check", "Check my submission",
            icon = shiny::icon("circle-check"), class = "btn-primary"))),
      # There is no option to build automatically after the check. The mandatory
      # sensor-height unit question can only be answered after a check has
      # completed. So an automatic build could not start for any submission that
      # has sensor heights, which is nearly all of them (see the note in the
      # run-finished observer in app_server.R).
      shiny::uiOutput("upload_panel"),   # what the app understood + role mapping
      shiny::uiOutput("copy_questions"), # a sheet given twice: which copy to use
      shiny::uiOutput("role_warnings"),  # soft warning on a likely role mislabel
      shiny::uiOutput("recheck_ui"),
      # The build / generate / download action lives in the result banner, so the
      # sidebar owns only the input controls and the Check action.
      shiny::tags$hr(class = "side-sep mt-3"),
      shiny::helpText(
        sprintf("Maximum upload: %d MB. ", max_upload_mb),
        # Built as one HTML string so the "MDB team" link sits flush against its
        # period (separate tag args render a stray space before the ".").
        shiny::HTML(
          sprintf('For larger datasets, contact the <a href="mailto:%s">MDB team</a>.',
                  htmltools::htmlEscape(contact, attribute = TRUE)))),
      # The "Keep my screen on" switch (app_wake_lock.R), which is off until the
      # submitter turns it on.
      shiny::tags$hr(class = "side-sep"),
      .app_wake_switch()
    ),
    font_dep,
    shiny::tags$style(shiny::HTML(paste(
      ".app-log,#run_log{max-height:220px;overflow-y:auto;font-size:.8rem;white-space:pre-wrap;}",
      # A confirmed height card folds its evidence (message, table, device note)
      # away and reads as settled, so the page stops showing a wall of tables for
      # questions already answered. The tick itself stays, so it can be undone.
      ".mebr-hcard.mebr-hcard-done .mebr-hcard-detail{display:none;}",
      ".mebr-hcard.mebr-hcard-done{opacity:.72;}",
      # sidebar section label + hairline separators
      paste0(".side-h{font-size:.72rem;font-weight:700;letter-spacing:.6px;",
        "text-transform:uppercase;color:var(--bs-tertiary-color);margin:0 0 .35rem;}"),
      ".side-sep{margin:.55rem 0;opacity:.35;}",
      # The brief "Reading your file..." state between upload and the form.
      paste0(".upload-reading{display:flex;align-items:center;gap:8px;",
        "padding:10px 2px;color:var(--bs-secondary-color);font-size:.9rem;}"),
      # Bootstrap's outline-secondary + form-text stay dark-on-dark; make them
      # readable in dark mode (the 'Start over' button and any input hints).
      paste0("[data-bs-theme=dark] .btn-outline-secondary{color:var(--bs-secondary-color);",
        "border-color:var(--bs-border-color);}"),
      "[data-bs-theme=dark] .form-text{color:var(--bs-secondary-color);}",
      # --- connected horizontal stepper ---
      ".stp-row{display:flex;align-items:flex-start;overflow-x:auto;padding:4px 0 2px;}",
      paste0(".stp{display:flex;flex-direction:column;align-items:center;gap:7px;flex:1;",
        "min-width:72px;position:relative;}"),
      # The connector line leads into each step from the left, so it turns green
      # only up to the furthest step reached. For example, a finished Validate
      # step must not turn the line into a pending Assemble step green.
      paste0(".stp:not(:first-child)::before{content:'';position:absolute;top:11px;",
        "right:calc(50% + 13px);left:calc(-50% + 13px);height:2px;background:var(--bs-border-color);}"),
      paste0(".stp.done:not(:first-child)::before,.stp.current:not(:first-child)::before,",
        ".stp.skipped:not(:first-child)::before{background:#89bf47;opacity:.6;}"),
      paste0(".stp-node{width:22px;height:22px;border-radius:50%;display:grid;place-items:center;",
        "z-index:1;background:var(--bs-body-bg);border:2px solid var(--bs-border-color);",
        "color:var(--bs-tertiary-color);font-size:11px;}"),
      ".stp.done .stp-node{background:#89bf47;border-color:#89bf47;color:#fff;}",
      # A skipped stage (the archive Export on a review run): a muted node with a
      # dash and a struck-through label, so it reads as "not done" rather than a
      # green "Exported" that would imply a package was built.
      paste0(".stp.skipped .stp-node{background:var(--bs-secondary-bg,#e9ecef);",
        "border-color:var(--bs-border-color,#ced4da);color:var(--bs-secondary-color);}"),
      ".stp.skipped .stp-lbl{color:var(--bs-tertiary-color);text-decoration:line-through;}",
      ".stp.current .stp-node{border-color:#0f4476;box-shadow:0 0 0 3px rgba(15,68,118,.15);}",
      "[data-bs-theme=dark] .stp.current .stp-node{border-color:#8fb8e8;box-shadow:0 0 0 3px rgba(143,184,232,.18);}",
      ".stp-lbl{font-size:.72rem;text-align:center;color:var(--bs-tertiary-color);}",
      ".stp.done .stp-lbl{color:var(--bs-secondary-color);}",
      ".stp.current .stp-lbl{color:var(--bs-body-color);font-weight:600;}",
      paste0(".stp-spin{width:11px;height:11px;border:2px solid var(--bs-border-color);",
        "border-top-color:#0f4476;border-radius:50%;animation:stpspin .8s linear infinite;}"),
      "[data-bs-theme=dark] .stp-spin{border-top-color:#8fb8e8;}",
      "@keyframes stpspin{to{transform:rotate(360deg);}}",
      "@media (prefers-reduced-motion:reduce){.stp-spin{animation:none;}}",
      # Shiny dims an output while it recalculates (it adds a .recalculating
      # class), so that nobody mistakes a stale plot for a fresh one. That is
      # right for a plot or a table but not for the progress card, which is
      # meant to change: otherwise every stage transition would make it fade out
      # and back in, which people watching a run would read as a flicker. The
      # status outputs below are live by design and never stale, so the fade
      # gains nothing and only makes them harder to read.
      #
      # This is limited to those outputs on purpose: the findings tables, plots
      # and geolocation panels can show stale content while they recalculate,
      # and there the dimming is a useful signal.
      paste0("#progress.recalculating,#progress_caption.recalculating,",
        "#verdict_banner.recalculating{opacity:1 !important;}"),
      # Finished run: the full stepper collapses behind its one-line status (see
      # .render_stepper), with a rotating disclosure caret in place of the default
      # marker, so the completed steps are one click away but out of the way.
      "details.stp-done>summary.stp-done-sum{cursor:pointer;list-style:none;display:flex;align-items:baseline;}",
      "details.stp-done>summary.stp-done-sum::-webkit-details-marker{display:none;}",
      paste0("details.stp-done>summary.stp-done-sum::before{content:'\\25B8';",
        "margin-right:7px;color:var(--bs-secondary-color);transition:transform .15s;}"),
      "details.stp-done[open]>summary.stp-done-sum::before{transform:rotate(90deg);}",
      "details.stp-done>summary.stp-done-sum>div{margin-top:0;}",
      ".stp-done-body{margin-top:10px;}",
      ".meb-title{font-family:'Libre Baskerville',Georgia,serif;}",
      # The beta tag after the title: a pill in the MEB green with the dark ink,
      # which reads on the light and the dark header alike.
      paste0(".meb-beta{margin-left:10px;padding:2px 9px;border-radius:999px;",
        "background:#89BF47;color:#1A2A38;font-family:var(--bs-body-font-family);",
        "font-size:.72rem;font-weight:700;letter-spacing:.4px;line-height:1.4;",
        "white-space:nowrap;}"),
      ".navbar{border-bottom:3px solid #89BF47 !important;}",   # MEB green accent strip
      # --- verdict banner (the result hero) ---
      paste0(".app-banner{display:flex;gap:18px;padding:22px;align-items:flex-start;",
        "border:1px solid var(--bs-border-color);border-left:5px solid var(--ab-line,#0f4476);",
        "border-radius:var(--bs-border-radius-lg,.5rem);background:var(--ab-bg,transparent);margin-bottom:1rem;}"),
      ".b-pass{--ab-line:#89bf47;--ab-bg:#eef6e2;--ab-ink:#3d6a11;}",
      ".b-fail{--ab-line:#c47f12;--ab-bg:#fbf1df;--ab-ink:#a8690a;}",
      ".b-rejected,.b-error{--ab-line:#b5342a;--ab-bg:#fbecea;--ab-ink:#b5342a;}",
      ".b-checking{--ab-line:#0f4476;--ab-bg:rgba(15,68,118,.06);--ab-ink:#0f4476;}",
      ".b-notice{--ab-line:#c47f12;--ab-bg:#fbf1df;--ab-ink:#a8690a;}",
      ".b-idle{--ab-line:#d3dde7;--ab-bg:transparent;--ab-ink:#5f7180;}",
      "[data-bs-theme=dark] .b-idle{--ab-line:var(--bs-border-color);--ab-ink:#a9b7c2;}",
      paste0(".ab-icon{width:48px;height:48px;flex:0 0 auto;border-radius:50%;background:var(--bs-body-bg);",
        "display:grid;place-items:center;box-shadow:0 0 0 6px var(--ab-bg);font-size:20px;color:var(--ab-ink);}"),
      ".ab-body{flex:1;min-width:0;}",
      paste0(".ab-status{display:inline-flex;align-items:center;gap:8px;font-size:12px;font-weight:700;",
        "letter-spacing:1px;text-transform:uppercase;color:var(--ab-ink);}"),
      # The dataset name stays faithful to the submission (no uppercasing/spacing).
      ".ab-id{text-transform:none;letter-spacing:normal;font-weight:600;}",
      "h3.ab-h{font-size:22px;font-weight:700;margin:6px 0 4px;line-height:1.25;}",
      ".ab-p{margin:0;color:var(--bs-secondary-color);font-size:.95rem;max-width:60ch;}",
      # max-width limits the width of the side block. Without it, a long control
      # label (e.g., a radio button prompt or the CRS "why" note) would widen
      # the block to the width of the sentence on one line and squeeze the
      # verdict text into one word per line. align-self:center keeps the button
      # block vertically centred against the verdict text in every state: gated
      # (locked), or the plain unlocked build button. So the button stays at the
      # same height when a gate unlocks, instead of dropping from the centre to
      # the top.
      ".ab-side{display:flex;flex-direction:column;gap:8px;align-items:stretch;min-width:220px;max-width:50%;align-self:center;}",
      # Shiny caps every .shiny-input-container at width:300px, so a radioButtons
      # prompt (the CRS "which should we build?" question) wraps hard at 300px while
      # its button/note siblings stretch to the full side column - it reads as a
      # cramped box. Let the input fill the column like everything else here.
      ".ab-side .shiny-input-container{width:100%;max-width:100%;}",
      # --- stacked banner: verdict row on top, a full-width decision + action
      # below. Used when the submitter must make a coordinate choice, so the
      # decision sits on its own surface and reads as the thing to act on rather
      # than as more advisory text (see .banner_footer). ---
      ".app-banner.has-footer{flex-direction:column;gap:0;}",
      ".ab-top{display:flex;gap:18px;align-items:flex-start;}",
      # In the gated (footer) layout, the side-pinned build button block is
      # centred vertically against the verdict body (align-self:center). Its
      # button and hint row is stacked as a centred column with the hint above
      # the button (column-reverse, because the button comes before the hint in
      # the HTML).
      ".app-banner.has-footer .ab-side{text-align:center;}",
      ".app-banner.has-footer .ab-side .ab-action-row{flex-direction:column-reverse;align-items:center;gap:8px;}",
      ".ab-footer{margin-top:16px;}",
      # The decision card: a white surface lifted off the banner tint.
      paste0(".ab-decision{display:flex;gap:11px;background:var(--bs-body-bg);",
        "border:1px solid var(--bs-border-color,#d5ddc7);border-radius:10px;",
        "padding:15px 17px;}"),
      ".ab-decision-ico{color:#0f4476;font-size:1.15rem;line-height:1.5;flex:0 0 auto;}",
      "[data-bs-theme=dark] .ab-decision-ico{color:#5fa2e0;}",
      ".ab-decision-body{flex:1;min-width:0;}",
      ".ab-decision-q{font-size:.95rem;font-weight:600;color:var(--bs-body-color);}",
      ".ab-decision-why{font-size:.8rem;color:var(--bs-secondary-color);margin:3px 0 2px;}",
      ".ab-decision-help{font-size:.8rem;margin-top:2px;}",
      ".ab-decision .shiny-input-container{width:100%;max-width:100%;margin:11px 0 0;}",
      # The action row below the card: the build button with an inline unlock
      # hint, then the format note and any off-ramp links, all on one left edge.
      ".ab-action{margin-top:14px;}",
      ".ab-action .ab-note{display:block;text-align:left;margin-top:8px;}",
      ".ab-action-row{display:flex;align-items:center;gap:12px;flex-wrap:wrap;}",
      ".ab-hint{font-size:.78rem;color:var(--bs-secondary-color);}",
      # "Back" from a built result to the verdict + build choices (download state).
      ".ab-back{text-align:center;margin-top:8px;font-size:.82rem;}",
      # Breathing room above the maps when the "compare the maps" link scrolls to them.
      "#geo_maps_anchor{scroll-margin-top:14px;}",
      # The same for the Major findings question and the sections its link opens.
      "#major_question,#flags .fgroup[data-major]{scroll-margin-top:14px;}",
      # The line on the Findings tab that leads back to that question. It has
      # the tinted rule of the banner's Review pointer and one line of text.
      paste0(".mebr-major-note{margin:0 0 .75rem;padding:8px 12px;border-radius:4px;",
        "border-left:3px solid var(--bs-primary);background:var(--bs-primary-bg-subtle);",
        "color:var(--bs-body-color);font-size:.9rem;}"),
      ".mebr-major-note .fa-circle-question{color:var(--bs-primary);}",
      # The secondary group "not ready to build?". A thin divider and a small
      # label set these links, the off-ramps, apart from the main build button.
      # Each off-ramp is one line: an icon, the link and a muted note after it,
      # instead of a stacked pair.
      ".ab-offramps-sep{height:1px;background:var(--bs-border-color);margin:15px 0 12px;}",
      paste0(".ab-offramps-label{font-size:.78rem;font-weight:600;",
        "color:var(--bs-secondary-color);margin-bottom:7px;}"),
      ".ab-offramps{display:flex;flex-direction:column;gap:8px;}",
      ".ab-offramp-row{display:flex;gap:8px;}",
      ".ab-offramp-ico{color:#0f4476;font-size:.85rem;flex:0 0 auto;margin-top:3px;}",
      "[data-bs-theme=dark] .ab-offramp-ico{color:#5fa2e0;}",
      ".ab-offramp-body{font-size:.8rem;color:var(--bs-secondary-color);}",
      ".ab-offramp-lead{color:var(--bs-body-color);}",
      ".ab-offramp-note{color:var(--bs-tertiary-color);}",
      ".ab-note{font-size:.75rem;color:var(--bs-secondary-color);text-align:center;}",
      # A clearly-inactive placeholder for the build button while it is locked
      # behind the geolocation confirmation - grey, muted, not-allowed cursor.
      paste0(".btn-locked{background:var(--bs-secondary-bg,#e9ecef);",
        "color:var(--bs-secondary-color,#6c757d);border:1px solid ",
        "var(--bs-border-color,#ced4da);opacity:.8;cursor:not-allowed;}"),
      # --- first-use welcome panel (guided 1-2-3) ---
      ".wel-steps{display:flex;flex-wrap:wrap;gap:16px;margin-top:16px;}",
      ".wel-step{display:flex;align-items:flex-start;gap:10px;flex:1 1 170px;min-width:150px;}",
      paste0(".wel-num{width:26px;height:26px;flex:0 0 auto;border-radius:50%;",
        "background:#0f4476;color:#fff;display:grid;place-items:center;",
        "font-size:.8rem;font-weight:700;line-height:1;}"),
      "[data-bs-theme=dark] .wel-num{background:#2f6db5;}",
      ".wel-step-h{font-weight:600;font-size:.9rem;color:var(--bs-body-color);}",
      ".wel-step-p{font-size:.8rem;color:var(--bs-secondary-color);margin:.1rem 0 0;}",
      # meta_id checkbox picker: the boxes wrap with some room between them, and
      # the height is capped with a scroll so that a submission with many
      # loggers does not push the table far down the page.
      paste0(".meta-pick .shiny-options-group{display:flex;flex-wrap:wrap;",
        "gap:2px 16px;max-height:130px;overflow:auto;margin-top:2px;}"),
      ".meta-pick .checkbox-inline{margin-left:0;}",
      ".dt-wrap{min-height:44px;}",
      paste0(".dt-wrap>div:empty::after{content:\"Loading table\\2026\";",
        "display:inline-block;margin-top:8px;font-style:italic;font-size:.85rem;",
        "color:var(--bs-secondary-color);}"),
      # A small spinning ring before the text. It is drawn as a CSS
      # pseudo-element, so it needs no extra markup, and it vanishes with the
      # text once DT binds.
      paste0(".dt-wrap>div:empty::before{content:\"\";display:inline-block;",
        "width:12px;height:12px;margin:8px 8px -1px 0;border:2px solid ",
        "var(--bs-secondary-color);border-right-color:transparent;border-radius:50%;",
        "animation:dtspin .6s linear infinite;}"),
      "@keyframes dtspin{to{transform:rotate(360deg);}}",
      # --- page footer (persistent privacy note) ---
      ".app-footer{margin-top:2rem;}",
      ".app-footer-sep{margin-bottom:.75rem;opacity:.5;}",
      paste0(".app-footer-note{margin:0 0 .5rem;text-align:center;font-size:.78rem;",
        "color:var(--bs-secondary-color);display:flex;align-items:center;",
        "justify-content:center;gap:7px;}"),
      ".ab-chips{display:flex;flex-wrap:wrap;gap:8px;margin-top:13px;}",
      paste0(".ab-chip{display:inline-flex;align-items:center;gap:7px;font-size:.78rem;font-weight:600;",
        "padding:5px 11px;border-radius:999px;}"),
      ".ab-chip .dot{width:8px;height:8px;border-radius:50%;}",
      # Severity colours as variables so light and dark share one definition.
      paste0(":root{--sev-crit-bg:#fbecea;--sev-crit-fg:#b5342a;",
        "--sev-major-bg:#fbf1df;--sev-major-fg:#a8690a;",
        "--sev-minor-bg:#eef2f7;--sev-minor-fg:#4f6579;",
        "--sev-adjusted-bg:#ece5f5;--sev-adjusted-fg:#6a4c9c;",
        # The filled Major button (.btn-major): the Major amber, one step darker so
        # white text reaches 4.5:1 (white on #a8690a is 4.48:1; on #9a5f09, 5.23:1).
        "--sev-major-solid:#9a5f09;--sev-major-solid-fg:#fff;--sev-major-solid-hover:#7f4d07;}"),
      paste0("[data-bs-theme=dark]{--sev-crit-bg:rgba(232,119,107,.16);--sev-crit-fg:#ffb3a8;",
        "--sev-major-bg:rgba(224,164,78,.16);--sev-major-fg:#f5cd8b;",
        "--sev-minor-bg:rgba(150,170,190,.16);--sev-minor-fg:#cdd9e4;",
        "--sev-adjusted-bg:rgba(150,110,200,.20);--sev-adjusted-fg:#cdb4ef;",
        # In the dark theme the Major colour is the light amber, so the filled
        # button takes dark text on it (12:1).
        "--sev-major-solid:#f5cd8b;--sev-major-solid-fg:#1f1500;--sev-major-solid-hover:#fbdba5;}"),
      # "Show me the Major findings": a filled button in the Major colour on a
      # line of its own above the choice. Bootstrap's own button variables, so
      # hover, focus and press follow.
      paste0(".btn.btn-major{--bs-btn-color:var(--sev-major-solid-fg);",
        "--bs-btn-bg:var(--sev-major-solid);--bs-btn-border-color:var(--sev-major-solid);",
        "--bs-btn-hover-color:var(--sev-major-solid-fg);--bs-btn-hover-bg:var(--sev-major-solid-hover);",
        "--bs-btn-hover-border-color:var(--sev-major-solid-hover);",
        "--bs-btn-active-color:var(--sev-major-solid-fg);--bs-btn-active-bg:var(--sev-major-solid-hover);",
        "--bs-btn-active-border-color:var(--sev-major-solid-hover);",
        "--bs-btn-focus-shadow-rgb:154,95,9;font-weight:600;}"),
      ".ab-decision-show{margin:9px 0 2px;}",
      ".ab-chip.crit{background:var(--sev-crit-bg);color:var(--sev-crit-fg);}.ab-chip.crit .dot{background:currentColor;}",
      ".ab-chip.major{background:var(--sev-major-bg);color:var(--sev-major-fg);}.ab-chip.major .dot{background:currentColor;}",
      ".ab-chip.minor{background:var(--sev-minor-bg);color:var(--sev-minor-fg);}.ab-chip.minor .dot{background:currentColor;}",
      ".ab-chip.adjusted{background:var(--sev-adjusted-bg);color:var(--sev-adjusted-fg);}.ab-chip.adjusted .dot{background:currentColor;}",
      ".ab-advisory{font-size:.8rem;color:var(--bs-secondary-color);margin-top:10px;}",
      # The pointer in the banner ("N things to confirm", linking to the Review
      # tab). It is styled as a call to action (a tinted rule and a real link)
      # so that it reads as a next step rather than a footnote among the
      # advisory lines.
      paste0(".ab-verify-cta{margin-top:12px;padding:10px 12px;border-radius:4px;",
        "border-left:3px solid var(--bs-primary);background:var(--bs-primary-bg-subtle);",
        "color:var(--bs-body-color);font-size:.85rem;display:flex;align-items:center;",
        "gap:10px 14px;flex-wrap:wrap;justify-content:space-between;}"),
      ".ab-verify-cta .fa-clipboard-check{color:var(--bs-primary);}",
      paste0(".ab-verify-go{display:inline-block;font-weight:600;white-space:nowrap;",
        "background:var(--bs-primary);color:#fff;padding:6px 14px;border-radius:4px;",
        "text-decoration:none;}"),
      paste0(".ab-verify-go:hover,.ab-verify-go:focus{filter:brightness(1.07);",
        "color:#fff;text-decoration:none;}"),
      # Un-cap the Verify sheet-role checkbox inputs (Shiny caps every
      # .shiny-input-container at 300px, which wrapped the longer labels narrow).
      ".mebr-verify-cards .shiny-input-container{width:100%;max-width:100%;}",
      # Start-over reset overlay: covers the page the instant Start over is clicked,
      # so the brief blank before the reload is not a dead moment (see the #reset
      # handler in the JS block).
      paste0(".mebr-reset-ov{position:fixed;inset:0;z-index:2000;display:flex;",
        "align-items:center;justify-content:center;background:rgba(0,0,0,.35);}"),
      paste0(".mebr-reset-card{background:var(--bs-body-bg);color:var(--bs-body-color);",
        "padding:22px 26px;border-radius:8px;box-shadow:0 8px 30px rgba(0,0,0,.25);",
        "display:flex;align-items:center;gap:14px;font-size:.95rem;}"),
      paste0(".mebr-reset-spin{width:22px;height:22px;flex:none;border-radius:50%;",
        "border:3px solid var(--bs-border-color);border-top-color:var(--bs-primary);",
        "animation:mebr-reset-spin .8s linear infinite;}"),
      "@keyframes mebr-reset-spin{to{transform:rotate(360deg);}}",
      # The small count badge on the Review tab title.
      paste0(".mebr-tab-badge{display:inline-block;min-width:18px;height:18px;",
        "line-height:18px;padding:0 5px;margin-left:6px;border-radius:9px;",
        "background:var(--bs-primary);color:#fff;font-size:11px;font-weight:600;",
        "text-align:center;vertical-align:middle;}"),
      # The geolocation advisory stands out from the generic one: an amber left
      # rule + tint so a coordinate warning is not lost among the other notes.
      paste0(".ab-geo{margin-top:12px;padding:9px 12px;border-left:3px solid #E8A33D;",
        "border-radius:4px;background:rgba(232,163,61,.10);color:var(--bs-body-color);}"),
      ".ab-geo .fa-location-dot{color:#E8A33D;}",
      # Locations tab: one status row for each check.
      ".geo-checks{display:flex;flex-direction:column;gap:10px;margin:.5rem 0 .75rem;}",
      paste0(".geo-check{display:flex;gap:10px;padding:9px 12px;border-radius:6px;",
        "border:1px solid var(--bs-border-color,#dee2e6);}"),
      ".geo-check.ok .geo-ico{color:#2E7D32;}",
      ".geo-check.flagged{border-left:3px solid #E8A33D;}",
      ".geo-check.flagged .geo-ico{color:#E8A33D;}",
      ".geo-check-body{flex:1;}",
      ".geo-check-name{font-weight:600;font-size:.9rem;}",
      ".geo-check-status{color:var(--bs-secondary-color);font-size:.85rem;margin-left:8px;}",
      ".geo-check-desc{font-size:.85rem;color:var(--bs-secondary-color);margin-top:2px;}",
      ".geo-check .mini{margin-left:8px;}",
      # The note that stands in for location checks that could not be run.
      ".geo-check.notrun{border-left:3px solid var(--bs-secondary-color,#6c757d);}",
      ".geo-check.notrun .geo-ico{color:var(--bs-secondary-color,#6c757d);}",
      ".geo-check-note{font-size:.9rem;}",
      # The coordinate decision is the one thing on this tab the submitter has
      # to act on; everything around it is evidence. Without a box, it would
      # read as one more paragraph among the checks, maps and table, and be easy
      # to miss. A tinted, bordered callout with a bar on its left edge is the
      # shape the banner uses for a decision, so the two read as the same kind
      # of thing.
      paste0(".geo-decide{border:1px solid var(--bs-warning-border-subtle);",
             "border-left:4px solid var(--bs-warning);",
             "background:var(--bs-warning-bg-subtle);border-radius:.5rem;",
             "padding:1rem 1.15rem;margin:1.25rem 0;}"),
      ".geo-decide-q{font-weight:600;font-size:1rem;margin-bottom:.25rem;}",
      ".geo-decide-why{color:var(--bs-secondary-color);font-size:.875rem;margin-bottom:.6rem;}",
      # Once answered it is a record, not a question: drop the alarm colouring.
      paste0(".geo-decided{border-color:var(--bs-success-border-subtle);",
             "border-left-color:var(--bs-success);",
             "background:var(--bs-success-bg-subtle);}"),
      # Locations tab: two maps compared, "as submitted" and "swapped".
      ".geo-compare{display:flex;flex-wrap:wrap;gap:16px;margin:.25rem 0 .5rem;}",
      ".geo-compare-col{flex:1 1 320px;min-width:280px;}",
      paste0(".geo-map-frame{border:1px solid var(--bs-border-color,#dee2e6);",
        "border-radius:6px;overflow:hidden;}"),
      # A CSS-only "map loading" spinner. Every leaflet output gets a centred
      # spinner painted behind its map. Until the first tile has loaded, the
      # leaflet background is made transparent so the spinner shows through.
      # When the first tile loads (leaflet then adds the class
      # .leaflet-tile-loaded), the :has() rules hide the spinner and leaflet's
      # normal background returns, so the spinner never shows through a loaded
      # map. No JavaScript is needed for each map. In a browser without :has()
      # those rules are dropped, so the background stays opaque and the spinner,
      # which is behind it, is never visible.
      ".html-widget.leaflet{position:relative;}",
      paste0(".html-widget.leaflet::before{content:'';position:absolute;top:50%;",
        "left:50%;width:34px;height:34px;margin:-17px 0 0 -17px;z-index:0;",
        "border:3px solid var(--bs-border-color,#dee2e6);",
        "border-top-color:var(--bs-primary,#0d6efd);border-radius:50%;",
        "animation:mebr-mapspin .8s linear infinite;}"),
      paste0(".html-widget.leaflet:not(:has(.leaflet-tile-loaded)) ",
        ".leaflet-container{background:transparent !important;}"),
      ".html-widget.leaflet:has(.leaflet-tile-loaded)::before{display:none;}",
      "@keyframes mebr-mapspin{to{transform:rotate(360deg);}}",
      # Locations tab: the "Adjustments we made" summary. It uses the violet of
      # the Adjusted severity so that a correction reads as handled, not as a
      # problem.
      paste0(".geo-adjustments{margin-top:12px;padding:10px 14px 4px;",
        "border-left:3px solid var(--sev-adjusted-fg);border-radius:6px;",
        "background:var(--sev-adjusted-bg);}"),
      ".geo-adjustments>h6{color:var(--sev-adjusted-fg);}",
      ".geo-adjustments .fa-wand-magic-sparkles{color:var(--sev-adjusted-fg);}",
      paste0(".geo-adj-table{--bs-table-bg:transparent;background:transparent;",
        "font-size:.85rem;margin-top:6px;}"),
      ".geo-adj-table th{font-weight:600;border-bottom-color:var(--sev-adjusted-fg);}",
      ".geo-adj-ex{font-size:.8rem;}",
      # Locations tab: the "Built with: ..." confirmation shown after the build.
      paste0(".geo-built-note{margin:.5rem 0 .75rem;padding:9px 12px;",
        "border-radius:6px;border-left:3px solid #2E7D32;",
        "background:var(--bs-tertiary-bg);font-size:.9rem;}"),
      ".geo-built-note .fa-circle-check{color:#2E7D32;}",
      # Below 820px the compact verdict-left / action-right row stacks: the side
      # column wraps under the verdict and spans full width (max-width:none clears
      # the wide-screen cap). A pending decision already stacks at any width via
      # .has-footer, so this only affects the plain side-button cases.
      paste0("@media (max-width:820px){.app-banner{flex-wrap:wrap;}",
        ".ab-side{min-width:100%;max-width:none;}}"),
      # geolocation flags surface under METADATA but point at the map tab
      paste0(".fgeo-ptr{font-size:.72rem;color:var(--bs-tertiary-color);",
        "margin-left:8px;white-space:nowrap;}"),
      ".fgeo-ptr .fa-location-dot{color:#E8A33D;}",
      # --- findings "how to fix" strip (review workbook = the tool) ---
      paste0(".findings-howto{margin:0 0 1rem;padding:10px 14px;border-radius:8px;",
        "background:var(--bs-tertiary-bg);border:1px solid var(--bs-border-color);",
        "font-size:.9rem;}"),
      ".findings-howto-head{font-weight:650;}",
      ".findings-howto .fa-wrench{color:var(--bs-secondary-color);}",
      ".findings-howto ol{padding-left:1.2rem;}",
      # Soft (PASS) variant: calmer than the FAIL fix loop - lighter border, no
      # solid fill, an info tint. Advisory, not imperative.
      paste0(".findings-howto-soft{background:var(--sev-adjusted-bg);",
        "border-color:transparent;font-weight:400;}"),
      ".findings-howto-soft .fa-circle-info{color:var(--sev-adjusted-fg);}",
      # --- findings list (grouped by sheet, native <details>) ---
      ".flags-accordion .fgroup{border-bottom:1px solid var(--bs-border-color);}",
      paste0(".fgroup>summary.fgroup-head{list-style:none;cursor:pointer;display:flex;",
        "align-items:center;gap:10px;padding:12px 4px;}"),
      ".fgroup>summary::-webkit-details-marker{display:none;}",
      paste0(".fgroup>summary::before{content:'\\25B8';color:var(--bs-tertiary-color);",
        "display:inline-block;transition:transform .15s;}"),
      ".fgroup[open]>summary::before{transform:rotate(90deg);}",
      ".fgroup-name{font-weight:650;}",
      ".fgroup-counts{display:flex;gap:6px;margin-left:auto;flex-wrap:wrap;}",
      ".mini{font-size:.72rem;font-weight:600;padding:2px 8px;border-radius:999px;}",
      ".mini.crit{background:var(--sev-crit-bg);color:var(--sev-crit-fg);}",
      ".mini.major{background:var(--sev-major-bg);color:var(--sev-major-fg);}",
      ".mini.minor{background:var(--sev-minor-bg);color:var(--sev-minor-fg);}",
      ".mini.adjusted{background:var(--sev-adjusted-bg);color:var(--sev-adjusted-fg);}",
      ".flagx{padding:12px 4px 12px 22px;border-top:1px solid var(--bs-border-color);}",
      ".flagx-top{display:flex;gap:12px;align-items:flex-start;}",
      ".flagx-main{min-width:0;}",
      ".flagx-where{font-size:.75rem;color:var(--bs-tertiary-color);margin-bottom:2px;}",
      ".flagx-where b{color:var(--bs-secondary-color);}",
      # The column name is what a submitter looks for to find a finding, so it
      # gets the body text colour (in light and dark mode alike) and bold, while
      # the sheet and the code keep the style they had.
      ".flagx-where .fcol{color:var(--bs-body-color);font-weight:600;}",
      ".flagx-issue{font-size:.9rem;}",
      # Shown only when the same code fires twice on one column, to tell the two
      # findings apart. Set off from the shared glossary text above it.
      paste0(".flagx-detail{font-size:.85rem;margin-top:.35rem;padding-left:.6rem;",
             "border-left:2px solid var(--bs-border-color);",
             "color:var(--bs-secondary-color);}"),
      # A finding's text over several lines (.app_text_lines): a bullet or a
      # numbered advice line wraps under its own text, not under its marker.
      ".fline-b{padding-left:.8em;text-indent:-.8em;}",
      ".fline-n{padding-left:1.2em;text-indent:-1.2em;}",
      # A line such as "First timeframe: ..." is indented under the bullet of
      # its pair (the finding about copied timeframes, see .app_text_lines).
      ".fline-sub{margin-left:1.6em;}",
      paste0(".sev{display:inline-flex;align-items:center;gap:6px;font-size:.72rem;",
        "font-weight:700;letter-spacing:.3px;text-transform:uppercase;padding:4px 9px;",
        "border-radius:6px;white-space:nowrap;flex:0 0 auto;}"),
      ".sev.crit{background:var(--sev-crit-bg);color:var(--sev-crit-fg);}",
      ".sev.major{background:var(--sev-major-bg);color:var(--sev-major-fg);}",
      ".sev.minor{background:var(--sev-minor-bg);color:var(--sev-minor-fg);}",
      ".sev.adjusted{background:var(--sev-adjusted-bg);color:var(--sev-adjusted-fg);}",
      ".sev .dot{width:7px;height:7px;border-radius:50%;background:currentColor;}",
      paste0(".fcode{font-family:var(--bs-font-monospace);font-size:.68rem;",
        "color:var(--bs-tertiary-color);background:var(--bs-tertiary-bg);",
        "border:1px solid var(--bs-border-color);border-radius:5px;padding:1px 6px;",
        "margin-left:6px;white-space:nowrap;}"),
      ".fixx{margin:9px 0 2px;}",
      paste0(".fixx>summary{list-style:none;cursor:pointer;font-size:.8rem;",
        "font-weight:600;color:var(--bs-link-color);}"),
      ".fixx>summary::-webkit-details-marker{display:none;}",
      ".fixx>summary::after{content:' \\25BE';}",
      ".fixx[open]>summary::after{content:' \\25B4';}",
      paste0(".fixx-body{margin-top:8px;padding:11px 13px;background:var(--bs-tertiary-bg);",
        "border:1px solid var(--bs-border-color);border-radius:8px;font-size:.85rem;",
        "color:var(--bs-secondary-color);line-height:1.55;}"),
      paste0(".fixx-example{margin-top:8px;padding-top:8px;",
        "border-top:1px dashed var(--bs-border-color);font-style:italic;}"),
      # The link under a card to its plots on the Timeseries findings tab. It is
      # on the "How to fix" line while that is closed, and beside the link to
      # the rows in the file.
      ".flagx>details.fixx:has(+.ts-link):not([open]){display:inline-block;margin-right:20px;vertical-align:top;}",
      ".flagx>.ts-link{display:inline-block;vertical-align:top;margin:9px 0 2px;font-size:.8rem;",
      "font-weight:600;cursor:pointer;}",
      # --- dark-mode banner tints (semantic chips already switch via vars) ---
      paste0("[data-bs-theme=dark] .b-pass{--ab-bg:rgba(137,191,71,.15);--ab-ink:#b6e084;}",
        "[data-bs-theme=dark] .b-fail{--ab-bg:rgba(224,164,78,.15);--ab-ink:#e3aa5a;}",
        "[data-bs-theme=dark] .b-rejected,[data-bs-theme=dark] .b-error{--ab-bg:rgba(232,119,107,.15);--ab-ink:#ec8478;}",
        "[data-bs-theme=dark] .b-checking{--ab-bg:rgba(143,184,232,.14);--ab-ink:#8fb8e8;}",
        "[data-bs-theme=dark] .b-notice{--ab-bg:rgba(224,164,78,.15);--ab-ink:#e3aa5a;}"),
      "img.app-figure{cursor:zoom-in;}",
      paste0("#app-lightbox{display:none;position:fixed;inset:0;",
             "background:rgba(0,0,0,.8);z-index:1080;align-items:center;",
             "justify-content:center;cursor:zoom-out;padding:2rem;}"),
      paste0("#app-lightbox img{max-width:95%;max-height:95%;background:#fff;",
             "padding:12px;border-radius:4px;box-shadow:0 0 30px rgba(0,0,0,.5);}"),
      # Custom "session timed out" overlay - replaces Shiny's blank grey dim on a
      # lost server connection with a message + Reload (script below).
      "#shiny-disconnected-overlay{display:none!important;}",
      paste0("#mebr-timeout{position:fixed;inset:0;z-index:100000;display:flex;",
             "align-items:center;justify-content:center;background:rgba(0,0,0,.55);}"),
      paste0("#mebr-timeout .mtc{max-width:430px;margin:1rem;padding:24px 26px;",
             "background:var(--bs-body-bg);color:var(--bs-body-color);border-radius:10px;",
             "box-shadow:0 12px 44px rgba(0,0,0,.4);text-align:center;}"),
      "#mebr-timeout .mtc h5{margin:0 0 .6rem;}",
      "#mebr-timeout .mtc img.mtc-logo{height:40px;margin:0 0 14px;}",
      paste0("#mebr-timeout .mtc p{font-size:.9rem;color:var(--bs-secondary-color);",
             "line-height:1.5;margin:0 0 1rem;}"),
      paste0("#mebr-timeout .mtc p.mtc-mail{font-size:.82rem;margin:.9rem 0 0;}")
    ))),
    shiny::tags$script(shiny::HTML(paste0(
      "(function(){",
      "function close(){var o=document.getElementById('app-lightbox');",
      "if(o){o.style.display='none';o.innerHTML='';}}",
      "function open(src,alt){var o=document.getElementById('app-lightbox');",
      "if(!o){o=document.createElement('div');o.id='app-lightbox';",
      "o.setAttribute('role','dialog');o.setAttribute('aria-modal','true');",
      "o.addEventListener('click',close);document.body.appendChild(o);}",
      "var m=document.createElement('img');m.src=src;m.alt=alt||'';",
      "o.innerHTML='';o.appendChild(m);o.style.display='flex';}",
      "document.addEventListener('click',function(e){",
      "var i=e.target.closest?e.target.closest('img.app-figure'):null;",
      "if(i)open(i.src,i.alt);});",
      "document.addEventListener('keydown',function(e){",
      "var t=e.target;",
      "if(t&&t.classList&&t.classList.contains('app-figure')&&",
      "(e.key==='Enter'||e.key===' ')){e.preventDefault();open(t.src,t.alt);}",
      "if(e.key==='Escape')close();});",
      # A section that sends its pictures only once it is opened (the plots on the
      # copies question's card, .app_verify_card_dup_series): the first time its
      # <details> opens, the input named in data-open-input is set. A toggle event
      # does not bubble, so it is caught on the way down.
      "document.addEventListener('toggle',function(e){var d=e.target;",
      "if(d&&d.open&&d.getAttribute&&d.getAttribute('data-open-input')&&",
      "window.Shiny&&Shiny.setInputValue)",
      "Shiny.setInputValue(d.getAttribute('data-open-input'),Date.now(),{priority:'event'});},true);",
      "})();"
    ))),
    # The style and script of the "Keep my screen on" switch (app_wake_lock.R).
    .app_wake_assets(),
    # On a lost server connection (idle timeout, sleep, network drop, or the app
    # being stopped) Shiny dims the page but says nothing. Show a short message and
    # a Reload button instead. Built via DOM calls (no inline HTML) so there are no
    # nested quotes to escape.
    # The address goes in as a single-quoted JS string; .mdb_contact_ok() admits
    # no quote or backslash, so it needs no escaping there.
    shiny::tags$script(shiny::HTML(paste0(
      "(function(){var shown=false;",
      # 'Start over' resets the page by closing the session and reloading it
      # with session$reload(), which arrives here as a disconnect. That is
      # intentional and not a timeout, so a click on the reset button sets a
      # flag. On the disconnect that follows, the page is simply reloaded
      # instead of showing the timed-out card. Any other disconnect (idle,
      # sleep, network drop) still shows the card.
      "window.__mebrReload=false;",
      "$(document).on('click','#reset',function(){window.__mebrReload=true;});",
      "$(document).on('shiny:disconnected',function(){",
      "if(window.__mebrReload){location.reload();return;}",
      "if(shown)return;shown=true;",
      "var ov=document.createElement('div');ov.id='mebr-timeout';",
      "var card=document.createElement('div');card.className='mtc';",
      "card.setAttribute('role','dialog');card.setAttribute('aria-modal','true');",
      "var lg=document.createElement('img');lg.className='mtc-logo';",
      "lg.src='mebr/meb_logo.png';lg.alt='MEB Network';",
      "var h=document.createElement('h5');h.textContent='Session ended';",
      "var p=document.createElement('p');",
      # The card's texts follow. An app update does not repeat after a reload,
      # but a crash does, so the line with the mail address is worded for the
      # second time, although it is shown every time.
      "p.textContent='The connection to the app was closed. This happens after a ",
      "period of inactivity, or when the app is updated. Nothing was submitted. ",
      "Please reload the page to start a new session. Uploaded files and your ",
      "answers are not kept, so you will need to add them again.';",
      "var btn=document.createElement('button');btn.type='button';",
      "btn.className='btn btn-primary';btn.textContent='Reload';",
      "btn.addEventListener('click',function(){location.reload();});",
      # A contact line, built via DOM (no nested-quote escaping), so people can still
      # reach us if the app crashed rather than merely timed out.
      "var e=document.createElement('p');e.className='mtc-mail';",
      "e.appendChild(document.createTextNode('If it happens again after you reload ",
      "the page and try once more, please email us at '));",
      "var a=document.createElement('a');a.href='mailto:", contact, "';",
      "a.textContent='", contact, "';e.appendChild(a);",
      "e.appendChild(document.createTextNode('.'));",
      "card.appendChild(lg);card.appendChild(h);card.appendChild(p);",
      "card.appendChild(btn);card.appendChild(e);",
      "ov.appendChild(card);document.body.appendChild(ov);});})();"
    ))),
    # Highlight the submission-name field when the app asks for it, clear when fixed.
    shiny::tags$script(shiny::HTML(paste0(
      "Shiny.addCustomMessageHandler('mark_name',function(bad){",
      "var el=document.getElementById('submission_id');",
      "if(el){el.style.border=bad?'2px solid #dc3545':'';}});",
      # Selecting a new file clears the previous result, so stale messages from an
      # earlier submission never linger. Fires on selection. A file over the upload
      # limit does not get here: the guard below stops it first (it is not a new
      # file, it is refused, and what is on screen stays).
      "document.addEventListener('change',function(e){",
      "if(e.target&&e.target.id==='file')",
      "Shiny.setInputValue('file_changed',Date.now(),{priority:'event'});});",
      # A throttled activity signal (sent at most once a minute), so the server
      # can tell a submitter who is still there from an abandoned tab and does
      # not free the results of the former.
      "var _lastAct=0;['mousemove','keydown','click','scroll'].forEach(function(ev){",
      "document.addEventListener(ev,function(){var n=Date.now();",
      "if(n-_lastAct>60000){_lastAct=n;Shiny.setInputValue('app_active',n);}},",
      "{passive:true});});",
      # When the next-step action button appears, scroll it into view. Done client-
      # side with a MutationObserver so it never depends on message timing. Smooth
      # where the browser supports it, honouring reduced-motion; a short fallback
      # guarantees the landing even where smooth scroll silently no-ops.
      "function _bringIn(el){",
      "var rm=window.matchMedia&&matchMedia('(prefers-reduced-motion: reduce)').matches;",
      "if(rm){el.scrollIntoView({block:'center'});return;}",
      "try{el.scrollIntoView({block:'center',behavior:'smooth'});}",
      "catch(e){el.scrollIntoView({block:'center'});}",
      "setTimeout(function(){var r=el.getBoundingClientRect();",
      "if(r.top<0||r.bottom>(window.innerHeight||document.documentElement.clientHeight))",
      "el.scrollIntoView({block:'center'});},700);}",
      "var _sawGen=false;new MutationObserver(function(){",
      "var b=document.getElementById('generate');",
      "if(b&&!_sawGen)_bringIn(b);",
      "_sawGen=!!b;}).observe(document.body,{childList:true,subtree:true});",
      # Tick the Progress elapsed clock client-side, so the stepper does not have
      # to re-render every second (which would restart the spinner animation). The
      # span carries the server's elapsed as data-elapsed; we anchor to it on first
      # sight and count up locally, re-anchoring whenever the server re-renders.
      "function _fmt(s){s=Math.round(s);return s<60?s+'s':",
      "Math.floor(s/60)+'m '+String(s%60).padStart(2,'0')+'s';}",
      "setInterval(function(){var el=document.querySelector('.stp-elapsed[data-elapsed]');",
      "if(!el)return;if(el._a==null){el._a=Date.now();",
      "el._b=parseFloat(el.getAttribute('data-elapsed'))||0;}",
      "el.textContent=_fmt(el._b+(Date.now()-el._a)/1000);},1000);",
      # Server-triggered scroll: the 'compare the maps' link on a decision card
      # switches to the Locations tab and then asks this handler to bring the
      # maps into view (block:start, so the maps, which sit below the list of
      # checks, land near the top). The tab panel is drawn only after the
      # switch, so the handler retries until the target exists, and falls back
      # to the tab section if the maps anchor is not there.
      "Shiny.addCustomMessageHandler('mebr_scroll_to',function(id){",
      "var rm=window.matchMedia&&matchMedia('(prefers-reduced-motion: reduce)').matches,n=0;",
      "(function go(){var el=document.getElementById(id);",
      "if(!el){if(n++<12){setTimeout(go,80);return;}el=document.getElementById('details_anchor');}",
      "if(!el)return;",
      "try{el.scrollIntoView({block:'start',behavior:rm?'auto':'smooth'});}",
      "catch(e){el.scrollIntoView({block:'start'});}})();});",
      # One delegated click handler serves all the links and buttons below, so a
      # link that appears on several cards needs no Shiny input or observer of
      # its own. Its last branch handles the class 'mebr-geo-link' (an inline
      # link to the Locations tab in the banner or the Findings tab): it
      # switches to that tab and brings the maps into view.
      "document.addEventListener('click',function(e){",
      # "Undo the conversion" can appear on several cards at once, so it is a
      # class, not an input id (duplicate ids would not bind). One delegated
      # click sets the single heights_undo_convert input (priority:event, so a
      # repeat still fires).
      "var uc=e.target.closest('.mebr-undo-convert');",
      "if(uc){e.preventDefault();if(window.Shiny&&Shiny.setInputValue){",
      "window.__mu=(window.__mu||0)+1;",
      "Shiny.setInputValue('heights_undo_convert',window.__mu,{priority:'event'});}return;}",
      # "Build the report and workbook first" is a route that every question
      # carries (.app_question_routes). As with the link above, it is a class on
      # several cards at once and sets one input, route_review_build, which runs
      # the review-only build.
      "var rb=e.target.closest('.mebr-review-build');",
      "if(rb){e.preventDefault();if(window.Shiny&&Shiny.setInputValue){",
      "window.__mrb=(window.__mrb||0)+1;",
      "Shiny.setInputValue('route_review_build',window.__mrb,{priority:'event'});}return;}",
      # "Back to the question" on the Findings tab: the Major findings question
      # in the banner, which sits above the tabs, so no tab is switched.
      "var mb=e.target.closest('.mebr-major-back');",
      "if(mb){e.preventDefault();var mq=document.getElementById('major_question');",
      "if(mq){var rm4=window.matchMedia&&matchMedia('(prefers-reduced-motion: reduce)').matches;",
      "try{mq.scrollIntoView({block:'center',behavior:rm4?'auto':'smooth'});}",
      "catch(e4){mq.scrollIntoView({block:'center'});}}return;}",
      "var tl=e.target.closest('.mebr-tab-link');",
      "if(tl){e.preventDefault();var tv=tl.getAttribute('data-tab');",
      "var n2=document.querySelector('#details_tabs a[data-value=\"'+tv+'\"],#details_tabs button[data-value=\"'+tv+'\"]');",
      "if(n2)n2.click();",
      # After switching, the handler brings an element of that tab into view: by
      # default the tab's own anchor (e.g., verify_anchor for the Review tab),
      # so a small-screen submitter is not left looking at an unchanged
      # viewport. A link can name another element to land on in data-scroll
      # (e.g., the links to the plots on the Timeseries findings tab), and the
      # handler then waits longer, because that tab draws its pictures only once
      # it is shown. Only links with the class mebr-tab-link do this, so it
      # never happens when the submitter clicks a tab directly.
      #
      # "Show me the Major findings" (class mebr-show-major) instead opens every
      # section that holds a Major finding and lands on the first one. The
      # Findings tab may be drawn only now that it is shown, and its pane
      # becomes visible only when the switch is done (a section in a hidden pane
      # cannot be scrolled to), so the handler waits for both. If the sections
      # are drawn again shortly after (a list that was out of date while
      # hidden), it opens the new ones.
      "var rm3=window.matchMedia&&matchMedia('(prefers-reduced-motion: reduce)').matches,k=0,sc3=tl.getAttribute('data-scroll'),aid=sc3||tv.toLowerCase()+'_anchor';",
      "var mj=tl.classList.contains('mebr-show-major');",
      "(function gs(){var el=mj?null:document.getElementById(aid);",
      "if(mj){var gg=document.querySelectorAll('#flags details.fgroup[data-major]');",
      "for(var q=0;q<gg.length;q++)gg[q].open=true;",
      "el=gg.length&&gg[0].getClientRects().length?gg[0]:null;}",
      "if(!el){if(k++<(mj||sc3?40:12)){setTimeout(gs,80);return;}return;}",
      "try{el.scrollIntoView({block:'start',behavior:rm3?'auto':'smooth'});}",
      "catch(e3){el.scrollIntoView({block:'start'});}",
      "if(mj)setTimeout(function(){if(!el.isConnected){k=0;gs();}},600);})();return;}",
      # Start over: show a covering overlay the instant the button is clicked (Shiny's
      # own reset observer still fires and reloads the page). No preventDefault, so the
      # click still reaches Shiny; the overlay just fills the blank before the reload.
      "var rov=e.target.closest('#reset');",
      "if(rov){var ov=document.createElement('div');ov.className='mebr-reset-ov';",
      "var cd=document.createElement('div');cd.className='mebr-reset-card';",
      "var sp=document.createElement('div');sp.className='mebr-reset-spin';",
      "var tx=document.createElement('div');tx.textContent='Starting over, please wait a moment.';",
      "cd.appendChild(sp);cd.appendChild(tx);ov.appendChild(cd);document.body.appendChild(ov);return;}",
      # 'and N more' chip toggle: reveal the hidden overflow chips, hide the link.
      "var mc=e.target.closest('.mebr-morechips-toggle');",
      "if(mc){e.preventDefault();var mo=mc.parentNode.querySelector('.mebr-morechips');",
      "if(mo)mo.style.display='inline';mc.style.display='none';return;}",
      "var t=e.target.closest('.mebr-geo-link');if(!t)return;e.preventDefault();",
      "var nav=document.querySelector('#details_tabs a[data-value=\"Geolocation\"],",
      "#details_tabs button[data-value=\"Geolocation\"]');if(nav)nav.click();",
      "var rm=window.matchMedia&&matchMedia('(prefers-reduced-motion: reduce)').matches,n=0;",
      "(function go(){var el=document.getElementById('geo_maps_anchor');",
      "if(!el){if(n++<12){setTimeout(go,80);return;}el=document.getElementById('details_anchor');}",
      "if(!el)return;try{el.scrollIntoView({block:'start',behavior:rm?'auto':'smooth'});}",
      "catch(e2){el.scrollIntoView({block:'start'});}})();});",
      # On a reload (including a back/forward-cache restore) the browser repopulates
      # the native file input's display with the previously chosen filename, but
      # Shiny's server-side input$file is empty - so the chip claims a file is loaded
      # when Check would find nothing. Clear the file input and its filename text on
      # every page show so the display matches the real (empty) state.
      "window.addEventListener('pageshow',function(){",
      "document.querySelectorAll('.shiny-input-container input[type=file]').forEach(",
      "function(f){try{f.value='';}catch(e){}var g=f.closest('.input-group');",
      "if(g){var t=g.querySelector('input[type=text].form-control');if(t)t.value='';}});});",
      # Tells the server that a file was chosen, the moment Shiny takes it.
      # Without this, the app learns about the upload only when Shiny has
      # finished it on the server, and between the browser's progress bar
      # filling and that moment nothing moves on screen (bar full, filename
      # shown). The listener is on the file input's own 'change' event, which
      # Browse and a drop have in common. The browser raises it when a file is
      # picked, and Shiny raises it (through jQuery) when it takes a dropped
      # file.
      #
      # This listener used to be on the raw drop event, so a drop that Shiny
      # never took left the button on "Receiving your file..." for 15 minutes.
      # This was seen on the first drop after opening the app, in Firefox: the
      # drop reached the page, but Shiny never sent uploadInit. The listener is
      # delegated, so it still works when the file input is re-rendered.
      "window.__mebrUploadStarted=function(){",
      "if(window.Shiny&&Shiny.setInputValue){",
      "window.__mus=(window.__mus||0)+1;",
      "Shiny.setInputValue('upload_started',window.__mus,{priority:'event'});}};",
      "jQuery(document).on('change.mebrUpload','#file',function(){",
      "if(!this.files||!this.files.length)return;",
      "window.__mebrShinyTookAt=Date.now();",
      "window.__mebrUploadStarted();",
      "window.__mebrWatchUpload();});",
      # A file over the upload limit never starts an upload. Shiny refuses it
      # itself ("Maximum upload size exceeded", a red line in its progress bar)
      # without telling the app, so the button used to wait on "Receiving your
      # file..." for the 15-minute lapse.
      #
      # This handler is bound on the file input in the page's ready callback,
      # which runs before Shiny binds its own 'change' handler (it does that a
      # tick later). So it runs first and, for a file that is too big, stops the
      # event before Shiny or the handler above sees it. That holds for a picked
      # file and for a dropped one, which Shiny raises through jQuery. The app
      # is told (upload_refused) and shows its existing message for a file that
      # is too big. The limit is the one the page states: in bytes, for all
      # files together, as Shiny counts them. The input's value is cleared so
      # the same file can be chosen again.
      "window.__mebrMaxBytes=", max_bytes_js, ";",
      "jQuery(function(){jQuery('#file').on('change.mebrGuard',function(e){",
      "var fl=this.files;if(!fl||!fl.length)return;",
      "var lim=window.__mebrMaxBytes||0,tot=0,nm=[],sz=[],i;",
      "for(i=0;i<fl.length;i++){tot+=fl[i].size;nm.push(fl[i].name);sz.push(fl[i].size);}",
      "if(!(lim>0)||tot<=lim){window.__mebrRefused=false;return;}",
      "window.__mebrRefused=true;window.__mebrShinyTookAt=Date.now();",
      "e.stopImmediatePropagation();",
      "try{this.value='';}catch(err){}",
      "if(window.Shiny&&Shiny.setInputValue)",
      "Shiny.setInputValue('upload_refused',",
      "{names:nm,sizes:sz,limit:lim,n:Date.now()},{priority:'event'});});});",
      # An upload that fails or stalls gives the button back. Shiny shows a
      # failure only as a red line in the progress bar under the file box (a
      # class of its own on the bar, set for a refused request or a failed
      # transfer), and shows nothing when a transfer simply stops. This watches
      # that bar from the moment a file is taken. The red class, or sixty
      # seconds in which the bar did not change at all, tells the app
      # (upload_failed). The bar is rewritten on every progress event, so a slow
      # upload that is still moving does not count as stalled. "Upload complete"
      # ends the watch. The file input is cleared, so the same file can be
      # chosen again, which a browser would otherwise ignore.
      #
      # The app is also told when the watch starts and when it sees "Upload
      # complete". Both messages are sent as upload_watch, with state "live" or
      # "done", and each carries the number of the upload it belongs to
      # (window.__mus, the same number upload_started carries). While the watch
      # is live, the button keeps saying "Receiving your file..." however long
      # the transfer takes, and gives up only through upload_failed. Where the
      # watch cannot start, nothing is sent and the app falls back on its long
      # safety cap.
      "(function(){var STALL=60000,timer=null,live=false,last=0,obs=null;",
      "function tell(state){if(window.Shiny&&Shiny.setInputValue)",
      "Shiny.setInputValue('upload_watch',{state:state,gen:window.__mus||0,n:Date.now()},",
      "{priority:'event'});}",
      "function stop(){live=false;if(timer){clearTimeout(timer);timer=null;}}",
      "function fail(){stop();",
      "var f=document.getElementById('file');if(f){try{f.value='';}catch(err){}}",
      "if(window.Shiny&&Shiny.setInputValue)",
      "Shiny.setInputValue('upload_failed',{n:Date.now()},{priority:'event'});}",
      "function tick(){timer=null;if(!live)return;var idle=Date.now()-last;",
      "if(idle>=STALL)fail();else timer=setTimeout(tick,STALL-idle+50);}",
      "function look(){if(!live)return;",
      "var b=document.querySelector('#file_progress .progress-bar');if(!b)return;",
      "if(b.classList.contains('progress-bar-danger')){",
      "if(window.__mebrRefused)stop();else fail();return;}",
      "if((b.textContent||'').indexOf('Upload complete')===0){stop();tell('done');return;}",
      "last=Date.now();}",
      # Without the bar to watch (a Shiny that draws it differently) nothing is
      # watched: a stall cannot be told from a slow transfer then.
      "window.__mebrWatchUpload=function(){",
      "var p=document.getElementById('file_progress');",
      "if(!p||!window.MutationObserver)return;",
      "if(!obs){obs=new MutationObserver(look);",
      "obs.observe(p,{subtree:true,childList:true,characterData:true,attributes:true});}",
      "live=true;last=Date.now();if(!timer)timer=setTimeout(tick,STALL);tell('live');};",
      "jQuery(document).on('shiny:disconnected',stop);})();",
      # Hand dropped files to Shiny the way its own drop code does: put them on the
      # file input and raise 'change', which starts the upload.
      "window.__mebrGiveFiles=function(files){",
      "var el=document.getElementById('file');if(!el||!files.length)return;",
      "try{var d=new DataTransfer();files.forEach(function(f){d.items.add(f);});",
      "el.files=d.files;}catch(err){return;}",
      "jQuery(el).trigger('change');};",
      # The whole sidebar takes a drop, not only Shiny's box: a drop beside the
      # box (the progress strip under it, the heading) is handed to Shiny here. A
      # drop on the box is Shiny's own; if Shiny has not taken it within a second
      # (the lost first drop), it is handed over here too. Capture phase, so this
      # runs before anything can stop the event.
      "document.addEventListener('drop',function(e){",
      "var dt=e.dataTransfer;",
      "if(!dt||!dt.files||!dt.files.length)return;",
      "var t=e.target;if(!t||!t.closest||!t.closest('aside.sidebar'))return;",
      "var files=Array.prototype.slice.call(dt.files);",
      "var at=Date.now(),g=t.closest('div.input-group');",
      "if(!(g&&g.querySelector('#file'))){e.preventDefault();",
      "window.__mebrGiveFiles(files);return;}",
      "setTimeout(function(){",
      "if((window.__mebrShinyTookAt||0)<at)window.__mebrGiveFiles(files);},1000);",
      "},true);",
      # Two client-side listeners for the height cards follow. The first folds a
      # card's evidence away once the card is confirmed, and unfolds it if the
      # answer changes. A card with nothing to fix is confirmed with a checkbox
      # (verify_hconf_<j>); one with a fix is answered with a radio button
      # (verify_hpick_<j>) and counts as confirmed when it reads keep. The
      # second filters the scrollable height tables: a search box with the class
      # 'mebr-htsearch' hides the rows that do not match in its own
      # '.mebr-htwrap'. One delegated listener covers every such table.
      #
      # Both are client-side on purpose: making the server react to a tick would
      # re-render the cards output, and Shiny restores a re-rendered checkbox's
      # stale value, wiping every tick on the tab.
      "document.addEventListener('change',function(e){",
      "var b=e.target,done;if(!b||!b.closest)return;",
      "if(b.type==='checkbox'&&b.id&&b.id.indexOf('verify_hconf_')===0)done=b.checked;",
      "else if(b.type==='radio'&&b.name&&b.name.indexOf('verify_hpick_')===0)",
      "done=b.checked&&b.value==='keep';else return;",
      "var card=b.closest('.mebr-hcard');if(!card)return;",
      "card.classList.toggle('mebr-hcard-done',done);});",
      "document.addEventListener('input',function(e){",
      "var inp=e.target;if(!inp.classList||!inp.classList.contains('mebr-htsearch'))return;",
      "var wrap=inp.closest('.mebr-htwrap');if(!wrap)return;",
      "var tbl=wrap.querySelector('table');if(!tbl||!tbl.tBodies.length)return;",
      "var q=inp.value.toLowerCase(),rows=tbl.tBodies[0].rows,shown=0;",
      "for(var i=0;i<rows.length;i++){var r=rows[i];",
      "var ok=r.textContent.toLowerCase().indexOf(q)>-1;",
      "r.style.display=ok?'':'none';if(ok)shown++;}",
      "var e0=wrap.querySelector('.mebr-htsearch-empty');",
      "if(e0)e0.style.display=shown?'none':'';});"
    ))),

    # --- results: verdict banner (hero), progress, then tabbed detail ---
    shiny::uiOutput("verdict_banner"),
    # Progress and Details stay hidden on first use (they would only show empty
    # shells) and appear once a check is running, finished, or errored.
    shiny::conditionalPanel(
      condition = "output.has_activity",
      # No "Progress" / "Details" card titles: the stepper and the tab bar are
      # self-evident, and dropping the two header rows pulls the actionable
      # Details
      # up closer to the verdict banner. The id progress_anchor marks the top of
      # the
      # progress card. No scroll targets it at present: a re-check after Apply
      # does not scroll to the stepper.
      shiny::tags$div(id = "progress_anchor"),
      bslib::card(shiny::uiOutput("progress"),
        # The raw run log stays a development aid, not submitter-facing: the
        # pipeline still emits it (and it rides along in the error report), but the
        # app hides the disclosure unless show_run_log is on. A static disclosure
        # whose open state survives the stepper's re-renders; only the inner text
        # (run_log) updates as the run progresses.
        if (isTRUE(show_run_log))
          shiny::conditionalPanel(
            condition = "output.has_log",
            shiny::tags$details(class = "mt-2",
              shiny::tags$summary(class = "small text-muted", "Show technical details"),
              shiny::verbatimTextOutput("run_log")))),
      # The detail tabs sit in their own card, without a header. The id marks
      # the top of the card. A scroll whose target is not there falls back to
      # it, e.g., the "compare the maps" scroll from a decision card when the
      # maps are not drawn. The link to the Timeseries findings tab also lands
      # there, unless it names another element.
      shiny::div(id = "details_anchor",
      bslib::card(
        bslib::navset_tab(
          id = "details_tabs",
          # The line back to the Major findings question sits above the findings,
          # in its own output (see output$major_note).
          bslib::nav_panel("Findings", shiny::uiOutput("major_note"),
                           shiny::uiOutput("flags")),
          # "Your file" (R/app_your_file.R): the submitter's sheets with the rows
          # of each finding marked. NULL, and so no tab, when the switch is off.
          if (.yf_enabled()) .yf_nav_panel(),
          bslib::nav_panel(
            # A live count badge on the tab itself draws the eye to Review
            # whenever something is waiting there, independent of the banner.
            # The displayed title is "Review"; the internal value stays
            # "Verify", so nav_select(), the tab-link handlers and the
            # verify_anchor and verify_* ids keep working.
            title = shiny::span("Review",
              shiny::uiOutput("verify_tab_badge", inline = TRUE)),
            value = "Verify",
            shiny::uiOutput("verify_checklist"),
            shiny::uiOutput("verify_cards"),
            shiny::uiOutput("verify_footer")),
          bslib::nav_panel(
            # A matching count badge (see verify_tab_badge) draws the eye to the
            # Locations tab when a map-based coordinate decision is waiting
            # there. The displayed title is "Locations"; the value stays
            # "Geolocation", as Review keeps "Verify", so nav_select() and the
            # tab links still work.
            title = shiny::span("Locations",
              shiny::uiOutput("geo_tab_badge", inline = TRUE)),
            value = "Geolocation",
            shiny::uiOutput("geo_panel")),
          bslib::nav_panel("Visual overview", shiny::uiOutput("plots_gallery")),
          # The tab is displayed as "Timeseries findings" because "flag" is not
          # a word the submitter is given. Its value keeps the tab's old name.
          bslib::nav_panel("Timeseries findings", shiny::uiOutput("timeseries_panel"),
                           value = .APP_TS_TAB_VALUE),
          bslib::nav_panel("Data tables", shiny::uiOutput("tables_panel"))
        )
      ))
    ),
    # Persistent privacy reassurance, always at the foot of the page.
    shiny::tags$footer(class = "app-footer",
      shiny::tags$hr(class = "app-footer-sep"),
      shiny::tags$p(class = "app-footer-note",
        shiny::icon("lock"),
        # This stays true because of onSessionEnded in app_server, including
        # after a worker crash or kill. The text names no server location,
        # because the app can run anywhere.
        paste("Your files stay on our server only while you use this page and",
              "are deleted when you close it.")),
      # Feedback / help: a plain mailto (no backend needed), with the address
      # written out so it can be copied when no mail program is set up.
      # One span holding one HTML string: the note is a flex row, so loose text
      # and a bare link would each become a flex item with a gap between them,
      # and the closing period would drift away from the address.
      shiny::tags$p(class = "app-footer-note",
        shiny::icon("comment-dots"),
        shiny::span(shiny::HTML(sprintf(paste(
          "Feedback, a question, or a feature request? Email the MDB team at",
          '<a href="%s">%s</a>.'),
          htmltools::htmlEscape(.app_mailto(contact,
                                            subject = "MDB submission app - feedback"),
                                attribute = TRUE),
          htmltools::htmlEscape(contact))))),
      # Version stamp, so a submitter or host always knows which build they are on.
      shiny::tags$p(class = "app-footer-note",
        sprintf("MDB submission check v%s",
                as.character(utils::packageVersion("mebr")))))
  )
}

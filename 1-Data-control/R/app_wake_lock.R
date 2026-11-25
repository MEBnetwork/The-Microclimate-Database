# =============================================================================
# app_wake_lock.R
# "Keep my screen on": a switch at the foot of the sidebar that asks the browser
# not to turn the screen off while the page is open (using the Screen Wake Lock
# API). Without this switch, a laptop screen went off after 3 minutes and into
# standby after 10 during a long check, and the app lost the session and every
# check running in parallel. The submitter chooses: nothing is switched on
# automatically.
#
# All of it is in the browser: no Shiny input is read on the server.
#   - Off by default. The choice is kept in localStorage (every read and write
#     inside try/catch, so a private window or blocked site data only means the
#     switch starts off).
#   - The browser lets the lock go whenever the tab is hidden, so it is asked for
#     again on 'visibilitychange' when the page is visible and the switch is on.
#   - A browser without navigator.wakeLock (or a page that is not a secure
#     context, where the API is missing) never sees the switch: the wrapper is
#     rendered hidden and shown by the script only when the API is there.
#   - A refused request (power saver, a policy) turns the switch back off
#     quietly, and the off is remembered like the submitter's own choice.
#   - The lock is released when the server connection is lost, so the "Session
#     ended" card does not keep a dead page awake.
# =============================================================================

# The label of the switch and its help line.
.APP_WAKE_LABEL <- "Keep my screen on"
.APP_WAKE_HELP  <- paste(
  "Keeps your screen from turning off while this page is open, so a long check",
  "is not interrupted.")

#' The switch and its help line, for the foot of the sidebar. Hidden until the
#' script finds the wake lock in the browser.
#' @noRd
.app_wake_switch <- function() {
  shiny::div(id = "mebr-wake", hidden = NA,
    bslib::input_switch("keep_awake", .APP_WAKE_LABEL, value = FALSE),
    shiny::helpText(.APP_WAKE_HELP))
}

#' The switch's own style and script, one `<style>` and one `<script>`.
#' @noRd
.app_wake_assets <- function() {
  shiny::tagList(
    shiny::tags$style(shiny::HTML(paste(
      "#mebr-wake{margin:.15rem 0 0;}",
      "#mebr-wake .form-switch{margin-bottom:.15rem;}",
      "#mebr-wake .help-block{display:block;font-size:.8rem;line-height:1.35;}",
      sep = "\n"))),
    shiny::tags$script(shiny::HTML(paste0(
      "(function(){",
      "var KEY='mebr_keep_awake',lock=null,asking=false,ended=false;",
      "function box(){return document.getElementById('mebr-wake');}",
      "function sw(){return document.getElementById('keep_awake');}",
      "function want(){var s=sw();return !!(s&&s.checked);}",
      "function saved(){try{return window.localStorage.getItem(KEY)==='1';}",
      "catch(e){return false;}}",
      "function save(on){try{window.localStorage.setItem(KEY,on?'1':'0');}catch(e){}}",
      "function show(on){var s=sw();if(s)s.checked=on;}",
      "function drop(l){if(!l)return;try{var p=l.release();",
      "if(p&&p.catch)p.catch(function(){});}catch(e){}}",
      "function release(){var l=lock;lock=null;drop(l);}",
      # Asks for the lock when the switch is on and the page is visible. The
      # browser refuses a request from a hidden page anyway, and that refusal
      # must not be taken as the submitter turning the switch off. So the
      # request waits until the page is visible again ('visibilitychange'
      # below).
      "function ask(){",
      "if(lock&&lock.released)lock=null;",
      "if(lock||asking||ended||!want())return;",
      "if(document.visibilityState!=='visible')return;",
      "asking=true;",
      "navigator.wakeLock.request('screen').then(function(l){",
      "asking=false;",
      "if(ended||!want()){drop(l);return;}",
      "lock=l;",
      "l.addEventListener('release',function(){if(lock===l)lock=null;});",
      "}).catch(function(){asking=false;show(false);save(false);});}",
      "function init(){",
      "var b=box(),s=sw();",
      "if(!b||!s||!navigator.wakeLock||typeof navigator.wakeLock.request!=='function')return;",
      "b.hidden=false;",
      "if(saved()){show(true);ask();}",
      "s.addEventListener('change',function(){save(s.checked);",
      "if(s.checked)ask();else release();});",
      "document.addEventListener('visibilitychange',function(){",
      "if(document.visibilityState==='visible')ask();});",
      "if(window.jQuery)jQuery(document).on('shiny:disconnected',function(){",
      "ended=true;release();});}",
      "if(document.readyState==='loading')",
      "document.addEventListener('DOMContentLoaded',init);else init();",
      "})();"
    ))))
}

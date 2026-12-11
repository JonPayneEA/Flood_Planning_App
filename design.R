# =============================================================================
# design.R
# The design system and the page shell for the Flood Intelligence Tool.
#
# WHAT THIS IS. A small design system after the GOV.UK Design System: Arial, the GOV.UK
# type scale and spacing, plain links, square form controls with a heavy border, the yellow
# focus state, flat buttons, tables with hairlines, inset text for notices, and a page that
# is mostly white with generous space. The BRAND is kept: the navy and sky blues and the
# house-on-waves mark in the masthead. The FGS risk colours are never touched here; they
# carry a fixed meaning and stay in the data (see theme.R).
#
# WHAT IT IS NOT. A rewrite. theme.R still holds the palette and the chart theme, and the
# rules in app_ui.R still style the components. design_css() is added AFTER them, so it
# overrides them one component at a time, and a component it does not mention keeps its
# old look.
#
# THE SHELL. A navy masthead (mark, name, data age, copy link, pipeline health), then a
# service navigation of six sections, then, for a section with several views, a sub
# navigation. The views are the same tabPanels as before: Shiny's own tab strip is hidden and the
# links click the hidden tabs, so every observer that reads input$main_tabs, bookmarking
# and the tests carry on unchanged. APP_SECTIONS is the one list of what sits where.
#
# COLOURS AND TYPE are tokens at the top of design_css(); change them there. The contrast
# of every pair is checked in tests/testthat/test-design.R.
# =============================================================================

# GOV.UK colours, with the brand navy and sky from theme.R on top. Text colours are
# checked against their backgrounds in test-design.R.
GOV_COLOURS <- list(
  text        = "#0B0C0C",   # body text
  secondary   = "#505A5F",   # secondary text, hints, captions
  border      = "#B1B4B6",   # borders and hairlines
  grey        = "#F3F2F1",   # light grey bands and panels
  grey_hover  = "#DBDAD9",   # secondary button on hover
  link        = "#1D70B8",   # links
  link_hover  = "#003078",
  focus       = "#FFDD00",   # the focus state
  error       = "#D4351C",
  success     = "#00703C",
  white       = "#FFFFFF"
)

# Contrast pairs that must hold (foreground, background, minimum ratio). test-design.R checks them.
DESIGN_CONTRAST_PAIRS <- list(
  list("text",      "white",  7),
  list("text",      "grey",   7),
  list("secondary", "white",  4.5),
  list("secondary", "grey",   4.5),
  list("link",      "white",  4.5),
  list("link",      "grey",   4.5),
  list("link_hover", "white", 7),
  list("error",     "white",  4.5),
  list("success",   "white",  4.5),
  list("text",      "focus",  7)
)

# Which view sits in which section. A view is the value of a tabPanel in the hidden main_tabs
# tabset, and `label` is what the navigation shows. Order is the order shown. Every value here
# must be a real tab, and every tab must be here (tests/testthat/test-design.R checks both).
# Views listed in `demo` appear only in demonstration mode.
APP_SECTIONS <- list(
  list(id = "now", label = "Current Situation",
       intro = "What is happening now, from the latest statement and the latest observations.",
       views = list(list(value = "Overview",         label = "Overview"),
                    list(value = "My watchlist",     label = "My watchlist"),
                    list(value = "Rapid Flood Guidance", label = "Rapid Flood Guidance"),
                    list(value = "Constituency situation", label = "Constituency Situation", group = "By geography"),
                    list(value = "Compare constituencies", label = "Compare constituencies", group = "By geography"),
                    list(value = "LRF Situation",    label = "LRF Situation", group = "By geography"),
                    list(value = "Local authorities", label = "Local authorities", group = "By geography"),
                    list(value = "Sites at risk",    label = "Critical sites at risk"),
                    list(value = "River and Tidal Levels", label = "River and Tidal Levels"),
                    list(value = "Target Area Summary", label = "Target Area Summary"))),
  list(id = "local", label = "Local exposure",
       intro = "Who and what is exposed to flooding, and how often warnings have been issued, by Target Area, LRF, local authority, constituency and EA area. All of it is built from the flood warning and flood alert areas.",
       views = list(list(value = "Warning areas", label = "All Target Areas", group = "Target Areas"),
                    list(value = "Target Area", label = "Target Area detail", group = "Target Areas"),
                    list(value = "Warning history", label = "Warning history", group = "Target Areas"),
                    list(value = "Frequently warned", label = "Frequently warned areas", group = "Target Areas"),
                    list(value = "LRF exposure", label = "Exposure", group = "LRFs"),
                    list(value = "LRF history", label = "Warning history", group = "LRFs"),
                    list(value = "Local authority exposure", label = "Exposure", group = "Local authorities"),
                    list(value = "Local authority history", label = "Warning history", group = "Local authorities"),
                    list(value = "Constituency exposure", label = "Exposure", group = "Constituencies"),
                    list(value = "Constituency history", label = "Warning history", group = "Constituencies"),
                    list(value = "EA area exposure", label = "Exposure", group = "EA areas"),
                    list(value = "EA Area history", label = "Warning history", group = "EA areas"))),
  list(id = "observed", label = "Observed",
       intro = "What the Environment Agency's gauges are recording.",
       views = list(list(value = "Gauge value", label = "Gauge value"),
                    list(value = "Rain gauges",  label = "Rain gauges"),
                    list(value = "Hydrometrics", label = "River levels and flows"))),
  list(id = "record", label = "Forecast record",
       intro = "The Flood Guidance Statement over time: earlier statements, how often each constituency was at risk, and how the forecast compared with the warnings issued.",
       views = list(list(value = "Previous forecasts", label = "Previous forecast statements"),
                    list(value = "Exposure history",  label = "Days at risk"),
                    list(value = "Warnings vs FGS",   label = "Warnings and the forecast"),
                    list(value = "Event replay", label = "Event replay"))),
  list(id = "exports", label = "Exports",
       intro = "Lists to take away: areas by constituency, MP contact details and the current briefing emails.",
       views = list(list(value = "Exports", label = "Exports"))),
  list(id = "help", label = "About the data",
       intro = "How the figures are made, how fresh the data is, where coverage is thin, and what is planned.",
       views = list(list(value = "Guide",   label = "Guide"),
                    list(value = "Data health", label = "Data health"),
                    list(value = "Coverage gaps", label = "Coverage gaps"),
                    list(value = "Economics research", label = "Economics research", poc = TRUE),
                    list(value = "Planned", label = "Planned"),
                    list(value = "MP audit log",  label = "MP audit log",  demo = TRUE),
                    list(value = "Style guide",   label = "Style guide",   demo = TRUE)))
)

# The sections with the demonstration-only views dropped when not in demonstration mode, and the proof-of-concept views dropped when those features are off.
app_sections <- function(demo = FALSE, poc = TRUE) {
  lapply(APP_SECTIONS, function(s) {
    s$views <- Filter(function(v) (isTRUE(demo) || !isTRUE(v$demo)) && (isTRUE(poc) || !isTRUE(v$poc)), s$views)
    s
  })
}

# Every tab value the shell knows, in order.
app_view_values <- function(demo = FALSE, poc = TRUE) {
  unlist(lapply(app_sections(demo, poc), function(s) vapply(s$views, function(v) v$value, character(1))))
}

# The CSS. Tokens are written {{name}} and filled from GOV_COLOURS and APP_PALETTE, so a colour is changed in one place.
design_css <- function() {
  css <- r"---(
/* ===== Design system: tokens ============================================== */
:root {
  --gov-text: {{text}}; --gov-secondary: {{secondary}}; --gov-border: {{border}}; --gov-grey: {{grey}};
  --gov-grey-hover: {{grey_hover}}; --gov-link: {{link}}; --gov-link-hover: {{link_hover}};
  --gov-focus: {{focus}}; --gov-error: {{error}}; --gov-success: {{success}};
  --gov-container: 1760px; --gov-gutter: 30px;
  --sp-1: 5px; --sp-2: 10px; --sp-3: 15px; --sp-4: 20px; --sp-5: 25px; --sp-6: 30px; --sp-7: 40px; --sp-8: 50px; --sp-9: 60px;
}

/* ===== Base: type, links, focus =========================================== */
html { font-size: 100%; }
body {
  background: #FFFFFF; color: var(--gov-text);
  font-family: Arial, 'Helvetica Neue', Helvetica, sans-serif;
  font-size: 19px; line-height: 1.3158; -webkit-font-smoothing: antialiased;
}
@media (max-width: 40.0525em) { body { font-size: 16px; line-height: 1.25; } }
h1, h2, h3, h4, h5, h6 { color: var(--gov-text); font-weight: 700; margin-top: 0; }
h1, .app-title { font-size: 36px; line-height: 1.1111; margin-bottom: var(--sp-6); letter-spacing: 0; }
h2 { font-size: 24px; line-height: 1.25; margin-bottom: var(--sp-4); }
h3 { font-size: 19px; line-height: 1.3158; margin-bottom: var(--sp-3); }
h4, h5, h6 { font-size: 16px; line-height: 1.25; margin-bottom: var(--sp-2); }
@media (max-width: 40.0525em) { h1, .app-title { font-size: 27px; } h2 { font-size: 21px; } }
p { margin-top: 0; margin-bottom: var(--sp-4); }
.app-lead { font-size: 24px; line-height: 1.25; margin-bottom: var(--sp-6); max-width: 60em; }
@media (max-width: 40.0525em) { .app-lead { font-size: 19px; } }
.text-muted, .app-caption, small, .small { color: var(--gov-secondary) !important; }
.app-caption { font-size: 16px; }
small, .small { font-size: 16px; }

a { color: var(--gov-link); text-decoration: underline; text-decoration-thickness: max(1px, .0625rem); text-underline-offset: .1578em; }
a:hover { color: var(--gov-link-hover); text-decoration-thickness: max(3px, .1875rem, .12em); }
a:focus-visible {
  outline: 3px solid transparent; color: #0B0C0C !important; background-color: var(--gov-focus);
  box-shadow: 0 -2px var(--gov-focus), 0 4px var(--gov-text); text-decoration: none;
}
:focus-visible { outline: 3px solid var(--gov-focus); outline-offset: 0; box-shadow: inset 0 0 0 2px var(--gov-text); }
@media (prefers-reduced-motion: reduce) { * { animation-duration: .01ms !important; transition-duration: .01ms !important; } }

.skip-link { position: absolute; left: -9999px; top: 0; z-index: 3000; padding: var(--sp-2) var(--sp-3); background: var(--gov-focus); color: var(--gov-text); font-weight: 700; }
.skip-link:focus { left: 0; }

/* ===== Shell: masthead, navigation, main, footer ========================== */
body > .container-fluid { padding-left: 0; padding-right: 0; }
.app-container { max-width: var(--gov-container); margin: 0 auto; padding: 0 var(--gov-gutter); }
@media (max-width: 40.0525em) { .app-container { padding: 0 var(--sp-3); } }

.app-masthead { background: {{navy}}; color: #FFFFFF; border-bottom: 6px solid {{sky}}; }
.app-masthead .masthead-inner { display: flex; align-items: center; justify-content: space-between; gap: var(--sp-4); flex-wrap: wrap; padding-top: var(--sp-3); padding-bottom: var(--sp-3); }
.masthead-brand { display: flex; align-items: center; gap: var(--sp-3); color: #FFFFFF; text-decoration: none; }
.masthead-brand:hover { color: #FFFFFF; text-decoration: none; }
.masthead-brand:focus, .masthead-brand:focus-visible { color: var(--gov-text); }
.masthead-brand .brand-mark { height: 46px; margin: 0; }
.masthead-brand .nfws-logo { height: 66px; width: auto; flex: 0 0 auto; }
@media (max-width: 40.0525em) { .masthead-brand .nfws-logo { height: 44px; } }
.masthead-name { font-size: 30px; line-height: 1.0; font-weight: 700; margin: 0; color: inherit; }
.masthead-name .hl { color: {{cyan}}; }
.masthead-brand:focus .masthead-name .hl { color: inherit; }
.masthead-sub { font-size: 16px; color: {{ice}}; margin-top: 3px; }
.masthead-meta { display: flex; align-items: center; gap: var(--sp-3); font-size: 16px; flex-wrap: wrap; }
.masthead-meta .asof { color: #FFFFFF; font-size: 16px; }
.masthead-meta .btn-outline-secondary { background: transparent; color: #FFFFFF; border: 2px solid #FFFFFF; box-shadow: none; }
.masthead-meta .btn-outline-secondary:hover { background: #FFFFFF; color: {{navy}}; }
@media (max-width: 40.0525em) { .masthead-name { font-size: 22px; } .masthead-sub { display: none; } }

.app-nav { background: #FFFFFF; border-bottom: 1px solid var(--gov-border); }
.app-nav ul, .app-subnav ul { list-style: none; margin: 0; padding: 0; display: flex; flex-wrap: wrap; gap: 0 var(--sp-6); }
.app-nav a { display: block; padding: var(--sp-3) 0 11px; font-size: 19px; font-weight: 400; color: var(--gov-text); text-decoration: none; border-bottom: 4px solid transparent; }
.app-nav a:hover { color: var(--gov-link-hover); border-bottom-color: var(--gov-border); }
.app-nav a[aria-current='page'] { font-weight: 700; border-bottom-color: {{navy}}; }
.app-nav a:focus, .app-nav a:focus-visible { border-bottom-color: var(--gov-text); }
@media (max-width: 40.0525em) { .app-nav ul { flex-direction: column; } .app-nav a { padding: var(--sp-2) 0; border-bottom: 0; border-left: 4px solid transparent; padding-left: var(--sp-2); } .app-nav a[aria-current='page'] { border-left-color: {{navy}}; } }

.app-subnav { background: var(--gov-grey); border-bottom: 1px solid var(--gov-border); }
.app-subnav[hidden], .app-subnav ul[hidden] { display: none; }
.app-subnav a { display: block; padding: var(--sp-2) 0; font-size: 16px; }
.app-subnav a[aria-current='page'] { color: var(--gov-text); font-weight: 700; text-decoration: none; border-bottom: 3px solid {{navy}}; padding-bottom: 7px; }
.app-subnav .section-intro { font-size: 16px; color: var(--gov-secondary); padding: var(--sp-2) 0; margin: 0; flex-basis: 100%; }

.app-context { background: #FFFFFF; padding-top: var(--sp-3); }
.app-main { padding-top: var(--sp-6); padding-bottom: var(--sp-9); }
ul#main_tabs, ul#main_tabs.nav { display: none !important; }                       /* the shell's own navigation replaces Shiny's tab strip */
ul#main_tabs + .tab-content { padding: 0; }

.app-footer { margin-top: var(--sp-9); background: var(--gov-grey); border-top: 1px solid var(--gov-border); padding: var(--sp-6) 0 var(--sp-7); font-size: 16px; }
.app-footer p { margin-bottom: var(--sp-2); }
.app-footer ul { list-style: none; padding: 0; margin: 0 0 var(--sp-4); display: flex; flex-wrap: wrap; gap: var(--sp-2) var(--sp-5); }
.app-footer .licence { color: var(--gov-secondary); }

/* The demonstration ribbon becomes a phase banner. */
.demo-ribbon { background: var(--gov-grey); color: var(--gov-text); text-transform: none; letter-spacing: 0; font-size: 16px; font-weight: 400; text-align: left; padding: var(--sp-2) var(--gov-gutter); margin: 0; border-bottom: 1px solid var(--gov-border); }
.demo-ribbon::before { content: 'Demonstration'; background: {{navy}}; color: #FFFFFF; font-weight: 700; text-transform: uppercase; font-size: 14px; letter-spacing: .03em; padding: 2px 8px; margin-right: var(--sp-3); }
.demo-controls { background: var(--gov-grey); border-bottom: 1px solid var(--gov-border); font-size: 16px; padding-left: var(--gov-gutter); padding-right: var(--gov-gutter); }

/* ===== Components ========================================================= */
/* Form controls: square, a 2px dark border, and the yellow focus. */
label, .control-label { font-size: 16px; font-weight: 700; color: var(--gov-text); margin-bottom: var(--sp-1); }
.form-control, .form-select, .selectize-input, .selectize-control.single .selectize-input {
  border: 2px solid var(--gov-text); border-radius: 0; box-shadow: none; font-size: 16px; min-height: 40px; color: var(--gov-text); background-color: #FFFFFF;
}
.selectize-input.focus, .form-control:focus, .form-select:focus { border-color: var(--gov-text); box-shadow: inset 0 0 0 2px var(--gov-text); outline: 3px solid var(--gov-focus); outline-offset: 0; }
.selectize-dropdown { border: 2px solid var(--gov-text); border-radius: 0; font-size: 16px; }
.selectize-dropdown .active { background: {{navy}}; color: #FFFFFF; }
.selectize-control.multi .selectize-input > div { border-radius: 0; background: var(--gov-grey); color: var(--gov-text); border: 1px solid var(--gov-border); }

/* Buttons: flat, with a bar underneath. */
.btn { border-radius: 0; font-size: 16px; font-weight: 400; min-height: 40px; padding: 8px 10px 7px; line-height: 1.25; }
.btn-primary { background: {{navy}}; border-color: {{navy}}; color: #FFFFFF; box-shadow: 0 2px 0 {{navy_deep}}; }
.btn-primary:hover { background: {{navy_deep}}; border-color: {{navy_deep}}; }
.btn-outline-secondary { background: var(--gov-grey); color: var(--gov-text); border: 2px solid transparent; box-shadow: 0 2px 0 #929191; }
.btn-outline-secondary:hover { background: var(--gov-grey-hover); color: var(--gov-text); border-color: transparent; }
.btn:focus-visible { outline: 3px solid var(--gov-focus); box-shadow: 0 2px 0 var(--gov-text); background-color: var(--gov-focus); color: #0B0C0C !important; }

/* Tables: a hairline under each row, a heavier rule under the header, no boxes. */
table.dataTable, .table, .ov-table { font-size: 16px; border-collapse: collapse; }
table.dataTable thead th, .table thead th, .ov-table th { font-weight: 700; color: var(--gov-text); border-bottom: 2px solid var(--gov-text); padding: var(--sp-2) var(--sp-4) var(--sp-2) 0; }
table.dataTable tbody td, .table tbody td, .ov-table td { padding: var(--sp-2) var(--sp-4) var(--sp-2) 0; border-bottom: 1px solid var(--gov-border); }
table.dataTable.stripe tbody tr.odd, table.dataTable.stripe > tbody > tr.odd > * { background: transparent; box-shadow: none; }
.dataTables_wrapper { font-size: 16px; }

/* Panels: no boxes. A heading and space do the grouping. */
.ov-panel, .panel-section { background: transparent; border: 0; padding: 0; }
.ov-panel h6, .panel-h { font-size: 19px; font-weight: 700; text-transform: none; letter-spacing: 0; color: var(--gov-text); border-bottom: 0; margin: 0 0 var(--sp-3); padding: 0; }
.ov-day { background: var(--gov-grey); border: 0; border-radius: 0; }

/* Key figures: a rule on top, a large number, a plain label. */
div.stat-card { background: transparent; border: 0; border-top: 5px solid {{navy}}; border-radius: 0; padding: var(--sp-3) 0 0; text-align: left; }
div.stat-card .stat-num { font-size: 36px; font-weight: 700; line-height: 1.1; color: var(--gov-text); }
div.stat-card .stat-num.accent { color: {{navy}}; }
div.stat-card .stat-label { font-size: 16px; text-transform: none; letter-spacing: 0; color: var(--gov-secondary); margin-top: var(--sp-1); }

/* Notices: inset text, with a coloured bar. The risk-coloured cards keep the bar colour they set inline. */
.ov-headline { background: transparent; border: 0; border-left: 10px solid {{navy}}; border-radius: 0; padding: var(--sp-1) 0 var(--sp-1) var(--sp-4); margin-bottom: var(--sp-6); }
.ov-headline .ov-kicker { font-size: 16px; text-transform: none; letter-spacing: 0; color: var(--gov-secondary); }
.ov-headline .ov-text { font-size: 24px; line-height: 1.25; margin-top: var(--sp-1); }
.quiet-notice, .gaps-banner { background: var(--gov-grey); border: 0; border-left: 5px solid {{navy}}; border-radius: 0; font-size: 16px; padding: var(--sp-3) var(--sp-4); }
.stale-banner { border-radius: 0; font-size: 16px; }
.headline-notice, .source-info-card, .changes-strip, .briefing-body, .empty-state { background: var(--gov-grey); border-radius: 0; border-top: 0; border-right: 0; border-bottom: 0; }
.briefing-body, .empty-state { border-left: 0; }
.empty-state { border: 0; color: var(--gov-secondary); }
.source-info-label, .changes-strip .chg-group td, .legend-row { text-transform: none; letter-spacing: 0; font-size: 16px; }
.shiny-sidebar { background: var(--gov-grey); }
/* The nation filter sits in the masthead: a label and a compact control on one line. */
.masthead-right { flex: 1 1 0; min-width: 0; display: flex; flex-direction: column; align-items: flex-end; gap: var(--sp-2); }
.masthead-right .masthead-meta { justify-content: flex-end; gap: var(--sp-2); }
.masthead-right .masthead-meta .asof, .masthead-right .masthead-meta .asof * { font-size: 14px; }
@media (min-width: 64em) { .masthead-right .masthead-meta { flex-wrap: nowrap; } .masthead-right .btn, .masthead-right .health-badge { white-space: nowrap; } }
@media (max-width: 90em) { .masthead-sub { display: none; } }
@media (min-width: 64em) { .app-masthead .masthead-inner { flex-wrap: nowrap; } .masthead-brand { flex: 0 0 auto; } }
@media (max-width: 40.0525em) { .masthead-right { align-items: flex-start; flex-basis: 100%; } }
.masthead-filter .nation-strip { display: flex; align-items: center; gap: var(--sp-3); padding: 0; flex-wrap: wrap; }
.masthead-filter .form-group { display: flex; align-items: center; gap: var(--sp-3); margin: 0; }
.masthead-filter label { color: #FFFFFF; margin: 0; white-space: nowrap; font-size: 16px; }
.masthead-filter .selectize-input { min-height: 36px; padding-top: 4px; padding-bottom: 4px; }

/* ---- Compact shell (v2): a 60px masthead, pill sub navigation with a menu for grouped views, quieter lead and data-age lines ---- */
.app-masthead { border-bottom-width: 4px; }
.app-masthead .masthead-inner { padding-top: 6px; padding-bottom: 6px; flex-wrap: nowrap; }
.masthead-brand .nfws-logo { height: 42px; }
.masthead-name { font-size: 22px; }
.masthead-sub { display: none; }
.masthead-right { flex-direction: row; align-items: center; justify-content: flex-end; gap: var(--sp-4); flex-wrap: wrap; }
.masthead-right .masthead-meta { flex-wrap: nowrap; }
.masthead-right .masthead-meta .asof, .masthead-right .masthead-meta .asof * { font-size: 13px; line-height: 1.2; color: {{ice}}; white-space: normal; }
.masthead-right .masthead-meta .asof { max-width: 150px; }
@media (min-width: 64em) { .masthead-right { flex-wrap: nowrap; } }
.masthead-meta .btn { padding: 4px 10px; font-size: 14px; }
.masthead-filter label { font-size: 14px; }
.masthead-filter .form-group { gap: var(--sp-2); }
@media (max-width: 64em) { .app-masthead .masthead-inner { flex-wrap: wrap; } }
.app-nav a { padding: 10px 0 7px; font-size: 18px; }
.app-subnav { background: #FFFFFF; }
.app-subnav .section-intro { display: none; }
.app-subnav ul { gap: var(--sp-1); padding: var(--sp-2) 0; align-items: center; }
.app-subnav a, .app-subnav .nav-group-btn { display: inline-block; padding: 6px 14px; border-radius: 18px; border: 1px solid transparent; font-size: 16px; line-height: 1.3; text-decoration: none; color: var(--gov-text); background: transparent; }
.app-subnav a:hover, .app-subnav .nav-group-btn:hover { background: var(--gov-grey-hover); color: var(--gov-text); }
.app-subnav a[aria-current='page'], .app-subnav .nav-group-btn[aria-current='true'] { background: {{navy}}; color: #FFFFFF; font-weight: 700; border-bottom: 1px solid transparent; padding-bottom: 6px; }
.app-subnav .nav-group { position: relative; }
.app-subnav .nav-group-btn { cursor: pointer; font-family: inherit; }
.app-subnav .nav-group-btn::after { content: ' \25BE'; font-size: 12px; }
.app-subnav .subnav-menu { position: absolute; z-index: 2000; top: 100%; left: 0; min-width: 260px; margin-top: 4px; background: #FFFFFF; border: 1px solid var(--gov-border); border-radius: 8px; box-shadow: 0 6px 18px rgba(0,0,0,.18); padding: var(--sp-1); display: flex; flex-direction: column; }
.app-subnav .subnav-menu[hidden] { display: none; }
.app-subnav .subnav-menu a { display: block; border-radius: 6px; }
.app-lead { font-size: 18px; line-height: 1.35; color: var(--gov-secondary); margin-bottom: var(--sp-5); }
.data-as-of { display: flex; flex-wrap: wrap; align-items: center; gap: 6px var(--sp-2); font-size: 13px; margin: 0 0 var(--sp-3); }
.data-as-of .dao-lead { font-size: 13px; }
.data-as-of .dao-item { font-size: 13px; margin: 0; padding: 2px 10px; border: 1px solid var(--gov-border); border-radius: 12px; background: #FFFFFF; }
.data-as-of .dao-item * { font-size: 13px; }
[data-theme="dark"] .app-subnav { background: #0D1623; }
[data-theme="dark"] .app-subnav a, [data-theme="dark"] .app-subnav .nav-group-btn { color: var(--gov-text); }
[data-theme="dark"] .app-subnav a[aria-current='page'], [data-theme="dark"] .app-subnav .nav-group-btn[aria-current='true'] { background: #1B4F8A; color: #FFFFFF; }
[data-theme="dark"] .app-subnav .subnav-menu { background: #142238; border-color: #4A5766; }
[data-theme="dark"] .data-as-of .dao-item { background: #142238; }
.filter-row { margin-bottom: var(--sp-4); }
.health-badge { border-radius: 0; font-size: 16px; }

/* Sliders and checkboxes keep the brand navy. */
.irs--shiny .irs-bar, .irs--shiny .irs-handle, .irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to { background: {{navy}}; border-color: {{navy}}; }
.form-check-input:checked { background-color: {{navy}}; border-color: {{navy}}; }

/* ===== Overview =========================================================== */
.ov-page { max-width: 100%; }
.ov-headline .ov-text { font-size: 24px; line-height: 1.25; font-weight: 700; margin: var(--sp-1) 0 var(--sp-3); }
.ov-headline .ov-risk { font-size: 19px; }
.ov-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); gap: var(--sp-6); margin-bottom: var(--sp-8); }
button.stat-btn { display: block; width: 100%; font: inherit; color: inherit; cursor: pointer; text-align: left; background: transparent; border: 0; border-top: 5px solid {{navy}}; padding: var(--sp-3) 0 var(--sp-2); }
button.stat-btn:hover { background: var(--gov-grey); }
button.stat-btn.open { background: var(--gov-grey); }
button.stat-btn .stat-num { display: block; font-size: 36px; font-weight: 700; line-height: 1.1; }
button.stat-btn .stat-label { display: block; font-size: 16px; color: var(--gov-secondary); margin-top: var(--sp-1); }
button.stat-btn .stat-hint { display: block; font-size: 16px; color: var(--gov-link); text-decoration: underline; margin-top: var(--sp-1); }
.ov-inforce-list { margin-top: var(--sp-4); overflow-x: auto; }
.ov-section { margin-bottom: var(--sp-8); }
.ov-section > h2 { margin-bottom: var(--sp-2); }
.ov-outlook { display: grid; grid-template-columns: repeat(5, 1fr); gap: var(--sp-4); }
.ov-day { background: transparent; border: 0; border-top: 2px solid var(--gov-text); border-radius: 0; padding: var(--sp-2) 0 0; text-align: left; }
.ov-day .d { font-size: 16px; font-weight: 700; color: var(--gov-text); margin-bottom: var(--sp-2); }
.ov-day .n { font-size: 16px; color: var(--gov-secondary); }
.ov-cols { display: grid; grid-template-columns: 3fr 2fr; gap: var(--sp-8); }
.ov-table { width: 100%; }
.ov-table tr.clickable:hover { background: var(--gov-grey); }
.ov-foot { font-size: 16px; color: var(--gov-secondary); margin-top: var(--sp-3); }
@media (max-width: 64em) { .ov-cols { grid-template-columns: 1fr; gap: 0; } }
@media (max-width: 40.0525em) { .ov-outlook { grid-template-columns: 1fr 1fr; } .ov-grid { gap: var(--sp-4); } }

/* Disclosure: a summary link that opens a panel. Used for secondary filters and notes. */
.app-details { margin: 0 0 var(--sp-4); }
.app-details > summary { color: var(--gov-link); text-decoration: underline; cursor: pointer; font-size: 16px; display: inline-block; margin-bottom: var(--sp-2); }
.app-details > summary:hover { color: var(--gov-link-hover); }
.app-details[open] > summary { margin-bottom: var(--sp-3); }
.app-details > :not(summary) { border-left: 5px solid var(--gov-border); padding-left: var(--sp-4); }
.rain-page .filter-row { margin-bottom: var(--sp-3); }
.rain-page p.mb-1 { margin-bottom: var(--sp-4) !important; }
.rain-page .leaflet-container { border: 1px solid var(--gov-border); }

.rt-page > h2 { margin-top: var(--sp-6); margin-bottom: var(--sp-1); }
.rt-page .filter-row { margin-bottom: var(--sp-3); }
.rt-page p.text-muted.mb-0 { margin-top: var(--sp-3); }

/* Pages with several tables: a heading and space between them, in place of the old horizontal rules. */
.sit-briefing-h { margin-top: var(--sp-8); }
.sit-page > h2, .wh-page > h2, .cov-page > h2 { margin-top: var(--sp-6); margin-bottom: var(--sp-2); }
.sit-page .filter-row, .wh-page .filter-row, .cov-page .filter-row, .exp-page .row { margin-bottom: var(--sp-3); }
.cov-page .app-caption { margin-bottom: var(--sp-3); }
.guide h2 { margin-top: var(--sp-7); }

/* Warning icons beside the in-force counts. */
.warn-icon { height: 44px; width: auto; max-width: 56px; object-fit: contain; flex: 0 0 auto; }
.warn-icon[viewBox] { width: 44px; }
button.stat-btn .stat-top { display: flex; align-items: center; gap: var(--sp-3); }
.ov-list-h { display: flex; align-items: center; gap: var(--sp-3); }
.ov-list-h .warn-icon { height: 32px; width: auto; }
.ov-list-h .warn-icon[viewBox] { width: 32px; }

.ex-section { margin-bottom: var(--sp-8); max-width: 48em; }
.ex-section .btn { margin-top: var(--sp-2); }
.ex-section .shiny-input-container { width: auto; max-width: 100%; }

/* Style guide (demonstration mode). */
.sg-swatches { display: flex; flex-wrap: wrap; gap: var(--sp-3); margin-bottom: var(--sp-6); }
.sg-swatch { width: 170px; font-size: 16px; }
.sg-swatch .chip { height: 56px; border: 1px solid var(--gov-border); margin-bottom: var(--sp-1); }
.sg-section { margin-bottom: var(--sp-8); }
.sg-row { display: flex; flex-wrap: wrap; gap: var(--sp-4); align-items: flex-end; margin-bottom: var(--sp-4); }

/* ---- Overview (v2): severity carries colour, the outlook is a heat strip, the statement reads as one card ---- */
.currency-bar { background: transparent; border: 0; padding: 0; margin: 0 0 var(--sp-3); font-size: 14px; color: var(--gov-secondary); }
.ov-headline { background: #FFFFFF; border: 1px solid var(--gov-border); border-left-width: 8px; border-radius: 8px; padding: var(--sp-3) var(--sp-4); margin-bottom: var(--sp-4); }
.ov-headline .ov-text { font-size: 22px; }
.ov-headline .ov-risk { font-size: 17px; }
button.stat-btn { border-top: 0; border-left: 5px solid {{navy}}; padding: var(--sp-2) var(--sp-3); border-radius: 0 6px 6px 0; }
button.stat-btn.lvl-1 { border-left-color: #B00020; } button.stat-btn.lvl-1 .stat-num { color: #B00020; }
button.stat-btn.lvl-2 { border-left-color: #D4351C; } button.stat-btn.lvl-2 .stat-num { color: #D4351C; }
button.stat-btn.lvl-3 { border-left-color: #F47738; } button.stat-btn.lvl-3 .stat-num { color: #B4520F; }
button.stat-btn.zero { opacity: .55; }
button.stat-btn.zero .stat-num { color: var(--gov-secondary); }
button.stat-btn.zero .stat-hint { color: var(--gov-secondary); text-decoration: none; }
.ov-day .heat { height: 30px; border-radius: 4px; margin: 0 0 var(--sp-2); }
.ov-day .n .n-big { font-size: 30px; font-weight: 700; color: var(--gov-text); line-height: 1.1; margin-right: 4px; }
[data-theme="dark"] .ov-headline { background: #142238; border-color: #4A5766; }

/* ---- Map pages (v2): KPI cards, and a map beside its table ---- */
.kpi-cards { display: grid; grid-template-columns: repeat(auto-fit, minmax(190px, 1fr)); gap: var(--sp-4); margin: var(--sp-3) 0 var(--sp-5); }
.kpi-card { background: #FFFFFF; border: 1px solid var(--gov-border); border-top: 6px solid {{navy}}; border-radius: 8px; padding: var(--sp-3) var(--sp-4); }
.kpi-card .kpi-label { font-size: 13px; font-weight: 700; letter-spacing: .04em; text-transform: uppercase; color: var(--gov-secondary); }
.kpi-card .kpi-value { font-size: 40px; font-weight: 700; line-height: 1.1; margin-top: var(--sp-1); }
.kpi-card .kpi-of { font-size: 18px; font-weight: 400; color: var(--gov-secondary); margin-left: 8px; }
.kpi-card.tone-sev { border-top-color: #B00020; } .kpi-card.tone-sev .kpi-value { color: #B00020; }
.kpi-card.tone-warn { border-top-color: #D4351C; } .kpi-card.tone-warn .kpi-value { color: #D4351C; }
.kpi-card.tone-alert { border-top-color: #F47738; } .kpi-card.tone-alert .kpi-value { color: #B4520F; }
.kpi-card.tone-fc { border-top-color: #5694CA; } .kpi-card.tone-fc .kpi-value { color: #2F6FA6; }
.map-split { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); gap: var(--sp-5); align-items: start; margin-bottom: var(--sp-6); }
.map-split-map .leaflet-container { border-radius: 8px; }
.map-split-side h2 { margin-top: 0; }
.map-split-side .shiny-html-output h2 { margin-top: var(--sp-6); }
#lrf_detail, #ctyua_detail { padding-top: var(--sp-5); }
table.quiet-rows th { padding-right: 6px !important; }
@media (max-width: 64em) { .map-split { grid-template-columns: 1fr; } }
.lv { display: inline-flex; align-items: center; gap: 6px; white-space: nowrap; }
.lv i { width: 10px; height: 10px; border-radius: 50%; display: inline-block; flex: 0 0 auto; }
table.quiet-rows tbody tr.quiet td { color: var(--gov-secondary); }
table.quiet-rows th, table.quiet-rows td { padding: 8px 10px !important; }
table.quiet-rows td:first-child { white-space: nowrap; font-weight: 700; }
table.quiet-rows tbody tr.selected td { background: #E6F0FA !important; color: var(--gov-text) !important; box-shadow: none; }
[data-theme="dark"] .kpi-card { background: #142238; border-color: #4A5766; }
[data-theme="dark"] table.quiet-rows tbody tr.selected td { background: #1B2D45 !important; color: var(--gov-text) !important; }
.gaps-table th, .gaps-table td { padding: 8px 10px; }
.gaps-table td:not(:first-child):not(.gaps-bar), .gaps-table th:not(:first-child) { text-align: right; font-variant-numeric: tabular-nums; }
.gaps-table td:first-child { font-weight: 700; }
.gaps-bar { width: 22%; min-width: 120px; }
.gaps-bar span { display: block; height: 10px; background: #D4351C; border-radius: 3px; min-width: 1px; }
.gaps-page .filter-row { display: flex; gap: var(--sp-4); align-items: flex-start; flex-wrap: wrap; }
.ov-quiet-outlook { padding: var(--sp-3) 0 var(--sp-4); }
.ov-quiet-line { margin: 0 0 var(--sp-3); font-size: 19px; }
.ov-quiet-strip { display: grid; grid-template-columns: repeat(5, minmax(0, 1fr)); gap: 4px; max-width: 640px; }
.ov-quiet-strip .bar { height: 10px; border-radius: 3px; }
.ov-quiet-strip .lab { font-size: 13px; color: var(--gov-secondary); margin-top: 4px; }
.ov-quiet-inforce { display: flex; align-items: center; gap: var(--sp-4); padding: var(--sp-3) var(--sp-4); border-left: 6px solid #00703C; background: rgba(0, 112, 60, .07); font-size: 19px; }
.ov-quiet-inforce .icons { display: inline-flex; gap: 6px; opacity: .45; }
.ov-quiet-inforce .icons svg, .ov-quiet-inforce .icons img { height: 28px; width: auto; }
.ov-b { display: grid; grid-template-columns: minmax(0, 1.65fr) minmax(0, 1fr); gap: var(--sp-5); align-items: start; margin-bottom: var(--sp-5); }
.ov-b-side .ov-section { margin-top: 0; margin-bottom: var(--sp-5); }
.ov-b-side h2 { margin-top: 0; }
.ov-layers { border: 1px solid var(--gov-border); border-radius: 8px; margin-bottom: var(--sp-3); background: #FFFFFF; }
.ov-layers > summary { cursor: pointer; padding: var(--sp-2) var(--sp-3); font-weight: 700; }
.ov-layers[open] > summary { border-bottom: 1px solid var(--gov-border); }
.ov-layers .shiny-sidebar { padding: var(--sp-3); }
.ov-b-side .ov-outlook { grid-template-columns: 1fr; gap: var(--sp-2); }
.ov-b-side .ov-day { display: grid; grid-template-columns: 112px minmax(24px, 1fr) 64px auto; align-items: center; gap: var(--sp-3); padding-top: var(--sp-2); }
.ov-b-side .ov-day .d { font-size: 13px; margin: 0; }
.ov-b-side .ov-day .heat { margin: 0; height: 18px; }
.ov-b-side .ov-day .n { font-size: 13px; white-space: nowrap; }
.ov-b-side .ov-day .n .n-big { font-size: 18px; }
.ov-b-side .ov-inforce { grid-template-columns: repeat(3, minmax(0, 1fr)); gap: var(--sp-2); }
.ov-b-side .ov-inforce .stat-hint { display: none; }
.ov-pick-wrap { max-height: 340px; overflow: auto; border: 1px solid var(--gov-border); border-radius: 6px; }
.ov-pick th, .ov-pick td { padding: 7px 8px; font-size: 14px; }
.ov-pick tbody tr.clickable { cursor: pointer; }
.ov-pick tbody tr.clickable:hover td { background: #F3F2F1; }
.ov-pick tbody tr.selected td { background: #E6F0FA; }
.ov-pick td.since { white-space: nowrap; color: var(--gov-secondary); font-size: 13px; }
.lvl-chip { display: inline-block; padding: 1px 8px; border-radius: 3px; font-size: 12px; font-weight: 700; color: #FFFFFF; white-space: nowrap; }
.lvl-chip.lvl-3 { background: #F2C200; color: #0B0C0C; }
.lvl-chip.lvl-2 { background: #D4351C; }
.lvl-chip.lvl-1 { background: #6E1111; }
.ov-detail { border: 1px solid var(--gov-border); border-left: 6px solid #1D70B8; border-radius: 6px; padding: var(--sp-3) var(--sp-4); margin: var(--sp-3) 0; background: #FFFFFF; }
.ov-detail-head { display: flex; align-items: center; gap: var(--sp-2); }
.ov-detail-head strong { flex: 1; font-size: 17px; }
.ov-detail-close { border: 0; background: transparent; font-size: 24px; line-height: 1; cursor: pointer; color: var(--gov-text); padding: 0 6px; }
.ov-detail-meta { color: var(--gov-secondary); font-size: 13px; margin-top: 4px; }
.ov-detail-h { font-size: 14px; margin: var(--sp-3) 0 4px; text-transform: uppercase; letter-spacing: .04em; color: var(--gov-secondary); }
.ov-msg { white-space: pre-wrap; max-height: 220px; overflow: auto; margin: 0 0 var(--sp-3); }
.ov-under .kpi-cards, .ov-under > .p-3 > .mb-3 { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: var(--sp-3); }
.ov-under .stat-card { margin-top: 0 !important; }
@media (max-width: 64em) { .ov-b { grid-template-columns: 1fr; } }
[data-theme="dark"] .ov-layers, [data-theme="dark"] .ov-detail { background: #142238; border-color: #4A5766; }
[data-theme="dark"] .ov-pick tbody tr.selected td { background: #1B2D45; }
[data-theme="dark"] .ov-pick tbody tr.clickable:hover td { background: #1B2D45; }
.ov-headline { padding: var(--sp-2) var(--sp-3); margin-bottom: var(--sp-3); border-left-width: 6px; }
.ov-headline .ov-head-meta { display: flex; flex-wrap: wrap; align-items: center; gap: 2px var(--sp-4); }
.ov-headline .ov-head-meta .ov-kicker { font-size: 13px; }
.ov-headline .ov-head-meta .ov-risk { font-size: 14px; }
.ov-headline .ov-text { font-size: 18px; line-height: 1.3; margin: 2px 0 0; }
.data-as-of { margin: var(--sp-6) 0 var(--sp-3); padding-top: var(--sp-3); border-top: 1px solid var(--gov-border); }
.ov-page .alert.ov-rfg { padding: var(--sp-2) var(--sp-3); margin: 0 0 var(--sp-3); font-size: 15px; }
.ov-page .currency-bar { margin: 0 0 var(--sp-2); }
.ov-headline .currency-chip { margin-right: 0; }
.ov-b-map .p-3 { padding: 0 !important; }
.ov-b-map .p-3 > .mb-3 { display: flex; flex-wrap: wrap; align-items: baseline; gap: 0 var(--sp-3); margin-bottom: var(--sp-2) !important; }
.ov-b-map .p-3 > .mb-3 h5 { margin: 0; font-size: 16px; }
.ov-b-map .leaflet-container { height: clamp(420px, 68vh, 640px) !important; }
.ov-layers { margin-bottom: var(--sp-2); }
.ov-b { gap: var(--sp-4); margin-bottom: var(--sp-3); }
.ov-b-side .ov-section { margin-bottom: var(--sp-3); }
.ov-b-side h2 { font-size: 20px; margin-bottom: var(--sp-1); }
.ov-b-side .app-caption { margin: 0 0 var(--sp-2); font-size: 14px; }
.see-also { font-size: 15px; color: var(--gov-secondary); margin: 0 0 var(--sp-3); }
.expo-page .expo-wide td { white-space: nowrap; }
.expo-page .expo-wide .shiny-html-output h2 { margin-top: var(--sp-6); }
.expo-page .expo-wide th { white-space: normal; }
.expo-page .map-split { grid-template-columns: minmax(0, 0.7fr) minmax(0, 1.6fr); }
.expo-page .map-split-side td { white-space: nowrap; }
.expo-page .map-split-side th { white-space: normal; }
.expo-page .map-split-side td.wrap { white-space: normal; }
.expo-page .shiny-input-container { width: auto; max-width: none; }
@media (max-width: 64em) { .expo-page .map-split { grid-template-columns: 1fr; } }
)---"
  p <- APP_PALETTE
  vals <- c(GOV_COLOURS, list(navy = p$navy, navy_deep = p$navy_deep, sky = p$sky, cyan = p$cyan, ice = p$ice))
  for (n in names(vals)) css <- gsub(paste0("{{", n, "}}"), vals[[n]], css, fixed = TRUE)
  css
}

# The script that makes the navigation work. The links click Shiny's own (hidden) tab anchors, so input$main_tabs, bookmarking and every
# observer behave as they did. It also remembers the last view each section was left on, and keeps the current link marked.
app_nav_js <- function() {
  r"---(
// Copy link: the server saves the view and answers with a short link; fgsCopy puts it on the clipboard and says so on the button.
window.fgsCopy = function (text, done) {
  var b = window.fgsCopyBtn, t = window.fgsCopyHtml;
  function ok() { if (b) { b.textContent = done || 'Copied'; setTimeout(function () { b.innerHTML = t; }, 1800); } }
  if (navigator.clipboard && navigator.clipboard.writeText) { navigator.clipboard.writeText(text).then(ok, function () { window.prompt('Copy this link', text); }); }
  else { window.prompt('Copy this link', text); }
};
$(document).on('shiny:connected', function () {
  Shiny.addCustomMessageHandler('copy_link', function (m) { clearTimeout(window.fgsCopyTimer); window.fgsCopy(m.url, 'Copied'); });
});
(function () {
  var last = {};
  function tabAnchor(v) {
    var as = document.querySelectorAll('#main_tabs a[data-value]');
    for (var i = 0; i < as.length; i++) { if (as[i].getAttribute('data-value') === v) return as[i]; }
    return null;
  }
  function mark(v) {
    var link = document.querySelector('.app-subnav a[data-view="' + v + '"]');
    if (!link) return;
    var sec = link.getAttribute('data-section');
    last[sec] = v;
    document.querySelectorAll('.app-nav a').forEach(function (a) {
      if (a.getAttribute('data-section') === sec) a.setAttribute('aria-current', 'page'); else a.removeAttribute('aria-current');
    });
    document.querySelectorAll('.app-subnav ul').forEach(function (u) { u.hidden = (u.getAttribute('data-section') !== sec); });
    var bar = document.querySelector('.app-subnav'); if (bar) bar.hidden = false;
    document.querySelectorAll('.app-subnav a').forEach(function (a) {
      if (a.getAttribute('data-view') === v) a.setAttribute('aria-current', 'page'); else a.removeAttribute('aria-current');
    });
    var tit = document.querySelector('.app-subnav ul:not([hidden]) .section-intro'); if (tit) tit.hidden = false;
    document.querySelectorAll('.app-subnav .nav-group').forEach(function (g) {
      var b = g.querySelector('.nav-group-btn');
      if (g.querySelector('a[aria-current="page"]')) b.setAttribute('aria-current', 'true'); else b.removeAttribute('aria-current');
    });
    closeGroups();
  }
  function closeGroups(except) {
    document.querySelectorAll('.app-subnav .nav-group-btn').forEach(function (b) {
      if (b === except) return;
      b.setAttribute('aria-expanded', 'false');
      var m = document.getElementById(b.getAttribute('aria-controls')); if (m) m.hidden = true;
    });
  }
  document.addEventListener('click', function (e) {
    var b = e.target.closest ? e.target.closest('.nav-group-btn') : null;
    if (!b) { if (!(e.target.closest && e.target.closest('.subnav-menu'))) closeGroups(); return; }
    var m = document.getElementById(b.getAttribute('aria-controls')); var open = b.getAttribute('aria-expanded') === 'true';
    closeGroups(b); b.setAttribute('aria-expanded', open ? 'false' : 'true'); if (m) m.hidden = open;
  });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape') closeGroups(); });
  function go(v) { var a = tabAnchor(v); if (a) { a.click(); mark(v); } }
  document.addEventListener('click', function (e) {
    var el = e.target.closest ? e.target.closest('[data-view], [data-section-link]') : null;
    if (!el) return;
    e.preventDefault();
    if (el.hasAttribute('data-section-link')) {
      var sec = el.getAttribute('data-section-link');
      go(last[sec] || el.getAttribute('data-first'));
    } else {
      go(el.getAttribute('data-view'));
    }
  });
  function current() {
    var a = document.querySelector('#main_tabs li.active a, #main_tabs a.active');
    return a ? a.getAttribute('data-value') : null;
  }
  document.addEventListener('shown.bs.tab', function (e) { var v = e.target && e.target.getAttribute && e.target.getAttribute('data-value'); if (v) mark(v); });
  if (window.jQuery) {
    jQuery(document).on('shiny:connected', function () { var v = current(); if (v) mark(v); });
    jQuery(document).on('shown.bs.tab', 'a[data-toggle="tab"], a[data-bs-toggle="tab"]', function (e) { var v = jQuery(e.target).attr('data-value'); if (v) mark(v); });
  }
  document.addEventListener('DOMContentLoaded', function () { var v = current() || 'Overview'; mark(v); });
})();
)---"
}

# The masthead: mark, name, then the data age, copy link and pipeline health the app already had.
app_masthead <- function() {
  tags$header(
    class = "app-masthead",
    tags$div(
      class = "app-container masthead-inner",
      tags$a(href = "#main-content", class = "masthead-brand", `data-view` = "Overview",
             app_logo(),
             tags$div(tags$p(class = "masthead-name", "Flood ", tags$span(class = "hl", "Intelligence"), " Tool"),
                      tags$div(class = "masthead-sub", "Flood Guidance Statement: forecast, constituencies and flood areas"))),
      tags$div(
        class = "masthead-right",
        tags$div(class = "masthead-filter", make_nation_strip()),
        tags$div(
          class = "masthead-meta",
          uiOutput("data_asof"),
          tags$button(
            type = "button", id = "copy_link", class = "btn btn-sm btn-outline-secondary",
            title = "Copy a link to this exact view",
            onclick = paste0(
              "var b=this;window.fgsCopyBtn=b;window.fgsCopyHtml=window.fgsCopyHtml||b.innerHTML;",
              "clearTimeout(window.fgsCopyTimer);",
              # If the server does not answer in four seconds (the state could not be saved), copy the plain app address so the button never does nothing.
              "window.fgsCopyTimer=setTimeout(function(){window.fgsCopy(window.location.origin+window.location.pathname,'Copied app link');},4000);",
              "Shiny.setInputValue('copy_link_click',Date.now(),{priority:'event'});"),
            icon("link"), " Copy link"),
          tags$span(class = "views-wrap",
            tags$button(type = "button", id = "views_toggle", class = "btn btn-sm btn-outline-secondary", `aria-expanded` = "false", `aria-controls` = "views_panel",
                        title = "Save this view under a name, or open one you saved", "Saved views"),
            tags$div(id = "views_panel", class = "views-panel", role = "region", `aria-label` = "Saved views", hidden = NA,
              tags$h2("Saved views"),
              tags$p(class = "app-caption", "A saved view is this page and its filters. It is kept in this browser, on this device, and nobody else sees it."),
              tags$div(class = "views-save",
                tags$div(style = "flex:1", tags$label(`for` = "views_name", "Name this view"), tags$input(type = "text", id = "views_name", maxlength = "60", autocomplete = "off")),
                tags$button(type = "button", id = "views_save", class = "btn btn-sm btn-primary", "Save")),
              tags$p(class = "views-status", id = "views_status", role = "status", `aria-live` = "polite"),
              tags$p(class = "app-caption", id = "views_empty", "No saved views yet."),
              tags$ul(id = "views_list", class = "views-list"))),
          uiOutput("health_badge"),
          tags$button(type = "button", id = "theme_toggle", class = "btn btn-sm btn-outline-secondary theme-toggle", `aria-pressed` = "false",
                      title = "Switch between light and dark mode",
                      tags$span(class = "tt-light", "Dark mode"), tags$span(class = "tt-dark", "Light mode")))
      )
    )
  )
}

# The sub navigation items of one section. Views that follow each other and share a `group` become one menu button, so ten views do not run onto a second row.
subnav_items <- function(s) {
  link <- function(v) tags$a(href = "#", `data-view` = v$value, `data-section` = s$id, v$label)
  out <- list(); i <- 1L; n <- length(s$views)
  while (i <= n) {
    g <- s$views[[i]]$group
    if (is.null(g)) { out[[length(out) + 1L]] <- tags$li(link(s$views[[i]])); i <- i + 1L; next }
    j <- i; while (j < n && identical(s$views[[j + 1L]]$group, g)) j <- j + 1L
    id <- paste0("subnav-group-", gsub("[^a-z]", "", tolower(g)), "-", i)
    out[[length(out) + 1L]] <- tags$li(class = "nav-group",
      tags$button(type = "button", class = "nav-group-btn", `aria-expanded` = "false", `aria-controls` = id, g),
      tags$div(id = id, class = "subnav-menu", role = "group", `aria-label` = g, hidden = NA, lapply(s$views[i:j], link)))
    i <- j + 1L
  }
  out
}

# Service navigation (sections) and the sub navigation (the views of the section you are in).
app_navigation <- function(demo = FALSE, poc = TRUE) {
  secs <- app_sections(demo, poc)
  top <- tags$nav(
    class = "app-nav", `aria-label` = "Sections",
    tags$div(class = "app-container",
             tags$ul(lapply(secs, function(s)
               tags$li(tags$a(href = "#", `data-section` = s$id, `data-section-link` = s$id,
                              `data-first` = s$views[[1L]]$value, s$label)))))
  )
  sub <- tags$nav(
    class = "app-subnav", `aria-label` = "Views", hidden = NA,
    tags$div(class = "app-container",
             lapply(secs, function(s)
               tags$ul(`data-section` = s$id, hidden = NA,
                       tags$li(class = "section-intro", s$intro),
                       subnav_items(s))))
  )
  tagList(top, sub)
}

# The footer: attribution and licence, and a way to the Guide.
app_footer <- function() {
  tags$footer(
    class = "app-footer", role = "contentinfo",
    tags$div(
      class = "app-container",
      tags$ul(tags$li(tags$a(href = "#", `data-view` = "Guide", "How the figures are made")),
              tags$li(tags$a(href = "#", `data-view` = "Planned", "What is planned"))),
      tags$p("This uses Environment Agency flood and river level data from the real-time data API (Beta)."),
      tags$p(class = "licence build-stamp", uiOutput("build_stamp", inline = TRUE)),
      tags$p(class = "licence",
             "All content is available under the ",
             tags$a(href = "https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/", "Open Government Licence v3.0"),
             ", except where otherwise stated. Flood Guidance Statement text and risk areas are from the Met Office and the Environment Agency's Flood Forecasting Centre. ", HTML("&copy;"), " Crown copyright.")
    )
  )
}

# The "Planned" page: the placeholders that were four tabs in a menu.
make_planned_tab <- function(demo = FALSE) tags$div(
  tags$h1(class = "app-title", "Planned"),
  tags$p(class = "app-lead", "These views are not built yet. Each waits on data the pipeline does not hold."),
  tags$ul(
    tags$li(tags$strong("Warning issue times. "), "The history is held (see Warning history). A view of the hour and day warnings are issued is still to come."),
    tags$li(tags$strong("Forecast verification. "), "Needs observed gauge levels and a decision on the Met Office licence."),
    tags$li(tags$strong("Event playback. "), "Needs observed gauge levels and a decision on the Met Office licence."),
    if (!demo) tags$li(tags$strong("MP audit log. "), "Needs a record of who sent what.")
  )
)

# The style guide: every part of the design system on one page, for review. Demonstration mode only.
make_styleguide_tab <- function() {
  sw <- function(name, hex, note = "") tags$div(class = "sg-swatch", tags$div(class = "chip", style = paste0("background:", hex)),
                                                 tags$strong(name), tags$br(), hex, if (nzchar(note)) tagList(tags$br(), tags$span(class = "app-caption", note)))
  p <- APP_PALETTE
  tags$div(
    tags$h1(class = "app-title", "Style guide"),
    tags$p(class = "app-lead", "The parts of the design system, after the GOV.UK Design System, in the brand blue. This page appears in demonstration mode only."),
    tags$div(class = "sg-section", tags$h2("Type"),
      tags$p(class = "app-caption", "Arial. Body 19 pixels (16 on a phone), headings 36, 24 and 19, captions and controls 16."),
      tags$h1(class = "app-title", "Page title, 36 pixels"),
      tags$p(class = "app-lead", "A lead paragraph, 24 pixels. It says what the page tells you before any control or table."),
      tags$h2("Section heading, 24 pixels"),
      tags$p("Body text, 19 pixels, line height about 1.3. Lines stay under about 70 characters where the page allows. ", tags$a(href = "#", "A link looks like this"), "."),
      tags$h3("Sub-heading, 19 pixels bold"),
      tags$p(class = "app-caption", "A caption or hint, 16 pixels, secondary colour.")),
    tags$div(class = "sg-section", tags$h2("Colour"),
      tags$div(class = "sg-swatches",
        sw("Brand navy", p$navy, "masthead, active navigation, buttons"), sw("Brand sky", p$sky, "the rule under the masthead"),
        sw("Text", GOV_COLOURS$text), sw("Secondary text", GOV_COLOURS$secondary), sw("Border", GOV_COLOURS$border), sw("Light grey", GOV_COLOURS$grey, "bands and notices"),
        sw("Link", GOV_COLOURS$link), sw("Focus", GOV_COLOURS$focus, "the yellow focus state"))),
    tags$div(class = "sg-section", tags$h2("Buttons and controls"),
      tags$div(class = "sg-row",
        tags$button(type = "button", class = "btn btn-primary", "Primary"),
        tags$button(type = "button", class = "btn btn-outline-secondary", "Secondary"),
        tags$button(type = "button", class = "btn btn-primary", disabled = NA, "Disabled")),
      tags$div(class = "sg-row",
        selectInput("sg_select", "A select", choices = c("One", "Two", "Three"), width = "220px"),
        textInput("sg_text", "A text box", value = "Some text", width = "220px"),
        checkboxInput("sg_check", "A tick box", value = TRUE))),
    tags$div(class = "sg-section", tags$h2("Table"),
      tags$table(class = "table", style = "max-width: 640px;",
        tags$thead(tags$tr(tags$th("Constituency"), tags$th("Risk"), tags$th("Warnings"))),
        tags$tbody(tags$tr(tags$td("Aldwyn"), tags$td("Medium"), tags$td("2")),
                   tags$tr(tags$td("Brenn"), tags$td("High"), tags$td("5")),
                   tags$tr(tags$td("Cardell"), tags$td("Low"), tags$td("0"))))),
    tags$div(class = "sg-section", tags$h2("Key figures"),
      tags$div(class = "kpi-row",
        tags$div(class = "stat-card", tags$div(class = "stat-num", "143"), tags$div(class = "stat-label", "constituencies at Medium or above")),
        tags$div(class = "stat-card", tags$div(class = "stat-num accent", "12"), tags$div(class = "stat-label", "warnings in force")))),
    tags$div(class = "sg-section", tags$h2("Warning icons"),
      tags$p(class = "app-caption", "A house with one, two or three waves. Put the Environment Agency's own files in www/icons (flood-alert, flood-warning, severe-flood-warning, .svg or .png) and they replace these."),
      tags$div(class = "sg-row", lapply(c("alert", "warning", "severe"), function(l) tags$div(warning_icon(l), tags$br(), l)))),
    tags$div(class = "sg-section", tags$h2("Notices"),
      tags$div(class = "ov-headline", tags$div(class = "ov-kicker", "Headline"), tags$div(class = "ov-text", "Inset text carries the main message of a page.")),
      tags$div(class = "quiet-notice", "A quiet notice for a normal state, such as a day with no risk areas."),
      tags$div(class = "stale-banner stale-warn", "A warning banner, for a pipeline that is late."))
  )
}


# Styles for the Warning areas pages: the band bar and chips, the figure tiles, the two-column detail and the popup table.
areas_css <- function() {
  paste0(r"---(
.ov-exposure { margin: 18px 0 8px; }
.ov-exposure h3 { font-size: 19px; margin: 0 0 6px; }
.band-bar { display: flex; height: 18px; width: 200px; background: #F3F2F1; }
.band-bar i { display: block; height: 100%; }
.band-chip { display: inline-block; padding: 1px 8px; font-size: 13px; font-weight: 700; }
.band-legend { display: flex; flex-wrap: wrap; gap: 6px 18px; font-size: 14px; margin: 8px 0 26px; }
.band-legend i { display: inline-block; width: 14px; height: 14px; margin-right: 5px; vertical-align: -2px; border: 1px solid #B1B4B6; }
.kpi-row { display: grid; grid-template-columns: repeat(5, 1fr); gap: 26px; margin: 4px 0 28px; }
.kpi-row > div { border-top: 5px solid #053D7E; padding-top: 10px; }
.kpi-row b { display: block; font-size: 34px; line-height: 1.1; }
.kpi-row span { font-size: 15px; color: #505A5F; }
.area-cols { display: grid; grid-template-columns: 1.15fr 1fr; gap: 34px; }
/* The Target Area page: two columns above 900 px (maps beside flood band and places; damage beside vulnerability; gauges and history full width), one below. */
.area-grid { display: grid; grid-template-columns: minmax(0, 1.1fr) minmax(0, 1fr); gap: 0 40px; align-items: start; }
.area-grid > div { min-width: 0; }
.area-grid h2 { margin-top: 0; }
.area-grid h2:not(:first-child) { margin-top: var(--sp-7); }
.area-wide { margin-top: var(--sp-7); }
.area-grid + .area-grid { margin-top: var(--sp-7); }
@media (max-width: 900px) { .area-grid { grid-template-columns: 1fr; } .area-grid > div + div { margin-top: var(--sp-7); } }
.area-wide .dataTables_wrapper, .area-grid .dataTables_wrapper { font-size: 14px; }
.area-grid .kpi-row { grid-template-columns: repeat(3, 1fr); gap: 16px; }
/* The plain tables on the Target Area page sit in .area-grid and .area-wide, and the Rapid Flood Guidance page in .area-cols. DataTables and the responder tables carry their own styles. */
.area-cols table, .area-grid table:not(.dataTable):not(.responder-table), .area-wide table:not(.dataTable):not(.responder-table), .popup-figs { border-collapse: collapse; width: 100%; font-size: 15px; }
.area-cols th, .area-grid table:not(.dataTable):not(.responder-table) th, .area-wide table:not(.dataTable):not(.responder-table) th { text-align: left; border-bottom: 2px solid #0B0C0C; padding: 6px 8px 6px 0; }
.area-cols td, .area-grid table:not(.dataTable):not(.responder-table) td, .area-wide table:not(.dataTable):not(.responder-table) td, .popup-figs td { border-bottom: 1px solid #B1B4B6; padding: 7px 8px 7px 0; }
.area-cols td.n, .area-cols th.n, .area-grid td.n, .area-grid th.n, .area-wide td.n, .area-wide th.n, .popup-figs td.n { text-align: right; }
.popup-figs { min-width: 260px; margin-top: 6px; }
.responder-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(420px, 1fr)); gap: 10px 34px; }
.responder-table { border-collapse: collapse; width: 100%; font-size: 15px; }
.responder-table th { text-align: left; border-bottom: 2px solid #0B0C0C; padding: 6px 8px 6px 0; }
.responder-table td { border-bottom: 1px solid #B1B4B6; padding: 7px 8px 7px 0; }
.responder-table td.n, .responder-table th.n { text-align: right; }
.score-cell { text-align: right; min-width: 80px; }
.score-cell b { display: block; line-height: 1.1; }
.score-bar { height: 10px; width: 80px; margin-left: auto; background: #F3F2F1; border: 1px solid #B1B4B6; }
.score-bar i { display: block; height: 100%; background: linear-gradient(90deg, #E3A9CB, #7A0E5A); }
@media (max-width: 900px) { .kpi-row { grid-template-columns: repeat(2, 1fr); } .area-cols { grid-template-columns: 1fr; } }
)---")
}


# -----------------------------------------------------------------------------
# Readable tables, and the light/dark switch.
# -----------------------------------------------------------------------------

# Tables wrap their text instead of running columns together: a header or a cell breaks onto a second line, rows align to the top, and every
# cell has room either side. Later than the rules above, so it wins.
table_css <- function() {
  r"---(
.rep-page table, .area-grid table, .area-wide table, .area-cols table, .ov-table, table.dataTable { width: 100%; table-layout: auto; border-collapse: collapse; }
.rep-page table th, .rep-page table td, .area-grid table:not(.dataTable) th, .area-grid table:not(.dataTable) td,
.area-wide table:not(.dataTable) th, .area-wide table:not(.dataTable) td, .area-cols th, .area-cols td, .ov-table th, .ov-table td,
table.dataTable thead th, table.dataTable tbody td {
  white-space: normal; overflow-wrap: break-word; word-break: normal; vertical-align: top; line-height: 1.3; padding: 8px 14px 8px 0; text-align: left;
}
.rep-page table th { font-weight: 700; border-bottom: 2px solid var(--gov-text); }
.rep-page table td { border-bottom: 1px solid var(--gov-border); }
.rep-page table td:first-child, .rep-page table th:first-child { min-width: 9em; }
.rep-page table td.n, .rep-page table th.n, .ov-table td.n, .ov-table th.n { text-align: right; padding-left: 14px; padding-right: 0; min-width: 4.5em; }
.rep-page table th.n { min-width: 6em; }
.ov-table td:last-child, .ov-table th:last-child { padding-right: 0; }
.dataTables_wrapper table.dataTable { white-space: normal; }
)---"
}

# Dark mode: the tokens are redefined under [data-theme="dark"], then the few colours written straight into rules are overridden. The masthead
# stays navy in both modes. The page sets data-theme (and Bootstrap's data-bs-theme) from a saved choice, else from the browser's setting.
dark_css <- function() {
  r"---(
:root[data-theme="dark"] {
  color-scheme: dark;
  --gov-text: #E8EDF2; --gov-secondary: #B4BFCB; --gov-border: #4A5766; --gov-grey: #1D2B3D; --gov-grey-hover: #2B3D54;
  --gov-link: #7DBBF5; --gov-link-hover: #B5D9FA; --gov-error: #FF8A78; --gov-success: #55C98F;
  --app-navy: #9CCBF6; --app-navy-deep: #01306C; --app-blue: #7DBBF5; --app-bright: #4AA8F5; --app-ice: #2F5A80; --app-tint: #1B2D45;
  --app-ink: #E8EDF2; --app-muted: #B4BFCB; --app-line: #2E4059; --app-line-strong: #4C6482; --app-bg: #0D1623; --app-surface: #142238;
  --bs-body-bg: #0D1623; --bs-body-color: #E8EDF2; --bs-link-color: #7DBBF5;
}
[data-theme="dark"] body, [data-theme="dark"] .app-context, [data-theme="dark"] .app-nav { background: #0D1623; color: var(--gov-text); }
[data-theme="dark"] .app-masthead { background: #01306C; }
[data-theme="dark"] a { color: var(--gov-link); }
[data-theme="dark"] .app-nav a { color: var(--gov-text); }
[data-theme="dark"] .selectize-input, [data-theme="dark"] .form-control, [data-theme="dark"] .form-select, [data-theme="dark"] .selectize-dropdown
  { background-color: #142238; color: var(--gov-text); border-color: var(--gov-text); }
[data-theme="dark"] .selectize-input > input { color: var(--gov-text); }
[data-theme="dark"] .btn-outline-secondary { background: var(--gov-grey); color: var(--gov-text); box-shadow: 0 2px 0 #000; }
[data-theme="dark"] .btn-primary { background: #1F6FBF; border-color: #1F6FBF; color: #FFFFFF; box-shadow: 0 2px 0 #01306C; }
[data-theme="dark"] .masthead-meta .btn-outline-secondary { background: transparent; color: #FFFFFF; box-shadow: none; }
[data-theme="dark"] .masthead-meta .btn-outline-secondary:hover { background: #FFFFFF; color: #01306C; }
[data-theme="dark"] .band-bar, [data-theme="dark"] .score-bar { background: #22344B; border-color: var(--gov-border); }
[data-theme="dark"] .band-legend i { border-color: var(--gov-border); }
[data-theme="dark"] .kpi-row > div { border-top-color: var(--app-bright); }
[data-theme="dark"] .kpi-row span, [data-theme="dark"] .app-caption, [data-theme="dark"] .text-muted { color: var(--gov-secondary) !important; }
[data-theme="dark"] .area-cols th, [data-theme="dark"] .area-grid table th, [data-theme="dark"] .area-wide table th, [data-theme="dark"] .responder-table th { border-bottom-color: var(--gov-text); }
[data-theme="dark"] .area-cols td, [data-theme="dark"] .area-grid table td, [data-theme="dark"] .area-wide table td, [data-theme="dark"] .responder-table td, [data-theme="dark"] .popup-figs td { border-bottom-color: var(--gov-border); }
[data-theme="dark"] .health-ok   { color: #8EDB9A; background: #12301C; }
[data-theme="dark"] .health-warn { color: #F2C16B; background: #35260A; }
[data-theme="dark"] .health-fail { color: #FF9B9B; background: #3A1414; }
[data-theme="dark"] .stale-bad  { background: #3A1414; color: #FFC9C9; }
[data-theme="dark"] .stale-warn { background: #35260A; color: #FFE0A8; }
[data-theme="dark"] .changes-strip .chg-up { color: #FF8A78; }
[data-theme="dark"] .changes-strip .chg-down { color: #7BD88F; }
[data-theme="dark"] .ov-day, [data-theme="dark"] .rep-status { background: var(--gov-grey); }
[data-theme="dark"] table.dataTable, [data-theme="dark"] table.dataTable tbody tr, [data-theme="dark"] table.dataTable tbody td { background: transparent !important; color: var(--gov-text); }
[data-theme="dark"] table.dataTable tbody tr:hover td { background: var(--gov-grey) !important; }
[data-theme="dark"] .dataTables_wrapper .dataTables_info, [data-theme="dark"] .dataTables_wrapper .dataTables_length, [data-theme="dark"] .dataTables_wrapper .dataTables_filter,
[data-theme="dark"] .dataTables_wrapper .dataTables_paginate .paginate_button { color: var(--gov-text) !important; }
[data-theme="dark"] .dataTables_wrapper .dataTables_paginate .paginate_button.current { background: var(--gov-grey) !important; border-color: var(--gov-border) !important; }
[data-theme="dark"] .dataTables_wrapper input, [data-theme="dark"] .dataTables_wrapper select { background: #142238; color: var(--gov-text); border: 1px solid var(--gov-border); }
[data-theme="dark"] .leaflet-popup-content-wrapper, [data-theme="dark"] .leaflet-popup-tip, [data-theme="dark"] .leaflet-control, [data-theme="dark"] .info.legend
  { background: #142238; color: var(--gov-text); }
[data-theme="dark"] .leaflet-control a { color: var(--gov-text); }
[data-theme="dark"] .modal-content, [data-theme="dark"] .dropdown-menu, [data-theme="dark"] .card { background: #142238; color: var(--gov-text); }
[data-theme="dark"] .econ-notes-body pre, [data-theme="dark"] pre { background: #142238; color: var(--gov-text); }
[data-theme="dark"] .selectize-control.single .selectize-input, [data-theme="dark"] .selectize-control .selectize-input, [data-theme="dark"] .selectize-input.full,
[data-theme="dark"] .selectize-control.single .selectize-input.input-active { background-color: #142238 !important; color: var(--gov-text) !important; }
[data-theme="dark"] .selectize-control.single .selectize-input .item, [data-theme="dark"] .selectize-input input, [data-theme="dark"] .selectize-input input::placeholder { color: var(--gov-text) !important; }
[data-theme="dark"] .selectize-dropdown .option { color: var(--gov-text); }
[data-theme="dark"] .selectize-dropdown .active { background: #1F6FBF; color: #FFFFFF; }
.fc-day small, .fc-day .fc-matrix { color: inherit !important; }
[data-theme="dark"] div.stat-card .stat-num, [data-theme="dark"] div.stat-card .stat-num.accent { color: var(--gov-text); }
.theme-toggle { display: inline-flex; align-items: center; gap: 6px; }
.theme-toggle .tt-dark { display: none; }
[data-theme="dark"] .theme-toggle .tt-light { display: none; }
[data-theme="dark"] .theme-toggle .tt-dark { display: inline; }
)---"
}

# Runs in the head, before the page is drawn, so there is no flash of the wrong mode. A saved choice wins, else the browser's setting.
theme_js <- function() {
  r"---(
(function () {
  var KEY = 'fgs-theme';
  function saved() { try { return localStorage.getItem(KEY); } catch (e) { return null; } }
  function apply(mode) {
    var r = document.documentElement;
    r.setAttribute('data-theme', mode); r.setAttribute('data-bs-theme', mode);
    var b = document.getElementById('theme_toggle');
    if (b) { b.setAttribute('aria-pressed', mode === 'dark' ? 'true' : 'false'); }
  }
  var start = saved() || (window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light');
  apply(start);
  document.addEventListener('click', function (e) {
    var b = e.target.closest && e.target.closest('#theme_toggle');
    if (!b) { return; }
    var next = document.documentElement.getAttribute('data-theme') === 'dark' ? 'light' : 'dark';
    try { localStorage.setItem(KEY, next); } catch (err) { }
    apply(next);
  });
  document.addEventListener('DOMContentLoaded', function () { apply(document.documentElement.getAttribute('data-theme') || start); });
})();
)---"
}

# The "data as of" line and the Data health tables.
data_health_css <- function() r"---(
.data-as-of { font-size: 16px; color: var(--gov-secondary); margin: var(--sp-3) 0 var(--sp-4); }
.data-as-of .dao-lead { font-weight: 700; color: var(--gov-text); }
.data-as-of .dao-item { margin-right: var(--sp-3); }
.data-as-of .dao-flag, .data-as-of .dao-late .dao-flag { font-weight: 700; color: var(--gov-error); }
.data-as-of .dao-unknown { font-style: italic; }
.dh-table { max-width: 1200px; }
.dh-section { margin-bottom: var(--sp-8); }
)---"

# My watchlist: kept in the browser (local storage), so it is private to this person and this device. The script sends the list to the app as the input
# `watchlist` when the page connects and whenever it changes, and keeps every star on the page in step with it.
watchlist_js <- function() r"---(
(function () {
  var KEY = 'fgs-watchlist', mem = null;
  function load() { try { var a = JSON.parse(localStorage.getItem(KEY) || '[]'); return Array.isArray(a) ? a : []; } catch (e) { return []; } }
  function list() { return mem !== null ? mem : load(); }
  function save(a) { mem = a; try { localStorage.setItem(KEY, JSON.stringify(a)); } catch (e) {} }
  function has(a, k, id) { return a.some(function (x) { return x.k === k && x.id === id; }); }
  function push() { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('watchlist', JSON.stringify(list()), { priority: 'event' }); }
  function setText(el, t) { if (el && el.textContent !== t) el.textContent = t; }
  function paint() {
    var a = list();
    document.querySelectorAll('.watch-star').forEach(function (b) {
      var on = has(a, b.dataset.kind, b.dataset.id), v = on ? 'true' : 'false', name = b.dataset.name || b.dataset.id;
      if (b.getAttribute('aria-pressed') !== v) b.setAttribute('aria-pressed', v);
      b.classList.toggle('on', on);
      var l = (on ? 'Remove ' : 'Add ') + name + (on ? ' from' : ' to') + ' my watchlist';
      if (b.getAttribute('aria-label') !== l) b.setAttribute('aria-label', l);
      setText(b.querySelector('.ws-icon'), on ? '\u2605' : '\u2606');
      setText(b.querySelector('.ws-text'), on ? 'Watching' : 'Watch');
    });
  }
  document.addEventListener('click', function (e) {
    var b = e.target.closest ? e.target.closest('.watch-star') : null;
    if (b) {
      var a = list().slice(), k = b.dataset.kind, id = b.dataset.id;
      if (has(a, k, id)) a = a.filter(function (x) { return !(x.k === k && x.id === id); });
      else a.push({ k: k, id: id, n: b.dataset.name || id });
      save(a); paint(); push(); return;
    }
    if (e.target.closest && e.target.closest('.watch-clear')) { save([]); paint(); push(); }
  });
  var t = null;
  new MutationObserver(function () { clearTimeout(t); t = setTimeout(paint, 60); }).observe(document.documentElement, { childList: true, subtree: true });
  // Shiny's own events are jQuery events, which addEventListener never sees. Listen the jQuery way, and also check until the session is connected, so the saved list reaches the app either way.
  if (window.jQuery) jQuery(document).on('shiny:connected', function () { paint(); push(); });
  var tries = 0, iv = setInterval(function () {
    var up = window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected && Shiny.shinyapp.isConnected();
    if (up) { clearInterval(iv); paint(); push(); } else if (++tries > 240) clearInterval(iv);
  }, 250);
  paint();
})();
)---"

watchlist_css <- function() r"---(
.watch-star { display: inline-flex; align-items: center; gap: 6px; background: transparent; color: var(--gov-text); border: 2px solid var(--gov-text);
  padding: 2px 10px; font: inherit; font-size: 16px; font-weight: 700; cursor: pointer; line-height: 1.3; }
.watch-star:hover { background: var(--gov-grey); }
.watch-star.on { background: var(--gov-text); color: #FFFFFF; }
.watch-star .ws-icon { font-size: 18px; line-height: 1; }
.watch-table { max-width: 1400px; }
.watch-table td:last-child, .watch-table th:last-child { text-align: right; white-space: nowrap; }
.watch-note { max-width: 60em; }
.rp-pick { display: grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap: var(--sp-4); max-width: 1000px; }
.rp-card { border-left: 5px solid var(--gov-border); background: var(--gov-grey); padding: var(--sp-3) var(--sp-4); margin: var(--sp-4) 0; max-width: 1000px; }
.rp-card h2 { margin-top: 0; }
.rp-counts { display: flex; flex-wrap: wrap; gap: var(--sp-4); margin: var(--sp-2) 0; }
.rp-count { font-size: 19px; }
.rp-count strong { font-size: 28px; display: block; line-height: 1.1; }
.cmp-pick { display: grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap: var(--sp-4); max-width: 900px; }
.cmp-strips { display: grid; grid-template-columns: repeat(auto-fit, minmax(300px, 1fr)); gap: var(--sp-4); margin: var(--sp-4) 0; }
.cmp-days { display: flex; flex-wrap: wrap; gap: 8px; margin-top: 6px; }
.cmp-day { display: inline-flex; flex-direction: column; gap: 2px; }
.cmp-dlab { font-size: 14px; color: var(--gov-secondary); }
.cmp-na { background: var(--gov-grey); color: var(--gov-text); }
.cmp-block { margin-top: var(--sp-5); }
.cmp-table { max-width: 1100px; }
.cmp-table td:nth-child(n+2), .cmp-table th:nth-child(n+2) { text-align: right; }
.cmp-table tbody th { font-weight: 400; }
.cmp-baseline { border-top: 4px solid var(--gov-grey); padding-top: var(--sp-3); }
.page-title-row { display: flex; align-items: flex-start; justify-content: space-between; gap: var(--sp-4); flex-wrap: wrap; }
)---"


# Saved views: named views kept in this browser. Saving asks the app to do what Copy link does (save the view on the server as a short link) and keeps the link
# under a name in local storage (fgs-views). Opening one follows the link, which restores the tab and its filters. Nothing is shared and nobody else sees the list.
saved_views_js <- function() r"---(
(function () {
  var KEY = 'fgs-views', MAX = 30, mem = null;
  function load() { try { var a = JSON.parse(localStorage.getItem(KEY) || '[]'); return Array.isArray(a) ? a : []; } catch (e) { return []; } }
  function list() { return mem !== null ? mem : load(); }
  function save(a) { mem = a; try { localStorage.setItem(KEY, JSON.stringify(a)); } catch (e) {} }
  function el(id) { return document.getElementById(id); }
  function status(t) { var s = el('views_status'); if (s) s.textContent = t || ''; }
  function when(iso) { try { return new Date(iso).toLocaleDateString('en-GB', { day: 'numeric', month: 'short', year: 'numeric' }); } catch (e) { return ''; } }
  function render() {
    var ul = el('views_list'); if (!ul) return;
    var a = list(); ul.textContent = '';
    var empty = el('views_empty'); if (empty) empty.hidden = a.length > 0;
    a.forEach(function (v, i) {
      var li = document.createElement('li'), link = document.createElement('a'), del = document.createElement('button');
      link.href = v.u; link.textContent = v.n; link.className = 'views-open';
      var meta = document.createElement('span'); meta.className = 'views-meta'; meta.textContent = (v.v ? v.v + ', ' : '') + when(v.d);
      del.type = 'button'; del.className = 'views-del btn btn-sm btn-outline-secondary'; del.textContent = 'Delete'; del.setAttribute('aria-label', 'Delete the saved view ' + v.n); del.dataset.i = String(i);
      li.appendChild(link); li.appendChild(meta); li.appendChild(del); ul.appendChild(li);
    });
  }
  function setOpen(on) {
    var p = el('views_panel'), b = el('views_toggle'); if (!p || !b) return;
    p.hidden = !on; b.setAttribute('aria-expanded', on ? 'true' : 'false');
    if (on) { render(); var n = el('views_name'); if (n) n.focus(); }
  }
  document.addEventListener('click', function (e) {
    var t = e.target.closest ? e.target : null; if (!t) return;
    if (t.closest('#views_toggle')) { var p = el('views_panel'); setOpen(p && p.hidden); return; }
    if (t.closest('#views_save')) {
      var n = el('views_name'); status('Saving the view');
      if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('save_view', { name: n ? n.value : '', t: Date.now() }, { priority: 'event' });
      return;
    }
    var d = t.closest('.views-del');
    if (d) { var a = list().slice(); a.splice(parseInt(d.dataset.i, 10), 1); save(a); render(); status('Deleted'); return; }
    if (!t.closest('.views-wrap')) setOpen(false);
  });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape') { var p = el('views_panel'); if (p && !p.hidden) { setOpen(false); var b = el('views_toggle'); if (b) b.focus(); } } });
  function register() {
    if (!(window.Shiny && Shiny.addCustomMessageHandler) || window.fgsViewsReady) return; window.fgsViewsReady = true;
    Shiny.addCustomMessageHandler('view_saved', function (m) {
      var a = list().slice(); a.unshift({ n: m.name, u: m.url, v: m.view || '', d: new Date().toISOString() });
      save(a.slice(0, MAX)); render(); var n = el('views_name'); if (n) n.value = ''; status('Saved');
    });
  }
  if (window.jQuery) jQuery(document).on('shiny:connected', register);
  var tries = 0, iv = setInterval(function () { register(); if (window.fgsViewsReady || ++tries > 240) clearInterval(iv); }, 250);
  render();
})();
)---"

saved_views_css <- function() r"---(
.views-wrap { position: relative; display: inline-block; }
.views-panel { position: absolute; right: 0; top: calc(100% + 6px); z-index: 1200; width: min(380px, 92vw); background: var(--gov-white, #fff); color: var(--gov-text);
  border: 2px solid var(--gov-text); padding: var(--sp-3); text-align: left; box-shadow: 0 4px 14px rgba(0,0,0,.25); }
.views-panel[hidden] { display: none; }
.views-panel h2 { font-size: 19px; margin: 0 0 var(--sp-2); }
.views-save { display: flex; gap: 8px; align-items: flex-end; margin-bottom: var(--sp-2); }
.views-save label { display: block; font-weight: 700; font-size: 16px; }
.views-save input { width: 100%; font: inherit; padding: 4px 8px; border: 2px solid var(--gov-text); }
.views-list { list-style: none; margin: 0; padding: 0; max-height: 300px; overflow: auto; }
.views-list li { display: grid; grid-template-columns: 1fr auto; gap: 2px 8px; padding: 6px 0; border-top: 1px solid var(--gov-border); align-items: center; }
.views-list .views-meta { grid-column: 1; font-size: 14px; color: var(--gov-secondary); }
.views-list .views-del { grid-column: 2; grid-row: 1 / span 2; color: var(--gov-text); background: var(--gov-white, #fff); border: 2px solid var(--gov-text); }
.views-list .views-del:hover { background: var(--gov-grey); }
.views-status { min-height: 1.4em; font-size: 15px; color: var(--gov-secondary); margin: 0; }
)---"

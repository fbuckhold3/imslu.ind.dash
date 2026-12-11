# ui.R ─ IMSLU Resident Dashboard
# Thin shell — all content is driven by server-side nav state.
# roundsui-integration-test branch: gmed_page()/loading overlay swapped for
# roundsui equivalents to verify the port against this app's real code and
# real TEST-project data. Not merged to main.

ui <- roundsui::roundsui_page(
  title = "IMSLU Resident Dashboard",

  useShinyjs(),

  # gmed's stylesheet is still loaded ONLY for its component classes this
  # app renders (.gmed-card in mod_milestones, .gmed-nav-* home/resources
  # grid, .gmed-login-*) and its 19px root font size. No --gmed-* color
  # tokens are referenced here any more (moved to --roundsui-*), and gmed's
  # own --gmed-* tokens now resolve to roundsui values. Retire this call
  # once those classes are swapped for roundsui components.
  gmed::load_gmed_styles(),

  tags$head(
    # Pin the app to light mode BEFORE any CSS paints. This app hardcodes
    # light backgrounds throughout, but roundsui-tokens.css flips
    # --roundsui-ink to near-white under @media (prefers-color-scheme: dark),
    # so residents whose device was in dark mode saw white-on-white form text
    # (readable only when highlighted). roundsui documents
    # :root[data-theme="light"] as overriding the OS preference in both
    # directions; setting it on <html> here makes the light tokens win.
    tags$script(HTML(
      "document.documentElement.setAttribute('data-theme', 'light');"
    )),
    # Bootstrap Icons
    tags$link(
      rel  = "stylesheet",
      href = "https://cdn.jsdelivr.net/npm/bootstrap-icons@1.11.3/font/bootstrap-icons.min.css"
    ),
    tags$link(rel = "stylesheet", type = "text/css", href = "milestone_dashboard.css"),
    tags$script(src = "app.js"),

    # Font sizes for .gmed-nav-block-icon/-label/-desc now live in
    # gmed-themes.css (shared with imslu.ccc.dashboard, which used this same
    # tile layout). Only this app's own grid column count stays local.
    tags$style(HTML("
      /* Belt-and-suspenders with the head script above: keep native controls
         (inputs, date pickers, scrollbars) light too. */
      :root { color-scheme: light; }
      .gmed-nav-grid {
        display: grid !important;
        grid-template-columns: repeat(4, 1fr) !important;
        gap: 20px !important;
      }
      .gmed-nav-block {
        flex-direction: column !important;
        align-items: center !important;
        justify-content: center !important;
        text-align: center !important;
        min-height: 240px !important;
        padding: 40px 28px !important;
        gap: 0 !important;
      }
      @media (max-width: 992px) {
        .gmed-nav-grid { grid-template-columns: repeat(2, 1fr) !important; }
      }
    "))
  ),

  # Injects a CSS rule to hide the overlay once data_ready() fires server-side
  uiOutput("overlay_hide"),

  # Startup loading overlay — hidden by server once data_ready() fires
  # (server.R's overlay_hide targets #loading_overlay by id; unchanged)
  roundsui::roundsui_loading_overlay(
    id = "loading_overlay",
    brand = "IMSLU Resident Dashboard",
    message = "Loading…"
  ),

  # Single content area — server renders login | home | section
  div(
    class = "container-fluid py-4 px-4",
    uiOutput("main_view")
  )
)

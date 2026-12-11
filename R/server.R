# server.R ─ IMSLU Resident Dashboard
# Handles: data loading, auth, nav routing, module wiring.

server <- function(input, output, session) {

  # ── App state ──────────────────────────────────────────────────────────────
  values <- reactiveValues(
    authenticated = FALSE,
    resident      = NULL,   # list of resident fields from REDCap
    nav           = "login" # "login" | "home" | <block id>
  )

  # ── Two-phase data loading ─────────────────────────────────────────────────
  # Phase 1 (~4 s): fetch residents only — unblocks login UI
  # Phase 2 (~4 s): fetch full data — triggered after Phase 1 completes
  #   (per_form = TRUE parallel per-instrument export; was ~25 s as one flat
  #   export. Requires gmed >= 45c650c.)
  residents_ready <- reactiveVal(FALSE)
  data_ready      <- reactiveVal(FALSE)

  # Phase 1 — blocking but fast; dismisses loading overlay when done
  observe({
    tryCatch(load_app_residents(), error = function(e) {
      message("Phase 1 error: ", e$message)
    })
    residents_ready(TRUE)
  })

  # Phase 2 — light cohort stats: cached milestone medians + faculty roster.
  # Replaces the former live full-cohort load_rdm_complete() pull, which
  # duplicated the entire cohort across a multisession worker AND the main
  # process — the source of the Connect Cloud slow loads and OOM crashes.
  # Cohort peer medians now come from the app_cache record written nightly by
  # rdm-data-refresh (gmed::load_cached_medians, a single small REDCap read);
  # each resident's own form data comes from Phase 3 (load_rdm_for_resident).
  observeEvent(residents_ready(), once = TRUE, {
    if (!is.null(historical_medians_store)) {
      data_ready(TRUE)
      return()
    }

    token     <- app_config$rdm_token
    url       <- app_config$redcap_url
    fac_token <- app_config$fac_token

    message("Phase 2: loading cached cohort medians + faculty roster (background)...")

    # Only assign to globals in the callback — no reactive state touched here.
    # data_ready() is set by the poller below, which runs in the proper domain.
    future_promise({
      list(
        medians = tryCatch(
          # max_age_hours = 36: the rdm-data-refresh medians job is scheduled
          # daily on Connect, so the gmed default of 3 h would log a "stale"
          # warning on nearly every startup. 36 h gives a late daily run slack
          # without masking a cache that has genuinely stopped updating.
          gmed::load_cached_medians(rdm_token = token, redcap_url = url,
                                    max_age_hours = 36),
          error = function(e) {
            message("Cached medians load failed: ", conditionMessage(e)); NULL
          }),
        fac = tryCatch(
          gmed::load_faculty_roster(fac_token = fac_token, redcap_url = url),
          error = function(e) {
            message("Faculty roster load failed: ", conditionMessage(e)); NULL
          })
      )
    }, globals  = list(token = token, url = url, fac_token = fac_token),
       packages = c("gmed", "dplyr", "httr", "jsonlite", "REDCapR"),
       seed     = NULL) %...>% (function(result) {
      # %||% list() so a missing/empty cache still marks the store as "loaded"
      # (non-NULL) — the poller keys on that to unblock data_ready().
      historical_medians_store <<- result$medians %||% list()
      faculty_roster_store     <<- result$fac
    }) %...!% (function(err) {
      message("Phase 2 error: ", conditionMessage(err))
      # Mark loaded-but-empty so the poller still unblocks (faculty roster /
      # peer medians degrade gracefully rather than hanging the app).
      historical_medians_store <<- list()
    })

    NULL
  })

  # Poller: runs inside the reactive domain; sets data_ready once the light
  # cohort load lands (historical_medians_store becomes non-NULL — list() even
  # when the cache is empty).
  observe({
    req(residents_ready())
    if (isolate(data_ready())) return()
    invalidateLater(500)
    if (!is.null(historical_medians_store)) {
      message("Phase 2 done — cohort medians (",
              length(historical_medians_store), " form(s)) + faculty roster.")
      data_ready(TRUE)
    }
  })

  # Hide loading overlay as soon as Phase 1 completes (residents available)
  output$overlay_hide <- renderUI({
    if (!residents_ready()) return(NULL)
    tags$style("#loading_overlay { display: none !important; }")
  })

  # ── Auto-fill access code from URL query param ?code=XXX ──────────────────
  # Allows deep-linking from CCC dashboard: open this app with resident pre-authed
  observeEvent(residents_ready(), once = TRUE, {
    query <- parseQueryString(session$clientData$url_search)
    code  <- query[["code"]]
    if (!is.null(code) && nchar(trimws(code)) > 0) {
      safe_code <- gsub("'", "\\'", trimws(code), fixed = TRUE)
      shinyjs::runjs(sprintf(
        "setTimeout(function(){
           var el = document.getElementById('auth-access_code');
           if (el && el.value === '') {
             el.value = '%s';
             // Shiny's input binding only syncs on a real DOM event — setting
             // .value directly leaves input$access_code empty server-side, so
             // the button click below silently no-ops (req() blocks). Fire
             // input/change so Shiny picks up the value, then wait a beat for
             // that to reach the server before triggering the button.
             el.dispatchEvent(new Event('input', {bubbles: true}));
             el.dispatchEvent(new Event('change', {bubbles: true}));
             setTimeout(function(){
               Shiny.setInputValue('auth-access_code_btn', Math.random(), {priority:'event'});
             }, 150);
           }
         }, 400);",
        safe_code
      ))
    }
  })

  # ── Authentication ─────────────────────────────────────────────────────────
  # Phase 1 residents are enough for auth; Phase 2 data used by modules.
  auth_result <- mod_auth_server(
    id          = "auth",
    residents_r = reactive({
      req(residents_ready())
      # Phase 1 load_rdm_residents_only() already pulls the full resident_data
      # form and computes name + Level, so it's sufficient for auth and the
      # home-screen header (no full-cohort load needed).
      residents_store
    })
  )

  observeEvent(auth_result(), {
    res <- auth_result()
    req(isTRUE(res$success))
    values$authenticated <- TRUE
    values$resident      <- res$resident_info
    values$nav           <- "home"
  })

  # ── Phase 3: per-resident data load (triggered on login, ~3–5 s) ──────────
  # Fetches only this resident's records across all forms.  Much faster than
  # waiting for Phase 2 (full cohort).  Modules become usable immediately.
  resident_rv <- reactiveValues(store = NULL, ready = FALSE)

  observeEvent(values$resident, {
    req(values$resident)
    rec_id    <- values$resident$record_id
    token     <- app_config$rdm_token
    url       <- app_config$redcap_url

    message("Phase 3: loading data for resident ", rec_id, "...")

    future_promise({
      gmed::load_rdm_for_resident(
        rdm_token   = token,
        redcap_url  = url,
        record_id   = rec_id,
        raw_or_label = "raw"
      )
    }, globals  = list(token = token, url = url, rec_id = rec_id),
       packages = c("gmed", "httr", "jsonlite"),
       seed     = NULL) %...>% (function(result) {
      resident_rv$store <- result
      resident_rv$ready <- TRUE
      message("Phase 3 done — resident ", rec_id)
    }) %...!% (function(err) {
      message("Phase 3 error for ", rec_id, ": ", conditionMessage(err))
      # No full-cohort fallback any more (that load was the crash source);
      # rdm_data() req()s resident_rv$ready, so the page shows the loading
      # state rather than stale cohort-wide data on a Phase 3 failure.
    })

    NULL
  })

  # ── Navigation ─────────────────────────────────────────────────────────────
  observeEvent(input$nav_block, {
    req(values$authenticated)
    values$nav <- input$nav_block
  })

  observeEvent(input$nav_back, {
    values$nav <- "home"
  })

  observeEvent(input$sign_out, {
    values$authenticated <- FALSE
    values$resident      <- NULL
    values$nav           <- "login"
  })

  # ── Shared reactives passed to every module ────────────────────────────────
  # Priority: Phase 3 (per-resident, fast) > Phase 2 (full cohort, slow).
  # When Phase 2 finishes, enriches Phase 3 data with cohort stats in-place.
  rdm_data <- reactive({
    req(values$authenticated, resident_rv$ready)
    rd <- resident_rv$store
    # Splice in cohort peer medians from the nightly app_cache (loaded in
    # Phase 2 via gmed::load_cached_medians). milestone_workflow is left NULL
    # on purpose — mod_milestones builds this resident's workflow from their
    # own forms via create_milestone_workflow_from_dict().
    if (!is.null(historical_medians_store) && length(historical_medians_store) > 0)
      rd$historical_medians <- historical_medians_store
    rd
  })

  resident_id    <- reactive({ req(values$resident); values$resident$record_id })
  faculty_roster <- reactive({ req(values$authenticated, data_ready()); faculty_roster_store })
  # Phase 1 store (fast) is enough for a name search — don't make the picker
  # wait on the slower Phase 2 full load.
  all_residents  <- reactive({ req(values$authenticated, residents_ready()); residents_store })

  # ── Module servers (initialized once; guard internally with req()) ─────────
  mod_evaluations_server( "evaluations",  rdm_data = rdm_data, resident_id = resident_id)
  mod_learning_server(    "learning",     rdm_data = rdm_data, resident_id = resident_id)
  mod_milestones_server(  "milestones",   rdm_data = rdm_data, resident_id = resident_id)
  # One scholarship store for the Scholarship page and the self-eval's
  # embedded copy, so edits in either show in both.
  schol_store <- reactiveVal(NULL)
  observeEvent(resident_id(), schol_store(NULL), ignoreInit = TRUE)
  mod_scholarship_server( "scholarship",  rdm_data = rdm_data, resident_id = resident_id,
                          store = schol_store)
  gmed::mod_faculty_eval_server("faculty_eval", rdm_data = rdm_data, resident_id = resident_id,
                          faculty_roster_r = faculty_roster,
                          rdm_token = app_config$rdm_token, redcap_url = app_config$redcap_url,
                          fac_token = app_config$fac_token)
  amiontools::mod_peer_review_entry_server("peer_review", resident_id = resident_id,
                          all_residents_r = all_residents,
                          rdm_token = app_config$rdm_token, redcap_url = app_config$redcap_url)
  mod_self_eval_server(   "self_eval",    rdm_data = rdm_data, resident_id = resident_id,
                          schol_store = schol_store)
  amiontools::mod_attendance_server(  "attendance",   rdm_data = rdm_data, resident_id = resident_id,
                          rdm_token = app_config$rdm_token, redcap_url = app_config$redcap_url)
  mod_schedule_server(    "schedule",     resident_id = resident_id)
  mod_duty_hours_server(  "duty_hours",   resident_id = resident_id)
  mod_resources_server(   "resources")

  # ── Main view ──────────────────────────────────────────────────────────────
  output$main_view <- renderUI({

    # ── LOGIN ────────────────────────────────────────────────────────────────
    if (!values$authenticated) {
      return(mod_auth_page_ui())
    }

    state <- values$nav

    # ── Shared resident metadata ──────────────────────────────────────────────
    res        <- values$resident
    res_name   <- if (!is.null(res[["name"]])) res[["name"]] else "Resident"
    res_level  <- if (!is.null(res[["Level"]])) res[["Level"]] else ""
    coach_code <- res[["coach"]]
    coach_name <- if (!is.null(coach_code) && !is.na(coach_code) && nzchar(as.character(coach_code)))
                    get_coach_name_from_code(coach_code) else NULL

    sign_out_btn <- tags$button(
      class   = "btn btn-sm btn-outline-danger ms-2",
      onclick = "Shiny.setInputValue('sign_out', Math.random(), {priority:'event'})",
      tags$i(class = "bi bi-box-arrow-right me-1"), "Sign Out"
    )

    # ── HOME ─────────────────────────────────────────────────────────────────
    if (state == "home") {
      level_str <- if (nzchar(res_level)) paste0(" \u00b7 ", res_level) else ""
      coach_str <- if (!is.null(coach_name)) paste0(" \u00b7 Coach: ", coach_name) else ""

      return(tagList(
        div(class = "d-flex justify-content-end mb-n2", sign_out_btn),
        # roundsui-integration-test branch: gmed_nav_blocks() -> roundsui_nav_blocks(),
        # resident_nav_blocks_roundsui (Font Awesome icons) instead of the
        # Bootstrap Icons resident_nav_blocks used elsewhere in this file.
        roundsui::roundsui_nav_blocks(
          blocks   = resident_nav_blocks_roundsui,
          title    = paste0("Welcome, ", res_name),
          subtitle = paste0("Internal Medicine \u00b7 Saint Louis University", level_str, coach_str),
          input_id = "nav_block"
        )
      ))
    }

    # ── SECTION ──────────────────────────────────────────────────────────────
    block_info    <- Filter(function(b) b$id == state, resident_nav_blocks)
    section_label <- if (length(block_info)) block_info[[1]]$label else state
    section_icon  <- if (length(block_info)) block_info[[1]]$icon  else "grid"

    tagList(

      # Back / breadcrumb bar
      div(
        class = "d-flex align-items-center mb-4",
        style = paste(
          "background: white;",
          "border-radius: 10px;",
          "padding: 10px 16px;",
          "box-shadow: 0 2px 8px rgba(0,61,92,0.07);",
          "border-left: 4px solid var(--roundsui-accent, #3355D8);"
        ),
        tags$button(
          class   = "btn btn-sm btn-outline-secondary me-3",
          onclick = "Shiny.setInputValue('nav_back', Math.random(), {priority: 'event'})",
          tags$i(class = "bi bi-arrow-left me-1"), "Home"
        ),
        tags$i(
          class = paste0("bi bi-", section_icon, " me-2"),
          style = "color: var(--roundsui-accent, #3355D8); font-size: 1.15rem;"
        ),
        tags$span(
          section_label,
          style = "font-weight: 700; font-size: 1.1rem; color: var(--roundsui-accent, #3355D8);"
        ),
        # Right side: resident name + coach + sign out
        div(
          class = "ms-auto d-flex align-items-center gap-2",
          div(
            style = "text-align:right; font-size:0.875rem; line-height:1.4;",
            tags$div(style = "font-weight:600; color:var(--roundsui-accent, #3355D8);", res_name),
            if (!is.null(coach_name))
              tags$div(style = "font-size:0.8rem; color:var(--roundsui-ink-muted, #5B6472);", paste0("Coach: ", coach_name))
          ),
          sign_out_btn
        )
      ),

      # Module content
      switch(state,
        evaluations  = mod_evaluations_ui("evaluations"),
        learning     = mod_learning_ui("learning"),
        milestones   = mod_milestones_ui("milestones"),
        scholarship  = mod_scholarship_ui("scholarship"),
        faculty_eval = gmed::mod_faculty_eval_ui("faculty_eval"),
        peer_review  = amiontools::mod_peer_review_entry_ui("peer_review"),
        self_eval    = mod_self_eval_ui("self_eval"),
        attendance   = amiontools::mod_attendance_ui("attendance"),
        schedule     = mod_schedule_ui("schedule"),
        duty_hours   = mod_duty_hours_ui("duty_hours"),
        resources    = mod_resources_ui("resources"),
        div("Unknown section")
      )
    )
  })
}

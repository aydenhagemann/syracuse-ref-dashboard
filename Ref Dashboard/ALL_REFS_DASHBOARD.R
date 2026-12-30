library(tidyverse)
library(shiny)
library(shinyWidgets)
library(shinydashboard)
library(glue)
library(gt)
library(scales)

role_season <- read.csv("ref_season_roles.csv")
syr_games   <- read.csv("ref_syr_games.csv")

foul_cols <- c("personal_foul", "shooting_foul", "offensive_foul",
               "non_shooting_foul", "technical_foul")

season_label <- function(y) paste0(y - 1, "-", substr(y, 3, 4))
this_season  <- max(role_season$season)
first_season <- min(role_season$season)

window_choices <- setNames(
  c("1", "3", "5", "career"),
  c(paste0("This season (", season_label(this_season), ")"),
    "Last 3 seasons", "Last 5 seasons",
    paste0("Career (since ", season_label(first_season), ")"))
)

col_labels <- c(
  "Official" = "Official", "games" = "Games", "role" = "Role",
  "personal_foul" = "Pers. Foul", "shooting_foul" = "Shoot. Foul",
  "offensive_foul" = "Off. Foul", "non_shooting_foul" = "Non-Shoot. Foul",
  "technical_foul" = "Tech. Foul",
  "CC" = "CC", "Ref" = "Ref", "Ump" = "Ump",
  "Record" = "Record", "Win_Per" = "Win %",
  "Avg_Fouls" = "Avg Fouls", "Avg_Fouls_Opp" = "Avg Fouls Opp",
  "Foul_Diff" = "Foul Diff"
)

foul_higher_cols <- c("personal_foul", "shooting_foul", "offensive_foul",
                      "non_shooting_foul", "technical_foul", "Avg_Fouls")

# Every table the app needs for one time window. Rates are total fouls / total games.
build_window <- function(w) {
  start <- if (w == "career") first_season else this_season - as.integer(w) + 1
  rs <- role_season %>% filter(season >= start)

  sum_rates <- function(d) {
    d %>%
      summarise(across(all_of(c("games", foul_cols)), sum), .groups = "drop") %>%
      mutate(across(all_of(foul_cols), ~ round(.x / games, 2)))
  }
  total   <- rs %>% group_by(Official) %>% sum_rates()
  by_role <- rs %>% group_by(Official, role) %>% sum_rates()

  common_role <- by_role %>%
    group_by(Official) %>%
    slice_max(order_by = games, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    mutate(role_clean = str_replace(role, "\\.", " ")) %>%
    select(Official, role_clean)

  span <- rs %>%
    group_by(Official) %>%
    summarise(first = min(season), last = max(season), .groups = "drop")

  syr <- syr_games %>%
    filter(season >= start) %>%
    group_by(Official) %>%
    summarise(
      games = n(),
      CC = sum(role == "Crew.Chief"), Ref = sum(role == "Referee"), Ump = sum(role == "Umpire"),
      wins = sum(syr_win),
      Record = paste0(wins, "-", games - wins),
      Win_Per = round(wins / games * 100, 1),
      Avg_Fouls = round(mean(syr_fouls, na.rm = TRUE), 1),
      Avg_Fouls_Opp = round(mean(opp_fouls, na.rm = TRUE), 1),
      Foul_Diff = round(mean(syr_fouls - opp_fouls, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    select(-wins)

  refs <- total %>%
    mutate(last_name = sub(".*\\s", "", Official)) %>%
    arrange(last_name) %>%
    pull(Official)

  list(total = total, by_role = by_role, common_role = common_role,
       span = span, syr = syr, refs = refs)
}

window_data <- setNames(lapply(window_choices, build_window), window_choices)
ref_sorted  <- window_data[["1"]]$refs

name_to_photo <- function(name) {
  fname <- name %>%
    tolower() %>%
    str_replace_all("\\.", "") %>%
    str_replace_all("'", "") %>%
    str_replace_all("\\s+", "_")
  paste0(fname, ".jpg")
}

ui <- dashboardPage(
  skin = "black",
  title = "Syracuse Referee Dashboard",
  dashboardHeader(
    title = tags$div(
      style = "display: flex; align-items: center; gap: 12px; width: 100%; justify-content: center;",
      tags$img(
        src = "https://th.bing.com/th/id/OIP.zo0BJDCllBgzUKK2NlgJ4gHaEK?w=305&h=180&c=7&r=0&o=7&dpr=1.5&pid=1.7&rm=3",
        style = "height: 36px; filter: drop-shadow(1px 1px 2px rgba(0,0,0,0.4));"
      ),
      tags$span("Referee Dashboard",
                style = "font-weight: bold; font-size: 18px; color: white; font-family: 'Times New Roman', serif;")
    ),
    titleWidth = 350
  ),

  dashboardSidebar(
    width = 240,
    tags$head(tags$style(HTML("
      body, .content-wrapper, .sidebar, .main-header,
      .bootstrap-select .btn, .bootstrap-select .dropdown-menu li a,
      .well h4, .ref-subtitle, .placeholder-msg, .no-syr-data, .ref-tendency {
        font-family: 'Times New Roman', serif !important;
      }
      .main-sidebar, .left-side { background-color: #0a1628 !important; }
      .sidebar { padding-top: 20px; }
      .well {
        background-color: #0f2044; border: 2px solid #F76900;
        border-radius: 8px; padding: 10px 12px; margin: 6px 10px;
      }
      .well h4 { color: #F76900; font-size: 13px; font-weight: bold; margin: 0 0 6px 0; letter-spacing: 0.5px; text-transform: uppercase; }
      .bootstrap-select .btn { background-color: white !important; color: #222 !important; border: 1px solid #ccc; font-size: 13px; }
      .bootstrap-select .dropdown-menu { max-height: 350px !important; }
      .bootstrap-select .dropdown-menu li a { color: #333 !important; font-size: 13px; padding: 6px 12px; }
      .bootstrap-select .dropdown-menu li.selected a { background-color: #F76900 !important; color: white !important; }
      .bootstrap-select .dropdown-menu li a:hover { background-color: #e8e8e8 !important; color: #222 !important; }
      .content-wrapper { background-color: #e9e9e9; }
      .section-header {
        color: #0a1628; font-size: 20px; font-weight: bold;
        border-bottom: 3px solid #F76900; padding-bottom: 6px; margin-top: 24px;
      }
      .main-header .navbar { background-color: #0a1628 !important; }
      .main-header .logo { background-color: #0a1628 !important; }
      .skin-black .main-header .logo:hover { background-color: #0a1628 !important; }
      .main-header .logo > div { justify-content: center !important; }
      .main-header .sidebar-toggle { color: white !important; }
      .sidebar > :first-child { margin-top: 45px !important; }
      .ref-box {
        background: white; border: 1px solid #ccc; border-radius: 6px;
        padding: 16px 20px; margin-bottom: 16px;
        box-shadow: 0 2px 4px rgba(0,0,0,0.1);
      }
      .ref-header {
        display: flex; align-items: center; gap: 16px;
        margin-bottom: 14px; padding-bottom: 10px; border-bottom: 1px solid #eee;
      }
      .ref-photo {
        width: 70px; height: 70px; border-radius: 50%;
        object-fit: cover; border: 2px solid #0a1628;
      }
      .ref-photo-placeholder {
        width: 70px; height: 70px; border-radius: 50%;
        background-color: #ddd; display: flex; align-items: center;
        justify-content: center; color: #999; font-size: 24px;
        border: 2px solid #0a1628;
      }
      .ref-info h4 { margin: 0 0 2px 0; font-size: 26px; color: #0a1628; font-weight: bold; }
.ref-info .ref-subtitle { margin: 0; color: #666; font-size: 18px; }
.ref-tendency { color: #444; font-size: 18px;
      }
      .placeholder-msg { color: #999; font-size: 14px; font-style: italic; padding: 30px; text-align: center; }
      .no-syr-data { text-align: center; color: #999; font-style: italic; padding: 12px; font-size: 13px; }
      .btn-warning { background-color: #F76900; border-color: #F76900; color: white; font-size: 11px; margin-top: 4px; }
      .btn-warning:hover { background-color: #d45a00; border-color: #d45a00; }
      hr { border-top: 1px solid #ccc; margin: 8px 0; }
    "))),

    wellPanel(
      h4("Seasons"),
      pickerInput("window", label = NULL, choices = window_choices, selected = "1")
    ),
    wellPanel(
      h4("Crew Chief"),
      pickerInput("cc_choice", label = NULL,
                  choices = c("Select..." = "", ref_sorted),
                  options = list(`live-search` = TRUE, `none-selected-text` = "Search...")),
      actionButton("clear_cc", "Clear", class = "btn-warning btn-sm")
    ),
    wellPanel(
      h4("Referee"),
      pickerInput("ref_choice", label = NULL,
                  choices = c("Select..." = "", ref_sorted),
                  options = list(`live-search` = TRUE, `none-selected-text` = "Search...")),
      actionButton("clear_ref", "Clear", class = "btn-warning btn-sm")
    ),
    wellPanel(
      h4("Umpire"),
      pickerInput("ump_choice", label = NULL,
                  choices = c("Select..." = "", ref_sorted),
                  options = list(`live-search` = TRUE, `none-selected-text` = "Search...")),
      actionButton("clear_ump", "Clear", class = "btn-warning btn-sm")
    )
  ),

  dashboardBody(
    tags$h3(class = "section-header", "Crew Chief"),
    uiOutput("cc_section"),
    hr(),
    tags$h3(class = "section-header", "Referee"),
    uiOutput("ref_section"),
    hr(),
    tags$h3(class = "section-header", "Umpire"),
    uiOutput("ump_section")
  )
)

server <- function(input, output, session) {

  win <- reactive(window_data[[input$window]])

  # Only list refs who worked in the chosen window, but keep whoever is already selected
  observeEvent(input$window, {
    for (id in c("cc_choice", "ref_choice", "ump_choice")) {
      current <- input[[id]]
      refs <- win()$refs
      if (nzchar(current) && !(current %in% refs)) refs <- c(current, refs)
      updatePickerInput(session, id, choices = c("Select..." = "", refs), selected = current)
    }
  }, ignoreInit = TRUE)

  style_gt_table <- function(data, title_text, full_data,
                             games_col = "games", min_games = 10, hide_cols = NULL) {
    if (is.null(data) || nrow(data) == 0) return(NULL)
    numeric_cols <- names(data)[sapply(data, is.numeric)]
    meets_threshold <- data[[games_col]] >= min_games
    if (meets_threshold) {
      filt <- full_data %>% filter(!!sym(games_col) >= min_games)
      pct_row <- data[1, ]
      pct_row$Official <- "Percentile"
      for (col in names(data)) {
        if (col != "Official" && !(col %in% numeric_cols)) pct_row[[col]] <- "-"
      }
      for (col in numeric_cols) {
        vals <- c(filt[[col]], data[[col]])
        pct_row[[col]] <- round(percent_rank(vals)[length(vals)] * 100)
      }
      data_out <- bind_rows(data, pct_row)
    } else {
      data_out <- data
    }
    labels <- list()
    for (nm in names(data_out)) {
      if (nm %in% names(col_labels)) labels[[nm]] <- col_labels[[nm]]
      else labels[[nm]] <- nm %>% gsub("_", " ", .) %>% tools::toTitleCase()
    }
    tbl <- gt(data_out) %>%
      cols_label(.list = labels) %>%
      tab_header(title = md(glue("**{title_text}**"))) %>%
      tab_options(
          table.font.size = px(18), heading.title.font.size = px(20),
        heading.padding = px(8), data_row.padding = px(6),
        column_labels.font.size = px(15),
        column_labels.background.color = "#0a1628",
        column_labels.font.weight = "bold",
        table.width = pct(100),
        table.font.names = c("Times New Roman", "serif")
      )
    if (!is.null(hide_cols)) {
      for (hc in hide_cols) {
        if (hc %in% names(data_out)) tbl <- tbl %>% cols_hide(columns = all_of(hc))
      }
    }
    if (meets_threshold && length(numeric_cols) > 0) {
      for (col in numeric_cols) {
        if (col %in% foul_higher_cols) pal <- c("#1a9850", "#fee08b", "#d73027")
        else pal <- c("#d73027", "#fee08b", "#1a9850")
        tbl <- tbl %>% data_color(
          columns = all_of(col), rows = 2,
          colors = col_numeric(palette = pal, domain = c(0, 100))
        )
      }
      tbl <- tbl %>%
        fmt_number(columns = where(is.numeric), rows = 2, decimals = 0) %>%
        tab_style(style = cell_text(style = "italic", weight = "bold"),
                  locations = cells_body(rows = 2))
    }
    tbl
  }

  build_subtitle <- function(official_name) {
    info <- win()$total %>% filter(Official == official_name)
    role_info <- win()$common_role %>% filter(Official == official_name)
    span <- win()$span %>% filter(Official == official_name)
    if (nrow(info) == 0) return("")
    role_txt <- if (nrow(role_info) > 0) role_info$role_clean[1] else "N/A"
    years <- if (span$first == span$last) season_label(span$last)
             else paste(season_label(span$first), "to", season_label(span$last))
    glue("{info$games[1]} games | Most often: {role_txt} | {years}")
  }

  build_tendency <- function(official_name, role_name, role_label) {
    role_data <- win()$by_role %>% filter(Official == official_name, role == role_name)
    if (nrow(role_data) == 0 || role_data$games < 5) return("")
    role_pool <- win()$by_role %>% filter(role == role_name, games >= 5)

    pcts <- list()
    for (col in c("personal_foul", "shooting_foul", "offensive_foul", "non_shooting_foul", "technical_foul")) {
      vals <- c(role_pool[[col]], role_data[[col]])
      pcts[[col]] <- round(percent_rank(vals)[length(vals)] * 100)
    }

    overall_pct <- pcts[["personal_foul"]]
    foul_labels <- c(
      "shooting_foul" = "shooting fouls", "offensive_foul" = "offensive fouls",
      "non_shooting_foul" = "non-shooting fouls", "technical_foul" = "technicals"
    )

    high <- c(); low <- c()
    for (col in names(foul_labels)) {
      p <- pcts[[col]]
      if (p >= 80) high <- c(high, foul_labels[[col]])
      if (p <= 20) low <- c(low, foul_labels[[col]])
    }

    role_lbl <- tolower(role_label)
    if (overall_pct >= 75) {
      base <- glue("Heavy whistle \u2014 calls more fouls than {overall_pct}% of {role_lbl}s")
      if (length(high) > 0) base <- glue("{base}, especially {paste(high, collapse = ' and ')}")
    } else if (overall_pct <= 25) {
      base <- glue("Light whistle \u2014 calls fewer fouls than {100 - overall_pct}% of {role_lbl}s")
      if (length(low) > 0) base <- glue("{base}, particularly low on {paste(low, collapse = ' and ')}")
    } else if (length(high) > 0 || length(low) > 0) {
      parts <- c()
      if (length(high) > 0) parts <- c(parts, glue("above average on {paste(high, collapse = ' and ')}"))
      if (length(low) > 0) parts <- c(parts, glue("below average on {paste(low, collapse = ' and ')}"))
      base <- glue("Average overall but {paste(parts, collapse = ', ')}")
    } else {
      base <- paste0("Middle of the pack across the board \u2014 no strong lean in any direction")
    }
    paste0(base, ".")
  }

  build_photo_tag <- function(official_name) {
    fname <- name_to_photo(official_name)
    fpath <- file.path("www", fname)
    if (file.exists(fpath)) {
      tags$img(class = "ref-photo", src = fname)
    } else {
      initials <- official_name %>% str_split("\\s+") %>% .[[1]] %>% substr(1, 1) %>% paste0(collapse = "")
      tags$div(class = "ref-photo-placeholder", initials)
    }
  }

  observeEvent(input$clear_cc,  updatePickerInput(session, "cc_choice",  selected = ""))
  observeEvent(input$clear_ref, updatePickerInput(session, "ref_choice", selected = ""))
  observeEvent(input$clear_ump, updatePickerInput(session, "ump_choice", selected = ""))

  mk <- function(id, role_name) {
    list(
      total = reactive({ req(nzchar(input[[id]])); win()$total %>% filter(Official == input[[id]]) }),
      role  = reactive({ req(nzchar(input[[id]])); win()$by_role %>% filter(Official == input[[id]], role == role_name) }),
      syr   = reactive({
        req(nzchar(input[[id]]))
        d <- win()$syr %>% filter(Official == input[[id]])
        if (nrow(d) == 0) NULL else d
      })
    )
  }

  cc  <- mk("cc_choice",  "Crew.Chief")
  ref <- mk("ref_choice", "Referee")
  ump <- mk("ump_choice", "Umpire")

  render_section <- function(r, prefix, id, role_label, role_filter) {
    output[[paste0(prefix, "_section")]] <- renderUI({
      if (!nzchar(input[[id]])) {
        return(tags$div(class = "placeholder-msg", "Select an official from the sidebar"))
      }
      if (!(input[[id]] %in% win()$total$Official)) {
        return(tags$div(class = "placeholder-msg",
                        paste(input[[id]], "has no games in this window. Try a longer one.")))
      }
      sub_text <- build_subtitle(input[[id]])
      photo_tag <- build_photo_tag(input[[id]])
      tendency_text <- build_tendency(input[[id]], role_filter, role_label)

      tags$div(class = "ref-box",
        tags$div(class = "ref-header",
          photo_tag,
          tags$div(class = "ref-info",
            tags$h4(input[[id]]),
            tags$p(class = "ref-subtitle", sub_text)
          )
        ),
        if (nzchar(tendency_text)) tags$p(class = "ref-tendency", tendency_text),
        fluidRow(
          column(6, gt_output(paste0(prefix, "_total_table"))),
          column(6, gt_output(paste0(prefix, "_role_table")))
        ),
        fluidRow(
          column(6, uiOutput(paste0(prefix, "_syr_section")))
        )
      )
    })

    output[[paste0(prefix, "_total_table")]] <- render_gt({
      req(r$total())
      style_gt_table(r$total(), glue("Total Calls: {input[[id]]}"),
                     win()$total, games_col = "games", min_games = 5)
    })
    output[[paste0(prefix, "_role_table")]] <- render_gt({
      req(r$role())
      style_gt_table(r$role(), glue("Calls as {role_label}: {input[[id]]}"),
                     win()$by_role %>% filter(role == role_filter),
                     games_col = "games", min_games = 5, hide_cols = "role")
    })
    output[[paste0(prefix, "_syr_section")]] <- renderUI({
      d <- r$syr()
      if (is.null(d)) {
        tags$div(class = "no-syr-data", "No Syracuse games for this official in this window")
      } else {
        gt_output(paste0(prefix, "_syr_table"))
      }
    })
    output[[paste0(prefix, "_syr_table")]] <- render_gt({
      d <- r$syr(); req(d)
      style_gt_table(d, glue("Syracuse Games: {input[[id]]}"),
                     win()$syr, games_col = "games", min_games = 3)
    })
  }

  render_section(cc,  "cc",  "cc_choice",  "Crew Chief", "Crew.Chief")
  render_section(ref, "ref", "ref_choice", "Referee",     "Referee")
  render_section(ump, "ump", "ump_choice", "Umpire",      "Umpire")
}

shinyApp(ui = ui, server = server)

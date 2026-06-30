library(shiny)
library(shinydashboard)
library(jsonlite)
library(dplyr)
library(stringr)
library(DT)
library(tidyr)
library(purrr)

MATRIX_JSON <- "C:/mma_pricing_data/ufc_matrix.json"
MENU_JSON   <- "C:/mma_pricing_data/event_menu.json"
ID_JSON     <- "C:/mma_pricing_data/target_id.json"

ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title = "UFC Odds Matrix"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Live Odds Grid", tabName = "grid_tab", icon = icon("th")),
      hr(),
      tags$div(style = "padding: 0 15px;",
               selectInput("selected_card", label = tags$span(icon("layer-group"), " Choose Event Fight Card", style = "color: #b8c7ce; font-weight: bold;"), 
                           choices = c("All Events Combined" = "ALL"), selected = "ALL"),
               hr(),
               tags$details(open = TRUE, style = "margin-bottom: 15px; cursor: pointer; color: #b8c7ce;",
                            tags$summary(tags$span(icon("desktop"), " 1. Display Bookmakers", style = "font-weight: bold; font-size: 14px; margin-left: 5px;")),
                            tags$div(style = "padding-top: 10px; padding-left: 10px; max-height: 250px; overflow-y: auto;",
                                     uiOutput("display_book_filter_ui")
                            )
               )
      ),
      hr(),
      actionButton("refresh", "Refresh Selected Odds", icon = icon("sync"), class = "btn-success", style = "margin: 15px; width: 85%;")
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        #custom-progress-bar {
          position: fixed;
          top: 50px; /* Right underneath header */
          left: 0;
          width: 0%;
          height: 4px;
          background-color: #2ecc71 !important; /* Green loading bar */
          z-index: 99999;
          transition: width 0.2s ease, opacity 0.4s ease;
          opacity: 0;
          box-shadow: 0 0 8px #2ecc71;
        }
        .box-header .box-title { color: #ffffff !important; font-weight: bold !important; font-size: 18px !important; }
        .content-wrapper { background-color: #111c24 !important; color: #ffffff; }
        .box { background: #1a2630 !important; border-top: none !important; }
        .dataTables_wrapper { color: #ffffff !important; }
        table.dataTable tbody tr { background-color: #1a2630 !important; color: #e1e7ed !important; }
        table.dataTable tbody tr:hover { background-color: #243442 !important; }
        .matchup-container { font-family: 'Source Sans Pro', sans-serif; line-height: 1.6; padding: 4px 0; }
        .fighter-top { font-weight: bold; color: #e1e7ed; font-size: 13px; }
        .fighter-bottom { font-weight: bold; color: #e1e7ed; font-size: 13px; border-top: 1px dashed #243442; margin-top: 4px; padding-top: 4px; }
        .event-tag { color: #00ffaa; font-weight: bold; font-size: 11px; text-transform: uppercase; letter-spacing: 0.5px; }
        .odds-cell { text-align: center; font-family: monospace; line-height: 1.6; padding: 4px 0; font-size: 13px; }
        .odds-top { color: #e1e7ed; }
        .odds-bottom { color: #e1e7ed; border-top: 1px dashed #243442; margin-top: 4px; padding-top: 4px; }
        .mean-cell { text-align: center; font-family: monospace; line-height: 1.6; padding: 4px 0; font-size: 13px; font-weight: bold; background-color: #1e2d3a; }
        .mean-top { color: #ffcc00; }
        .mean-bottom { color: #ffcc00; border-top: 1px dashed #243442; margin-top: 4px; padding-top: 4px; }
        .empty-cell { color: #506375; text-align: center; font-family: monospace; padding-top: 12px; }
        .selectize-input { background: #1a2630 !important; color: #ffffff !important; border: 1px solid #243442 !important; }
        .selectize-dropdown { background: #1a2630 !important; color: #ffffff !important; }
        .selectize-dropdown .active { background: #243442 !important; color: #ffffff !important; }
        
        /* Dropdown Sub-Table Styling */
        td.details-control { text-align: center; cursor: pointer; color: #00ffaa; font-size: 13px; font-weight: bold; }
        tr.shown td.details-control { color: #ff3366; }
        .child-row-table { background: #151f28 !important; width: 100%; border: 1px solid #243442; margin: 10px 0; }
        .child-row-table th { background: #1e2c38; color: #00ffaa; font-size: 12px; padding: 6px; text-align: center; }
        .child-row-table th:first-child { text-align: left; }
        .child-row-table td { padding: 6px; border-bottom: 1px solid #1a2630; font-size: 12px; color: #e1e7ed !important; }
        .child-row-mean-cell { text-align: center; font-family: monospace; line-height: 1.6; padding: 4px 0; font-size: 12px; font-weight: bold; background-color: #1e2d3a; }
      ")),
      
      tags$script(HTML("
        $(document).ready(function() {
          if ($('#custom-progress-bar').length === 0) {
            $('body').append('<div id=\"custom-progress-bar\"></div>');
          }
        });

        // Initialize progress bar visibility
        Shiny.addCustomMessageHandler('start_progress', function(message) {
          $('#custom-progress-bar').stop(true, true).css({'width': '0%', 'opacity': '1'});
        });

        // Receive calculated percentages directly from the R loop
        Shiny.addCustomMessageHandler('update_progress', function(message) {
          $('#custom-progress-bar').stop(true, false).animate({ width: message.pct + '%' }, 150);
        });

        // Terminate cleanly when DT finishes rendering the updated UI data lines
        $(document).on('processing.dt', '#matrix_table', function(e, settings, processing) {
          if (!processing) {
            $('#custom-progress-bar').stop(true, false).animate({ width: '100%' }, 150, function() {
              $(this).animate({ opacity: 0 }, 400);
            });
          }
        });
      "))
    ),
    tabItems(
      tabItem(tabName = "grid_tab",
              fluidRow(
                box(title = textOutput("event_title_ui"), width = 12, solidHeader = TRUE,
                    DTOutput("matrix_table"))
              )
      )
    )
  )
)

server <- function(input, output, session) {
  
  raw_fight_data <- reactiveVal(NULL)
  event_name_str <- reactiveVal("UFC Master Board")
  
  update_menu_options <- function() {
    if (file.exists(MENU_JSON)) {
      menu_data <- tryCatch(jsonlite::fromJSON(MENU_JSON), error = function(e) NULL)
      if (!is.null(menu_data) && nrow(menu_data) > 0) {
        choice_list <- c("All Events Combined" = "ALL", setNames(menu_data$event_id, menu_data$event_name))
        current_selection <- isolate(input$selected_card)
        if(is.null(current_selection) || current_selection == "") current_selection <- "ALL"
        updateSelectInput(session, "selected_card", choices = choice_list, selected = current_selection)
      }
    }
  }
  
  read_local_matrix <- function() {
    if (file.exists(MATRIX_JSON)) {
      df <- tryCatch(jsonlite::fromJSON(MATRIX_JSON, simplifyVector = TRUE), error = function(e) NULL)
      if (!is.null(df) && nrow(df) > 0) {
        if(isolate(input$selected_card) == "ALL") {
          event_name_str("All Upcoming Contests Matrix")
        } else {
          event_name_str(df$event_name[1])
        }
        raw_fight_data(df)
        return(TRUE)
      }
    }
    return(FALSE)
  }
  
  session$onFlushed(function() {
    session$sendCustomMessage("start_progress", list())
    read_local_matrix()
    update_menu_options()
    
    if (file.exists("fetch_all_cards.R")) {
      tryCatch({
        source("fetch_all_cards.R", local = environment())
        read_local_matrix()
        update_menu_options()
      }, error = function(e) {
        showNotification(paste("Initial Master Scrape Error:", e$message), type = "error")
      })
    }
  }, once = TRUE)
  
  observeEvent(input$selected_card, {
    req(input$selected_card, input$selected_card != "")
    session$sendCustomMessage("start_progress", list())
    if (input$selected_card == "ALL") {
      read_local_matrix()
    } else {
      showNotification("Loading chosen event data lines...", type = "message", id = "switch_load", duration = NULL)
      tryCatch({
        state_payload <- list(target_event_id = input$selected_card)
        writeLines(jsonlite::toJSON(state_payload, pretty = TRUE), ID_JSON)
        
        source("fetch_mma_odds.R", local = environment())
        read_local_matrix()
        removeNotification("switch_load")
      }, error = function(e) {
        removeNotification("switch_load")
        showNotification(paste("Failed switching card:", e$message), type = "error")
      })
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$refresh, {
    req(input$selected_card)
    session$sendCustomMessage("start_progress", list())
    showNotification("Syncing live lines with data backend endpoints...", type = "message", id = "ref", duration = NULL)
    tryCatch({
      if (input$selected_card == "ALL") {
        source("fetch_mma_odds.R", local = environment())
      } else {
        state_payload <- list(target_event_id = input$selected_card)
        writeLines(jsonlite::toJSON(state_payload, pretty = TRUE), ID_JSON)
        source("fetch_mma_odds.R", local = environment())
      }
      read_local_matrix()
      update_menu_options()
      removeNotification("ref")
      showNotification("Matrix Updated Successfully!", type = "default")
    }, error = function(e) {
      removeNotification("ref")
      showNotification(paste("Refresh Failed:", e$message), type = "error")
    })
  })
  
  output$event_title_ui <- renderText({ event_name_str() })
  
  output$display_book_filter_ui <- renderUI({
    req(raw_fight_data())
    available_books <- unique(raw_fight_data()$sportsbook)
    available_books <- sort(available_books[!is.na(available_books) & available_books != "N/A"])
    if(length(available_books) == 0) return(tags$p("No bookmakers found.", style="color:#506375;"))
    defaults <- intersect(available_books, c("DraftKings", "FanDuel", "Pinnacle", "BetMGM", "Bovada", "BetOnline"))
    if(length(defaults) == 0) defaults <- available_books[1:min(5, length(available_books))]
    checkboxGroupInput("display_books", label = NULL, choices = available_books, selected = defaults)
  })
  
  format_odds_cell <- function(top, bottom, is_mean = FALSE) {
    if(is.na(top) && is.na(bottom)) return('<div class="empty-cell">—</div>')
    t_str <- if(!is.na(top) && top > 0) paste0("+", top) else as.character(top)
    b_str <- if(!is.na(bottom) && bottom > 0) paste0("+", bottom) else as.character(bottom)
    
    class_prefix <- if(is_mean) "mean" else "odds"
    paste0('<div class="', class_prefix, '-cell">',
           '<div class="', class_prefix, '-top">', t_str, '</div>',
           '<div class="', class_prefix, '-bottom">', b_str, '</div></div>')
  }
  
  output$matrix_table <- renderDT({
    req(raw_fight_data(), input$display_books)
    
    long_data <- raw_fight_data()
    display_books <- input$display_books
    
    if (input$selected_card != "ALL" && "event_pk" %in% colnames(long_data)) {
      long_data <- long_data %>% filter(event_pk == input$selected_card)
    }
    
    if (nrow(long_data) == 0) return(NULL)
    
    prop_data <- long_data %>% 
      filter(bet_type == "Prop" & market != "To Win")
    
    nested_props_json <- tibble(fight_slug = character())
    
    if (nrow(prop_data) > 0) {
      nested_props_json <- prop_data %>%
        filter(sportsbook %in% display_books) %>%
        arrange(fight_slug, market, sportsbook, selection) %>%
        group_by(fight_slug, market, sportsbook) %>%
        summarise(
          sel_1 = first(selection),
          sel_2 = nth(selection, 2, default = "No Option"),
          odds_1 = first(odds),
          odds_2 = nth(odds, 2, default = NA_real_),
          .groups = "drop"
        ) %>%
        group_by(fight_slug, market) %>%
        mutate(
          mean_1 = round(mean(odds_1, na.rm = TRUE), 0),
          mean_2 = round(mean(odds_2, na.rm = TRUE), 0),
          final_label_1 = first(sel_1),
          final_label_2 = first(sel_2)
        ) %>%
        ungroup() %>%
        mutate(token = paste0(odds_1, "|", odds_2)) %>%
        pivot_wider(id_cols = c(fight_slug, market, final_label_1, final_label_2, mean_1, mean_2),
                    names_from = sportsbook, values_from = token) %>%
        group_by(fight_slug) %>%
        nest(props = -fight_slug) %>%
        mutate(props_json = map_chr(props, ~ jsonlite::toJSON(.x, auto_unbox = TRUE))) %>%
        select(fight_slug, props_json)
    }
    
    ml_data <- long_data %>% filter(market == "To Win")
    if (nrow(ml_data) == 0) return(NULL)
    
    paired_ml <- ml_data %>%
      arrange(event_name, event_pk, fight_slug, sportsbook, selection) %>%
      group_by(event_name, event_pk, fight_slug, fighter_1, fighter_2, sportsbook) %>%
      summarise(
        odds_1 = first(odds),
        odds_2 = nth(odds, 2, default = NA_real_),
        .groups = "drop"
      )
    
    mean_aggregates <- paired_ml %>%
      filter(sportsbook %in% display_books) %>%
      group_by(fight_slug) %>%
      summarise(
        mean_1 = round(mean(odds_1, na.rm = TRUE), 0),
        mean_2 = round(mean(odds_2, na.rm = TRUE), 0),
        .groups = "drop"
      )
    
    wide_ml <- paired_ml %>%
      mutate(odds_token = paste0(odds_1, "|", odds_2)) %>%
      pivot_wider(id_cols = c(event_name, event_pk, fight_slug, fighter_1, fighter_2), 
                  names_from = sportsbook, values_from = odds_token) %>%
      left_join(mean_aggregates, by = "fight_slug") %>%
      left_join(nested_props_json, by = "fight_slug") %>%
      mutate(props_json = coalesce(props_json, "[]"))
    
    display_df <- tibble(
      ` ` = rep('✚ Expand Props', nrow(wide_ml))
    )
    
    if (input$selected_card == "ALL") {
      display_df$Competition <- paste0('<div class="event-tag">', wide_ml$event_name, '</div>')
    }
    
    display_df$Selections <- paste0('<div class="matchup-container">',
                                    '<div class="fighter-top">', wide_ml$fighter_1, '</div>',
                                    '<div class="fighter-bottom">', wide_ml$fighter_2, '</div></div>')
    
    for (book in display_books) {
      if (!book %in% colnames(wide_ml)) {
        display_df[[book]] <- rep('<div class="empty-cell">—</div>', nrow(wide_ml))
        next
      }
      
      book_vector <- map_chr(wide_ml[[book]], function(tok) {
        if(is.na(tok) || tok == "" || tok == "NA|NA") return('<div class="empty-cell">—</div>')
        p <- as.numeric(str_split_fixed(tok, "\\|", 2))
        format_odds_cell(p[1], p[2], is_mean = FALSE)
      })
      
      display_df[[book]] <- book_vector
    }
    
    display_df[["Selected Mean"]] <- map2_chr(wide_ml$mean_1, wide_ml$mean_2, function(m1, m2) {
      format_odds_cell(m1, m2, is_mean = TRUE)
    })
    
    display_df$props_data <- wide_ml$props_json
    
    datatable(
      display_df, 
      escape = FALSE, 
      rownames = FALSE,
      selection = 'none', 
      options = list(
        pageLength = 50, 
        ordering = FALSE,
        columnDefs = list(
          list(targets = 0, className = 'details-control'),
          list(targets = ncol(display_df) - 1, visible = FALSE)
        )
      ),
      callback = JS(sprintf("
        var books = %s;
        table.on('click', 'td.details-control', function() {
          var tr = $(this).closest('tr');
          var row = table.row(tr);
          if (row.child.isShown()) {
            row.child.hide();
            tr.removeClass('shown');
            $(this).html('✚ Expand Props');
          } else {
            var rawData = row.data();
            var propArray = JSON.parse(rawData[rawData.length - 1]);
            if(propArray.length === 0) {
              row.child('<div style=\"padding:10px; color:#506375;\">No active prop markets available for this fight.</div>').show();
            } else {
              var html = '<table class=\"child-row-table\"><thead><tr><th style=\"text-align:left; padding-left:15px;\">Selection Variants (Stacked Pair)</th>';
              for(var b=0; b<books.length; b++) { html += '<th>' + books[b] + '</th>'; }
              html += '<th>Selected Mean</th></tr></thead><tbody>';
              
              for(var i=0; i<propArray.length; i++) {
                var item = propArray[i];
                html += '<tr>';
                
                html += '<td><div class=\"matchup-container\" style=\"padding-left:10px;\">' +
                        '<div class=\"fighter-top\">' + item.final_label_1 + '</div>' +
                        '<div class=\"fighter-bottom\">' + item.final_label_2 + '</div></div></td>';
                
                for(var b=0; b<books.length; b++) {
                  var tok = item[books[b]];
                  if(!tok || tok === 'NA|NA') {
                    html += '<td><div class=\"empty-cell\">—</div></td>';
                  } else {
                    var odds = tok.split('|');
                    var o1 = parseFloat(odds[0]);
                    var o2 = parseFloat(odds[1]);
                    
                    var p1 = (isNaN(o1)) ? '—' : (o1 > 0 ? '+' + o1 : o1);
                    var p2 = (isNaN(o2)) ? '—' : (o2 > 0 ? '+' + o2 : o2);
                    
                    html += '<td><div class=\"odds-cell\">' +
                            '<div class=\"odds-top\">' + p1 + '</div>' +
                            '<div class=\"odds-bottom\">' + p2 + '</div></div></td>';
                  }
                }
                
                var m1_str = (item.mean_1 > 0) ? '+' + item.mean_1 : item.mean_1;
                var m2_str = (item.mean_2 > 0) ? '+' + item.mean_2 : item.mean_2;
                if(isNaN(item.mean_1)) m1_str = '—';
                if(isNaN(item.mean_2)) m2_str = '—';
                
                html += '<td><div class=\"child-row-mean-cell\">' +
                        '<div class=\"mean-top\">' + m1_str + '</div>' +
                        '<div class=\"mean-bottom\">' + m2_str + '</div></div></td>';
                
                html += '</tr>';
              }
              html += '</tbody></table>';
              row.child(html).show();
            }
            tr.addClass('shown');
            $(this).html('✖ Collapse');
          }
        });
      ", jsonlite::toJSON(display_books)))
    )
  })
}

shinyApp(ui, server)
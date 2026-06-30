# OLD FETCH_MMA SCRIPT. WORKS WITHOUT PROPS

library(httr2)
library(jsonlite)
library(tidyverse)

url <- "https://api.fightodds.io/gql"
id_file <- "C:/mma_pricing_data/target_id.json"

# === 1. Determine which event we want ===
found_id <- NULL
if (file.exists(id_file)) {
  id_data <- tryCatch(jsonlite::fromJSON(id_file), error = function(e) NULL)
  found_id <- id_data$target_event_id
}

# IMPORTANT: Construct the filter using pk instead of id.
# We omit escaped quotes around found_id because the GraphQL schema expects an integer pk scalar.
if (is.null(found_id) || found_id == "") {
  filter_str <- "nextEvent: true"
} else {
  filter_str <- paste0('pk: ', found_id)
}

# === 2. Build the Static Query ===
gql_query <- paste0('query OddsEventMenuQrQuery {
  promotions: allPromotions(isActive: true) { ...OddsEventMenu_promotions }
  upcomingEvents: allEvents(upcoming: true, orderBy: "date", isCancelled: false) {
    ...OddsEventMenu_events
    edges { node { straightOfferCount promotion { id } id } }
  }
  sportsbooks: allSportsbooks(hasOdds: true) { ...OddsEventMenu_sportsbooks }
  eventOfferTable(', filter_str, ') {
    ...OddsEventMenu_eventOfferTable
    id
  }
}
fragment EventOfferTable_eventOfferTable on EventOfferTableNode {
  name pk
  fightOffers {
    edges {
      node {
        id
        fighter1 { firstName lastName slug id }
        fighter2 { firstName lastName slug id }
        bestOdds1 bestOdds2 slug propCount isCancelled
        straightOffers {
          edges {
            node {
              sportsbook { id shortName slug }
              outcome1 { id odds ...OddsWithArrowButton_outcome }
              outcome2 { id odds ...OddsWithArrowButton_outcome }
              id
            }
          }
        }
      }
    }
  }
}
fragment EventOfferTable_sportsbooks on SportsbookNodeConnection { edges { node { id shortName slug } } }
fragment OddsEventMenu_eventOfferTable on EventOfferTableNode { pk ...EventOfferTable_eventOfferTable }
fragment OddsEventMenu_events on EventNodeConnection { edges { node { pk id name slug date straightOfferCount promotion { id } } } }
fragment OddsEventMenu_promotions on PromotionNodeConnection { edges { node { id shortName logo } } }
fragment OddsEventMenu_sportsbooks on SportsbookNodeConnection { ...EventOfferTable_sportsbooks }
fragment OddsWithArrowButton_outcome on OutcomeNode { id ...OddsWithArrow_outcome }
fragment OddsWithArrow_outcome on OutcomeNode { odds oddsPrev }')

# === 3. Execute Request ===
body <- list(operationName = "OddsEventMenuQrQuery", query = gql_query, variables = list())

response <- request(url) %>%
  req_method("POST") %>%
  req_body_json(body) %>%
  req_headers(
    `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/122.0.0.0 Safari/537.36",
    `Accept` = "application/json",
    `Content-Type` = "application/json",
    `Origin` = "https://www.fightodds.io",
    `Referer` = "https://www.fightodds.io/"
  ) %>%
  req_error(is_error = ~ FALSE) %>%
  req_perform()

# === 4. Process Responses Safely ===
if (!is.null(response)) {
  content <- jsonlite::fromJSON(resp_body_string(response), simplifyDataFrame = TRUE, flatten = FALSE)
  
  # Safe check for GraphQL specific errors array
  err_msg <- content$errors
  if (!is.null(err_msg)) {
    print("SERVER RETURNED GRAPHQL ERRORS:")
    print(err_msg)
  }
  
  unrestricted_dir <- "C:/mma_pricing_data"
  if (!dir.exists(unrestricted_dir)) dir.create(unrestricted_dir, recursive = TRUE)
  
  # Cache Dropdown Menu Lookups (FIX: Extract 'pk' instead of 'id' here)
  tryCatch({
    upcoming_edges <- content$data$upcomingEvents$edges
    if (!is.null(upcoming_edges) && !is.null(upcoming_edges$node$name)) {
      menu_df <- tibble(
        event_name = upcoming_edges$node$name, 
        event_id   = upcoming_edges$node$pk # FIX: Map dropdown values directly to primary keys
      )
      writeLines(jsonlite::toJSON(menu_df, pretty = TRUE), file.path(unrestricted_dir, "event_menu.json"))
    }
  }, error = function(e) { NULL })
  
  # === EXTRACT COMBAT SPORTS ODDS MATRIX ===
  event_data <- content$data$eventOfferTable
  
  if (!is.null(event_data) && !is.null(event_data$fightOffers$edges)) {
    fight_edges <- event_data$fightOffers$edges
    
    if (length(fight_edges) > 0 && !is.null(fight_edges$node)) {
      parsed_fights <- list()
      
      for (i in 1:nrow(fight_edges$node)) {
        node_row <- fight_edges$node[i, ]
        if (is.null(node_row$isCancelled) || node_row$isCancelled) next
        
        f_1 <- paste(node_row$fighter1$firstName, node_row$fighter1$lastName)
        f_2 <- paste(node_row$fighter2$firstName, node_row$fighter2$lastName)
        
        # Verify edge array contains data matrix elements
        if (length(node_row$straightOffers$edges) == 0) next
        offers <- node_row$straightOffers$edges[[1]]
        if (is.null(offers) || length(offers) == 0 || !"node" %in% names(offers)) next
        
        sb_names <- offers$node$sportsbook$shortName
        odds1    <- offers$node$outcome1$odds
        odds2    <- offers$node$outcome2$odds
        
        if (length(sb_names) > 0) {
          parsed_fights[[length(parsed_fights) + 1]] <- tibble(
            fight_id   = i,
            event_name = event_data$name,
            fighter_1  = f_1,
            fighter_2  = f_2,
            sportsbook = sb_names,
            odds_1     = as.numeric(odds1),
            odds_2     = as.numeric(odds2)
          )
        }
      }
      
      if (length(parsed_fights) > 0) {
        all_odds_long <- bind_rows(parsed_fights) %>% filter(!is.na(sportsbook))
        target_file <- "C:/mma_pricing_data/ufc_matrix.json"
        writeLines(jsonlite::toJSON(all_odds_long, pretty = TRUE), con = target_file)
        cat("\n[SUCCESS] Matrix saved for card:", event_data$name, "\n")
      } else {
        fallback_df <- tibble(fight_id=1, event_name=event_data$name, fighter_1="No Active Lines", fighter_2="For This Card Yet", sportsbook="N/A", odds_1=0, odds_2=0)
        writeLines(jsonlite::toJSON(fallback_df, pretty = TRUE), con = "C:/mma_pricing_data/ufc_matrix.json")
        cat("\n[NOTICE] Card opened but contains no parsed sportsbooks lines yet.\n")
      }
    }
  } else {
    cat("\n[WARNING] Could not retrieve event data for target selection parameter.\n")
  }
}
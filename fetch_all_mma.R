# OLD FETCH_ALL_CARDS SCRIPT. WORKS WITHOUT PROPS
library(httr2)
library(jsonlite)
library(tidyverse)

url <- "https://api.fightodds.io/gql"
unrestricted_dir <- "C:/mma_pricing_data"
if (!dir.exists(unrestricted_dir)) dir.create(unrestricted_dir, recursive = TRUE)

# === 1. Query All Upcoming Events ===
gql_menu_query <- 'query GetActiveUpcomingEventIDs {
  upcomingEvents: allEvents(upcoming: true, orderBy: "date", isCancelled: false) {
    edges { node { pk id name } }
  }
  sportsbooks: allSportsbooks(hasOdds: true) { 
    edges { node { id shortName } } 
  }
}'

body <- list(operationName = "GetActiveUpcomingEventIDs", query = gql_menu_query, variables = list())
response <- request(url) %>%
  req_method("POST") %>%
  req_body_json(body) %>%
  req_headers(
    `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/122.0.0.0 Safari/537.36",
    `Accept` = "application/json",
    `Content-Type` = "application/json"
  ) %>%
  req_error(is_error = ~ FALSE) %>%
  req_perform()

if (is.null(response)) stop("Could not connect to FightOdds API.")

content <- jsonlite::fromJSON(resp_body_string(response), simplifyDataFrame = TRUE, flatten = FALSE)
event_edges <- content$data$upcomingEvents$edges
sb_edges <- content$data$sportsbooks$edges
sb_lookup <- setNames(sb_edges$node$shortName, sb_edges$node$id)

if (!is.null(event_edges) && nrow(event_edges) > 0) {
  raw_pks <- event_edges$node$pk
  raw_names <- event_edges$node$name
  
  all_compiled_lines <- list()
  active_menu_list <- list()
  
  cat(sprintf("\n[STARTUP] Discovered %d total upcoming cards to process.\n", length(raw_pks)))
  
  # === 2. Core Queries ===
  gql_card_query <- 'query GetCardFights($eventPk: Int!) {
    eventOfferTable(pk: $eventPk) {
      name pk
      fightOffers { edges { node { id slug isCancelled fighter1 { firstName lastName } fighter2 { firstName lastName } straightOffers { edges { node { sportsbook { id shortName } outcome1 { odds } outcome2 { odds } } } } } } }
    }
  }'
  
  gql_prop_query <- 'query FightPropOfferSubTableQrQuery($fightSlug: String!) {
    fightPropOfferTable(slug: $fightSlug) {
      propOffers { edges { node { propName1 propName2 offerType { offerTypeId } offers { edges { node { sportsbook { id } outcome1 { odds } outcome2 { odds } } } } } } }
    }
  }'
  
  post_gql <- function(query, variables, referer_slug = NULL, max_retries = 4) {
    b <- list(query = query, variables = variables)
    attempt <- 1
    backoff_delay <- 4
    ref_url <- if (!is.null(referer_slug)) paste0("https://www.fightodds.io/fights/", referer_slug) else "https://www.fightodds.io/"
    
    while (attempt <= max_retries) {
      res <- tryCatch({
        r <- request(url) %>% 
          req_method("POST") %>% 
          req_body_json(b) %>% 
          req_timeout(15) %>%
          req_headers(
            `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/122.0.0.0 Safari/537.36",
            `Accept` = "application/json",
            `Content-Type` = "application/json",
            `Origin` = "https://www.fightodds.io",
            `Referer` = ref_url
          ) %>%
          req_error(is_error = ~ FALSE) %>%
          req_perform()
        
        status <- resp_status(r)
        if (status == 429) {
          cat(sprintf("      -> [RATE LIMIT] HTTP 429. Sleeping %ds...\n", backoff_delay))
          Sys.sleep(backoff_delay)
          attempt <- attempt + 1
          backoff_delay <- backoff_delay * 2
          NULL
        } else if (status >= 400) {
          return(NULL)
        } else {
          return(jsonlite::fromJSON(resp_body_string(r), simplifyDataFrame = TRUE, flatten = FALSE))
        }
      }, error = function(e) {
        Sys.sleep(backoff_delay)
        attempt <- attempt + 1
        backoff_delay <- backoff_delay * 2
        return(NULL)
      })
      if (!is.null(res)) return(res)
    }
    return(NULL)
  }
  
  # === 3. Card Loop ===
  for (i in seq_along(raw_pks)) {
    current_pk <- as.integer(raw_pks[i])
    card_name <- raw_names[i]
    
    cat(sprintf("\nProcessing Card %d of %d: %s\n", i, length(raw_pks), card_name))
    card_data <- post_gql(gql_card_query, list(eventPk = current_pk))
    Sys.sleep(1.0)
    
    if (is.null(card_data) || is.null(card_data$data$eventOfferTable$fightOffers$edges)) next
    fight_nodes <- card_data$data$eventOfferTable$fightOffers$edges$node
    if (is.null(fight_nodes) || nrow(fight_nodes) == 0) next
    
    card_has_active_lines <- FALSE
    
    # === 4. Fight Loop ===
    for (f in 1:nrow(fight_nodes)) {
      tryCatch({
        node_row <- fight_nodes[f, ]
        if (!is.null(node_row$isCancelled) && node_row$isCancelled) next
        
        fight_slug <- node_row$slug
        if (is.null(fight_slug) || is.na(fight_slug) || fight_slug == "") next
        
        f1_name <- paste(node_row$fighter1$firstName, node_row$fighter1$lastName)
        f2_name <- paste(node_row$fighter2$firstName, node_row$fighter2$lastName)
        cat(sprintf("     [SLUG] %s\n", fight_slug))
        
        # --- Part A: Main Moneylines ---
        if (!is.null(node_row$straightOffers$edges) && length(node_row$straightOffers$edges) > 0) {
          ml_offers <- node_row$straightOffers$edges[[1]]
          if (!is.null(ml_offers) && is.data.frame(ml_offers) && nrow(ml_offers) > 0) {
            sb_names <- ml_offers$node$sportsbook$shortName
            odds1    <- as.numeric(ml_offers$node$outcome1$odds)
            odds2    <- as.numeric(ml_offers$node$outcome2$odds)
            
            if (length(sb_names) > 0) {
              card_has_active_lines <- TRUE
              all_compiled_lines[[length(all_compiled_lines) + 1]] <- tibble(
                event_pk = as.character(current_pk), event_name = card_name, fight_slug = fight_slug,
                fighter_1 = f1_name, fighter_2 = f2_name, bet_type = "Moneyline", market = "To Win",
                selection = c(rep(f1_name, length(sb_names)), rep(f2_name, length(sb_names))),
                sportsbook = rep(sb_names, 2), odds = c(odds1, odds2)
              )
            }
          }
        }
        
        # --- Part B: Fetch Props For This Fight ---
        prop_data <- post_gql(gql_prop_query, list(fightSlug = fight_slug), referer_slug = fight_slug)
        if (is.null(prop_data) || is.null(prop_data$data$fightPropOfferTable$propOffers$edges)) next
        
        prop_edges <- prop_data$data$fightPropOfferTable$propOffers$edges
        if (is.list(prop_edges) && !is.data.frame(prop_edges) && length(prop_edges) == 1) prop_edges <- prop_edges[[1]]
        
        if (!is.null(prop_edges) && "node" %in% names(prop_edges)) {
          prop_nodes <- prop_edges$node
          
          if (!is.null(prop_nodes) && is.data.frame(prop_nodes) && nrow(prop_nodes) > 0) {
            for (g in 1:nrow(prop_nodes)) {
              
              p_name1 <- ifelse(is.null(prop_nodes$propName1) || is.na(prop_nodes$propName1[g]), "Option 1", prop_nodes$propName1[g])
              p_name2 <- ifelse(is.null(prop_nodes$propName2) || is.na(prop_nodes$propName2[g]), "Option 2", prop_nodes$propName2[g])
              
              market_name <- "Prop"
              if ("offerType" %in% names(prop_nodes)) {
                ot <- prop_nodes$offerType
                if (is.data.frame(ot)) market_name <- ifelse(is.na(ot$offerTypeId[g]), "Prop", ot$offerTypeId[g])
                if (is.list(ot) && !is.data.frame(ot)) market_name <- ifelse(is.null(ot[[g]]$offerTypeId), "Prop", ot[[g]]$offerTypeId)
              }
              
              # Extract offers layout dynamically depending on list shape
              offers_df <- NULL
              if (is.list(prop_nodes$offers) && !is.data.frame(prop_nodes$offers)) {
                offers_df <- prop_nodes$offers[[g]]
              } else if (is.data.frame(prop_nodes$offers)) {
                offers_df <- prop_nodes$offers
              }
              
              if (is.list(offers_df) && "edges" %in% names(offers_df)) offers_df <- offers_df$edges
              if (is.list(offers_df) && !is.data.frame(offers_df) && length(offers_df) > 0) offers_df <- offers_df[[1]]
              
              if (!is.null(offers_df) && is.data.frame(offers_df) && nrow(offers_df) > 0 && "node" %in% names(offers_df)) {
                node_df <- offers_df$node
                
                sb_ids <- if (is.data.frame(node_df$sportsbook)) node_df$sportsbook$id else sapply(node_df$sportsbook, function(x) x$id)
                odds1  <- if (is.data.frame(node_df$outcome1)) as.numeric(node_df$outcome1$odds) else as.numeric(sapply(node_df$outcome1, function(x) if(is.null(x)) NA else x$odds))
                odds2  <- if (is.data.frame(node_df$outcome2)) as.numeric(node_df$outcome2$odds) else as.numeric(sapply(node_df$outcome2, function(x) if(is.null(x)) NA else x$odds))
                
                if (!is.null(sb_ids) && length(sb_ids) > 0 && length(odds1) == length(sb_ids)) {
                  sb_names <- sapply(sb_ids, function(id) ifelse(id %in% names(sb_lookup), sb_lookup[[id]], id))
                  card_has_active_lines <- TRUE
                  
                  all_compiled_lines[[length(all_compiled_lines) + 1]] <- tibble(
                    event_pk   = as.character(current_pk),
                    event_name = card_name,
                    fight_slug = fight_slug,
                    fighter_1  = f1_name,
                    fighter_2  = f2_name,
                    bet_type   = "Prop",
                    market     = market_name,
                    selection  = c(rep(p_name1, length(sb_names)), rep(p_name2, length(sb_names))),
                    sportsbook = rep(sb_names, 2),
                    odds       = c(odds1, odds2)
                  )
                }
              }
            }
          }
        }
      }, error = function(fight_err) {
        cat(sprintf("    -> [SKIPPED] Parse error on fight: %s\n", fight_err$message))
      })
      Sys.sleep(1.5)
    }
    
    if (card_has_active_lines) {
      active_menu_list[[length(active_menu_list) + 1]] <- tibble(event_name = card_name, event_id = as.character(current_pk))
    }
  }
  
  # === 5. Write Matrices ===
  if (length(active_menu_list) > 0) {
    menu_df <- bind_rows(active_menu_list) %>% distinct(event_id, .keep_all = TRUE)
    writeLines(jsonlite::toJSON(menu_df, pretty = TRUE), file.path(unrestricted_dir, "event_menu.json"))
  }
  
  if (length(all_compiled_lines) > 0) {
    master_df <- bind_rows(all_compiled_lines) %>% filter(!is.na(sportsbook) & !is.na(odds))
    writeLines(jsonlite::toJSON(master_df, pretty = TRUE), file.path(unrestricted_dir, "ufc_matrix.json"))
    cat(sprintf("\n[SUCCESS] Matrix saved. Captured %d total active lines.\n", nrow(master_df)))
    print(master_df %>% group_by(event_name, bet_type) %>% tally(name = "total_lines"))
  } else {
    cat("\n[NOTICE] Finished execution, no lines compiled anywhere.\n")
  }
}
library(httr2)
library(jsonlite)
library(tidyverse)

decode_fight_slug <- function(b64_id, f1_name, f2_name) {
  decoded <- rawToChar(base64enc::base64decode(b64_id))
  numeric_pk <- sub(".*:", "", decoded)
  
  name_to_slug <- function(name) {
    name %>%
      tolower() %>%
      gsub("[^a-z0-9 ]", "", .) %>%
      gsub(" +", "-", .)
  }
  
  paste0(name_to_slug(f1_name), "-vs-", name_to_slug(f2_name), "-", numeric_pk)
}

url <- "https://api.fightodds.io/gql"
id_file <- "C:/mma_pricing_data/target_id.json"
unrestricted_dir <- "C:/mma_pricing_data"
if (!dir.exists(unrestricted_dir)) dir.create(unrestricted_dir, recursive = TRUE)

found_id <- NULL
if (file.exists(id_file)) {
  id_data <- tryCatch(jsonlite::fromJSON(id_file), error = function(e) NULL)
  found_id <- id_data$target_event_id
}

if (is.null(found_id) || found_id == "") {
  filter_str <- "nextEvent: true"
} else {
  filter_str <- paste0('pk: ', found_id)
}

gql_main_query <- paste0('query OddsEventMenuQrQuery {
  sportsbooks: allSportsbooks(hasOdds: true) { edges { node { id shortName slug } } }
  upcomingEvents: allEvents(upcoming: true, orderBy: "date", isCancelled: false) {
    edges { node { pk id name slug date straightOfferCount } }
  }
  eventOfferTable(', filter_str, ') {
    name pk
    fightOffers {
      edges {
        node {
          id slug isCancelled
          fighter1 { firstName lastName }
          fighter2 { firstName lastName }
          straightOffers {
            edges {
              node {
                sportsbook { id shortName }
                outcome1 { odds }
                outcome2 { odds }
              }
            }
          }
        }
      }
    }
  }
}')

gql_prop_query <- 'query FightPropOfferSubTableQrQuery($fightSlug: String!) {
  fightPropOfferTable(slug: $fightSlug) {
    propOffers {
      edges {
        node {
          propName1 propName2
          offerType { offerTypeId }
          offers {
            edges {
              node {
                sportsbook { id }
                outcome1 { odds }
                outcome2 { odds }
              }
            }
          }
        }
      }
    }
  }
}'

post_gql <- function(query, variables = list(), referer = "https://www.fightodds.io/", max_retries = 4) {
  op_name <- ifelse(length(variables) > 0, "FightPropOfferSubTableQrQuery", "OddsEventMenuQrQuery")
  body <- list(operationName = op_name, query = query, variables = variables)
  
  attempt <- 1
  backoff_delay <- 4
  
  while (attempt <= max_retries) {
    res <- tryCatch({
      r <- request(url) %>%
        req_method("POST") %>%
        req_body_json(body) %>%
        req_timeout(15) %>%
        req_headers(
          `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/122.0.0.0 Safari/537.36",
          `Accept` = "application/json",
          `Content-Type` = "application/json",
          `Origin` = "https://www.fightodds.io",
          `Referer` = referer
        ) %>%
        req_error(is_error = ~ FALSE) %>%
        req_perform()
      
      status <- resp_status(r)
      
      if (status == 429) {
        cat(sprintf("      -> [RATE LIMIT] HTTP 429. Sleeping %ds (Attempt %d/%d)...\n", backoff_delay, attempt, max_retries))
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
      if (grepl("429", e$message)) {
        cat(sprintf("      -> [RATE LIMIT] 429 via error window. Sleeping %ds...\n", backoff_delay))
        Sys.sleep(backoff_delay)
        attempt <- attempt + 1
        backoff_delay <- backoff_delay * 2
        NULL
      } else {
        return(NULL)
      }
    })
    
    if (!is.null(res)) return(res)
  }
  return(NULL)
}

main_content <- post_gql(gql_main_query)
if (is.null(main_content) || !is.null(main_content$errors)) stop("Failed to extract main card template data.")

sb_edges <- main_content$data$sportsbooks$edges
sb_lookup <- setNames(sb_edges$node$shortName, sb_edges$node$id)

event_data <- main_content$data$eventOfferTable
if (is.null(event_data)) stop("No event data returned for current selection constraint.")

master_matrix <- list()
fight_edges <- event_data$fightOffers$edges

if (length(fight_edges) > 0 && !is.null(fight_edges$node)) {
  cat(sprintf("\n[STARTING] Processing %d fights for: %s\n", nrow(fight_edges$node), event_data$name))
  
  for (i in 1:nrow(fight_edges$node)) {
    node_row <- fight_edges$node[i, ]
    if (is.null(node_row$isCancelled) || node_row$isCancelled) next
    
    f1_name <- paste(node_row$fighter1$firstName, node_row$fighter1$lastName)
    f2_name <- paste(node_row$fighter2$firstName, node_row$fighter2$lastName)
    fight_slug <- decode_fight_slug(node_row$id, f1_name, f2_name)
    cat(sprintf("     [SLUG] %s\n", fight_slug))
    cat(sprintf(" -> Scraping: %s vs %s...\n", f1_name, f2_name))
    
    # --- Step A: Moneyline ---
    if (length(node_row$straightOffers$edges) > 0) {
      offers <- node_row$straightOffers$edges[[1]]
      if (!is.null(offers) && "node" %in% names(offers)) {
        sb_names <- offers$node$sportsbook$shortName
        odds1    <- offers$node$outcome1$odds
        odds2    <- offers$node$outcome2$odds
        
        if (length(sb_names) > 0) {
          master_matrix[[length(master_matrix) + 1]] <- tibble(
            event_pk   = as.character(event_data$pk),
            event_name = event_data$name,
            fight_slug = fight_slug,
            fighter_1  = f1_name,
            fighter_2  = f2_name,
            bet_type   = "Moneyline",
            market     = "To Win",
            selection  = c(rep(f1_name, length(sb_names)), rep(f2_name, length(sb_names))),
            sportsbook = rep(sb_names, 2),
            odds       = as.numeric(c(odds1, odds2))
          )
        }
      }
    }
    
    # --- Step B: Props ---
    prop_content <- post_gql(gql_prop_query, list(fightSlug = fight_slug), paste0("https://www.fightodds.io/fights/", fight_slug))
    
    if (!is.null(prop_content) && !is.null(prop_content$data$fightPropOfferTable)) {
      prop_table <- prop_content$data$fightPropOfferTable
      
      prop_edges_df <- NULL
      if (is.data.frame(prop_table$propOffers$edges)) {
        prop_edges_df <- prop_table$propOffers$edges
      } else if (is.list(prop_table$propOffers$edges) && length(prop_table$propOffers$edges) > 0) {
        prop_edges_df <- prop_table$propOffers$edges[[1]]
      }
      
      if (!is.null(prop_edges_df) && "node" %in% names(prop_edges_df) && nrow(prop_edges_df) > 0) {
        prop_nodes <- prop_edges_df$node
        
        for (g in 1:nrow(prop_nodes)) {
          group_node <- prop_nodes[g, ]
          market_name <- ifelse(is.null(group_node$offerType$offerTypeId), "Prop", group_node$offerType$offerTypeId)
          
          # FIX: Safely slice row 'g' out of the offers data frame structure
          offers_df <- NULL
          if (is.list(prop_nodes$offers) && !is.data.frame(prop_nodes$offers)) {
            offers_df <- prop_nodes$offers[[g]]
          } else if (is.data.frame(prop_nodes$offers)) {
            offers_df <- prop_nodes$offers[g, ] # Subsets explicitly by the row iteration index
          }
          
          if (is.list(offers_df) && "edges" %in% names(offers_df)) offers_df <- offers_df$edges
          if (is.list(offers_df) && !is.data.frame(offers_df) && length(offers_df) > 0) offers_df <- offers_df[[1]]
          if (is.null(offers_df) || nrow(offers_df) == 0 || !"node" %in% names(offers_df)) next
          
          sb_ids <- offers_df[["node"]][["sportsbook"]][["id"]]
          odds1  <- offers_df[["node"]][["outcome1"]][["odds"]]
          odds2  <- offers_df[["node"]][["outcome2"]][["odds"]]
          
          sb_names <- sapply(sb_ids, function(id) ifelse(id %in% names(sb_lookup), sb_lookup[[id]], id))
          p_name1 <- ifelse(is.null(group_node$propName1) || is.na(group_node$propName1), "Option 1", group_node$propName1)
          p_name2 <- ifelse(is.null(group_node$propName2) || is.na(group_node$propName2), "Option 2", group_node$propName2)
          
          if (length(sb_names) > 0) {
            master_matrix[[length(master_matrix) + 1]] <- tibble(
              event_pk   = as.character(event_data$pk),
              event_name = event_data$name,
              fight_slug = fight_slug,
              fighter_1  = f1_name,
              fighter_2  = f2_name,
              bet_type   = "Prop",
              market     = market_name,
              selection  = c(rep(p_name1, length(sb_names)), rep(p_name2, length(sb_names))),
              sportsbook = rep(sb_names, 2),
              odds       = as.numeric(c(odds1, odds2))
            )
          }
        }
      }
    }
    Sys.sleep(1.2)
  }
}

if (length(master_matrix) > 0) {
  final_df <- bind_rows(master_matrix) %>% filter(!is.na(sportsbook) & !is.na(odds))
  target_file <- file.path(unrestricted_dir, "ufc_matrix.json")
  writeLines(jsonlite::toJSON(final_df, pretty = TRUE), con = target_file)
  cat(sprintf("\n[SUCCESS] Matrix with Props completely saved for card: %s\n", event_data$name))
} else {
  cat("\n[NOTICE] Finished execution, no lines compiled.\n")
}
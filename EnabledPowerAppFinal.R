## 1. App Setup

library(shiny)
library(DT)
library(dplyr)
library(ggplot2)
library(httr2)
library(bslib)

MEDICAL_FILE_PATH <- "counties-data-power-dependent-devices-dme.csv"

ODIN_URL <- "https://ornl.opendatasoft.com/api/explore/v2.1/catalog/datasets/odin-real-time-outages-county/records"

REFRESH_INTERVAL_MS <- 5 * 60 * 1000

DEFAULT_COUNTIES <- c("Harris", "Fort Bend", "Brazoria")

SUBSCRIBERS_FILE <- "alert_subscribers.csv"
ALERT_LOG_FILE   <- "alert_log.csv"

ALERT_COOLDOWN_HOURS <- 6

NTFY_SERVER <- "https://ntfy.sh"

## 2. Inflection Point Median Setup
## Inflection points calculated from previous Texas power outages
## Inflection points for ventilator users

dme_medians <- c("1hr" = 343.3333, "3hr" = 422.6667, "8hr" = 583.3333)

## Inflection points for power regulators

regulator_medians <- data.frame(
  county = c("Brazoria", "Fort Bend", "Harris"),
  type2  = c(804.3333, 828.5000, 1015.5000),
  type3  = c(981.3333, 1418.7500, 1341.0000)
)

district22_type2 <- 922.8333 ## 24-48 hour outages
district22_type3 <- 1292.1667 ## 48-72 hour outages

## 3. Inflection Points for specific users in counties

get_inflection_threshold <- function(user_type, backup_type, county){
  if(user_type == "Medical User"){
    return(list(
      value = unname(dme_medians[backup_type]),
      label = paste0("median inflection point for a ", backup_type, " ventilator backup")
    ))
  }
  row <- regulator_medians[regulator_medians$county == county, ]
  if(nrow(row) == 1){
    list(value = row$type2,
         label = paste0("median 24-48h outage inflection point for ", county,
                        " (48-72h median: ", round(row$type3), ")"))
  } else {
    list(value = district22_type2,
         label = paste0("District 22 median 24-48h outage inflection point",
                        " (48-72h median: ", round(district22_type3), ")"))
  }
}

county_reference <- function(county){
  vapply(county, function(cty){
    row <- regulator_medians[regulator_medians$county == cty,]
    if(nrow(row) == 1) row$type2 else district22_type2
  }, numeric(1))
}

## 4. Retrieving real-time outage data from ODIN

get_odin_outage <- function(county, state = "Texas"){
  tryCatch({
    response <-
      request(ODIN_URL) |>
      req_options(http_version = 1L) |>
      req_timeout(20) |>
      req_url_query(
        limit = 100,
        select = "county,state,metersaffected",
        where = paste0("county='", county, "' AND state='", state, "'")
      ) |>
      req_perform()
    data <- resp_body_json(response, simplifyVector = TRUE)
    if(length(data$results) == 0){
      return(0)
    }
    sum(as.numeric(data$results$metersaffected), na.rm = TRUE)
  }, error = function(e) NA_real_)
}

## 5. Push Notification Setup

valid_topic <- function(x){
  grepl("^[A-Za-z0-9_-]{1,64}$", x)
}

new_topic <- function(){
  paste0("enabledpower-", paste(as.character(openssl::rand_bytes(12)), collapse = ""))
}

fmt_num <- function(x) format(round(x), big.mark = ",")

clean_msg <- function(e){
  gsub("\033\\[[0-9;]*m", "", conditionMessage(e))
}

send_notification <- function(topic, message, title = "Outage Awareness"){
  tryCatch({
    response <- request(paste0(NTFY_SERVER, "/", topic)) |>
      req_method("POST") |>
      req_headers(Title = title, Priority = "high", Tags = "warning") |>
      req_body_raw(message) |>
      req_perform()
    list(ok = TRUE, detail = paste("accepted by ntfy, HTTP", resp_status(response)))
  }, error = function(e) list(ok = FALSE, detail = clean_msg(e)))
}

build_alert_push <- function(county, current, threshold){
  paste0(
    "Outage awareness: ", county, " County has reached a historical outage ",
    "inflection reference (", fmt_num(threshold), " customers). Current ",
    "county-wide customers out: ", fmt_num(current), ". This is a county-wide ",
    "count and does not mean your address lost power. Please review your ",
    "backup plan and official utility updates. Research prototype; not an ",
    "official warning."
  )
}

SUB_COLCLASSES <- c(
  county = "character", topic = "character",
  user_type = "character", backup_type = "character",
  last_reading = "numeric", last_alert_epoch = "numeric"
)

empty_subscribers <- function(){
  data.frame(
    county = character(), topic = character(),
    user_type = character(), backup_type = character(),
    last_reading = numeric(), last_alert_epoch = numeric(),
    stringsAsFactors = FALSE
  )
}

load_subscribers <- function(){
  if(!file.exists(SUBSCRIBERS_FILE)) return(empty_subscribers())
  subs <- tryCatch(
    read.csv(SUBSCRIBERS_FILE, stringsAsFactors = FALSE, colClasses = SUB_COLCLASSES),
    error = function(e) NULL
  )
  if(is.null(subs) || !all(names(SUB_COLCLASSES) %in% names(subs))){
    return(empty_subscribers())
  }
  subs
}

save_subscribers <- function(subs){
  write.csv(subs, SUBSCRIBERS_FILE, row.names = FALSE)
}

append_alert_log <- function(county, channel, ok, detail, current, threshold){
  row <- data.frame(
    time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    county = county, channel = channel, ok = ok, detail = detail,
    current = current, threshold = threshold,
    stringsAsFactors = FALSE
  )
  write.table(row, ALERT_LOG_FILE, sep = ",", row.names = FALSE,
              col.names = !file.exists(ALERT_LOG_FILE),
              append = file.exists(ALERT_LOG_FILE))
}

crossed_threshold <- function(previous_outage, current_outage, threshold){
  !is.na(previous_outage) && previous_outage < threshold && current_outage >= threshold
}

run_alert_check <- function(){
  subs <- load_subscribers()
  if(nrow(subs) == 0) return(invisible(NULL))
  
  counties <- unique(subs$county)
  readings <- vapply(counties, get_odin_outage, numeric(1))
  now_epoch <- as.numeric(Sys.time())
  
  for(i in seq_len(nrow(subs))){
    cur <- readings[[subs$county[i]]]
    if(is.na(cur)) next
    
    thr <- get_inflection_threshold(
      subs$user_type[i], subs$backup_type[i], subs$county[i]
    )$value
    
    cooled_down <- is.na(subs$last_alert_epoch[i]) ||
      (now_epoch - subs$last_alert_epoch[i]) / 3600 >= ALERT_COOLDOWN_HOURS
    
    if(crossed_threshold(subs$last_reading[i], cur, thr) && cooled_down){
      msg <- build_alert_push(subs$county[i], cur, thr)
      if(nzchar(subs$topic[i])){
        res <- send_notification(subs$topic[i], msg,
                                 paste("Outage Awareness -", subs$county[i]))
        append_alert_log(subs$county[i], "push", res$ok, res$detail, cur, thr)
      }
      subs$last_alert_epoch[i] <- now_epoch
    }
    
    subs$last_reading[i] <- cur
  }
  
  save_subscribers(subs)
  invisible(NULL)
}

## 6. Medical Data

if(!file.exists(MEDICAL_FILE_PATH)){
  stop(paste0(
    "Medical file not found: '", MEDICAL_FILE_PATH, "'. ",
    "Put it in the same folder as this app or update MEDICAL_FILE_PATH."
  ))
}

medical_data <- read.csv(MEDICAL_FILE_PATH, check.names = FALSE, stringsAsFactors = FALSE)
medical_data$`At-Risk Beneficiaries` <-
  as.numeric(gsub(",", "", medical_data$`At-Risk Beneficiaries`))
medical_data$Geography <- trimws(medical_data$Geography)

all_counties <- sort(unique(medical_data$Geography))
max_at_risk <- max(medical_data$`At-Risk Beneficiaries`, na.rm = TRUE)

## 7. User Interface Layout
  ## 7.A General User Interface Layout

ui <- fluidPage(
  theme = bslib::bs_theme(version = 5, bootswatch = "litera"),
  titlePanel("Enabled Power"),
  selectizeInput("county_filter", "Select Counties:",
                 choices = all_counties,
                 selected = DEFAULT_COUNTIES,
                 multiple = TRUE),
  actionButton("refresh", "Refresh Outage Data Now", class = "btn-dark"),
  h5(textOutput("last_updated")),
  h5(textOutput("odin_status")),
  DTOutput("outage_table"),
  DTOutput("medical_table"),
  DTOutput("risk_table"),
  DTOutput("explanation_table"),
  uiOutput("risk_cards"),
  plotOutput("outage_plot"),
  h2("Preparedness Checklist"),
  selectInput("user_type", "Select User Type:",
              choices = c("Medical User", "Caregiver", "Volunteer")),
  conditionalPanel(
    condition = "input.user_type == 'Medical User'",
    selectInput("backup_type", "Ventilator Battery Backup:",
                choices = c("1 hour" = "1hr", "3 hours" = "3hr", "8 hours" = "8hr"))
  ),
  h2("Real-Time Outage Warning"),
  uiOutput("inflection_warnings"),
  uiOutput("checklist"),
  
  ## 7.b Notification User Interface
  
  hr(),
  h2("Get Phone Alerts"),
  p("Get a notification when the county-wide outage count reaches the historical ",
    "inflection reference for the user type and ventilator setting selected above. ",
    "Experimental research prototype; not an official emergency warning."),
  p("Phone alerts: (1) install the free ntfy app, (2) click Start Alerts to get ",
    "your private topic name, (3) in the ntfy app tap + and subscribe to that topic."),
  selectInput("alert_county", "County to monitor:",
              choices = all_counties, selected = "Harris"),
  textInput("alert_topic", "ntfy topic (leave blank to create one):"),
  checkboxInput("alert_consent",
                "I agree to receive automated outage notifications.",
                value = FALSE),
  actionButton("alert_subscribe", "Start Alerts", class = "btn-success"),
  actionButton("alert_test", "Send Test Message", class = "btn-dark"),
  actionButton("alert_unsubscribe", "Stop Alerts", class = "btn-danger"),
  verbatimTextOutput("alert_status")
)

## 8. In-App Reading of ODIN Outage Data

server <- function(input, output, session){
  outage_history <- reactiveVal(
    data.frame(county = character(),
               run_start_time = as.POSIXct(character()),
               sum = numeric())
  )
  last_updated <- reactiveVal(NULL)
  failed_counties <- reactiveVal(character())
  auto_timer <- reactiveTimer(REFRESH_INTERVAL_MS)
  observeEvent(
    list(auto_timer(), input$refresh, input$county_filter),
    {
      req(input$county_filter)
      new_readings <- bind_rows(lapply(input$county_filter, function(cty){
        data.frame(county = cty,
                   run_start_time = Sys.time(),
                   sum = get_odin_outage(cty))
      }))
      
      failed_counties(new_readings$county[is.na(new_readings$sum)])
      new_readings <- new_readings[!is.na(new_readings$sum), ]
      if(nrow(new_readings) > 0){
        updated <- bind_rows(outage_history(), new_readings)
        if(nrow(updated) > 2000) updated <- tail(updated, 2000)
        outage_history(updated)
        last_updated(Sys.time())
      }
    }
  )
  
  output$last_updated <- renderText({
    if(is.null(last_updated())){
      "Waiting for first ODIN reading..."
    } else {
      paste("Last updated:", format(last_updated(), "%Y-%m-%d %H:%M:%S"))
    }
  })
  
  output$odin_status <- renderText({
    if(length(failed_counties()) > 0){
      paste("ODIN unavailable for:", paste(failed_counties(), collapse = ", "))
    } else {
      "Connected to ODIN (live data)"
    }
  })
  
  filtered_data <- reactive({
    req(input$county_filter)
    outage_history() %>%
      filter(county %in% input$county_filter)
  })
  
  ## 9. Risk Calculation for Counties
  
  risk_data <- reactive({
    req(nrow(filtered_data()) > 0)
    filtered_data() %>%
      group_by(county) %>%
      arrange(run_start_time, .by_group = TRUE) %>%
      summarise(
        outage_level = last(sum),
        outage_growth =
          (max(sum, na.rm = TRUE) - min(sum, na.rm = TRUE)) /
          max(min(sum, na.rm = TRUE), 1),
        .groups = "drop"
      ) %>%
      left_join(
        medical_data %>%
          select(Geography, medical_vulnerability = `At-Risk Beneficiaries`),
        by = c("county" = "Geography")
      ) %>%
      mutate(
        medical_vulnerability = ifelse(is.na(medical_vulnerability), 0, medical_vulnerability),
        outage_level_norm  = pmin(outage_level / county_reference(county), 1),
        outage_growth_norm = pmin(outage_growth, 1),
        medical_norm = medical_vulnerability / max_at_risk,
        risk_score =
          0.4 * outage_level_norm +
          0.3 * outage_growth_norm +
          0.3 * medical_norm,
        risk_level = case_when(
          risk_score >= 0.7 ~ "HIGH",
          risk_score >= 0.4 ~ "MEDIUM",
          TRUE ~ "LOW"
        )
      )
  })
  
  ## 10. App Responses Based on Risk Level
  
  get_action <- function(level){
    if(level == "HIGH"){
      return("Prepare emergency response. Contact vulnerable residents and monitor outages closely.")
    } else if(level == "MEDIUM"){
      return("Prepare backup power supplies and review emergency plans.")
    } else{
      return("Maintain preparedness supplies and continue monitoring conditions.")
    }
  }
  
  generate_checklist <- function(user_type, risk_level){
    if(user_type == "Medical User"){
      if(risk_level == "HIGH"){
        return(c("Charge all backup medical equipment batteries.", "Confirm emergency contacts are available.",
                 "Prepare medications and essential supplies.", "Monitor outage alerts frequently."))
      } else if(risk_level == "MEDIUM"){
        return(c("Charge medical devices.", "Review your emergency plan.","Check backup supplies."))
      } else {
        return(c("Maintain emergency supplies.", "Keep medical devices charged.", "Continue monitoring conditions."))
      }
    } else if(user_type == "Caregiver"){
      if(risk_level == "HIGH"){
        return(c("Contact medically vulnerable individuals.", "Verify backup power availability.",
                 "Prepare transportation plans if needed.", "Monitor emergency updates."))
      } else if(risk_level == "MEDIUM"){
        return(c("Check on vulnerable individuals.", "Review emergency contacts.", "Confirm supplies are available."))
      } else {
        return(c("Maintain communication plans.", "Review preparedness resources.", "Stay aware of changing conditions."))
      }
    } else {
      if(risk_level == "HIGH"){
        return(c("Assist with welfare checks.", "Help distribute emergency supplies.", "Support evacuation preparation."))
      } else if(risk_level == "MEDIUM"){
        return(c("Help residents prepare.", "Share emergency information.","Assist vulnerable neighbors."))
      } else {
        return(c("Promote preparedness.", "Share outage resources.","Stay available if conditions worsen."))
      }
    }
  }
  
  ## 11. Outage Info Output
  
  output$outage_table <- renderDT({
    filtered_data() %>% arrange(desc(run_start_time))
  })
  
  output$outage_plot <- renderPlot({
    req(nrow(filtered_data()) > 0)
    ggplot(
      filtered_data(),
      aes(x = run_start_time, y = sum)) +
      geom_line() +
      geom_point() +
      facet_wrap(~county) +
      labs(
        title = "Customers Without Power (readings since app opened)",
        x = "Time",
        y = "Number of Customers Out"
      ) +
      theme_minimal()
  })
  
  output$medical_table <- renderDT({
    filtered_data() %>%
      group_by(county) %>%
      arrange(run_start_time, .by_group = TRUE) %>%
      summarise(current_outages = last(sum), .groups = "drop") %>%
      left_join(
        medical_data %>%
          select(Geography, vulnerability = `At-Risk Beneficiaries`),
        by = c("county" = "Geography")
      ) %>%
      arrange(desc(vulnerability))
  })
  
  output$risk_table <- renderDT({
    risk_data() %>%
      select(county, risk_score, risk_level, outage_level, outage_growth,
             medical_vulnerability
      ) %>%
      arrange(desc(risk_score))
  })
  
  risk_explanation <- reactive({
    risk_data() %>%
      mutate(
        explanation = paste(county, "is rated", risk_level,
                            "because it has", round(outage_level, 1),
                            "customers out right now and a medical vulnerability score of",
                            medical_vulnerability
        )
      )
  })
  
  output$explanation_table <- renderDT({
    risk_explanation()
  })
  
  ## 12. Warning System
  
  output$risk_cards <- renderUI({
    data <- risk_data()
    cards <- lapply(1:nrow(data), function(i){
      county <- data$county[i]
      score <- round(data$risk_score[i], 2)
      level <- data$risk_level[i]
      action <- get_action(level)
      color <- if(level == "HIGH"){
        "red"
      } else if(level == "MEDIUM"){
        "gold"
      } else {
        "green"
      }
      wellPanel(
        h3(county), h4(paste("Risk Score:", score)),
        h4(paste("Risk Level:", level)),
        p(paste("Recommended Action:", action)),
        style = paste0("border-left: 10px solid ", color, ";")
      )
    })
    do.call(tagList, cards)
  })
  
  output$inflection_warnings <- renderUI({
    req(nrow(filtered_data()) > 0)
    backup <- if(is.null(input$backup_type)) "1hr" else input$backup_type
    
    latest <- filtered_data() %>%
      group_by(county) %>%
      arrange(run_start_time, .by_group = TRUE) %>%
      slice_tail(n = 1) %>%
      ungroup()
    
    cards <- lapply(seq_len(nrow(latest)), function(i){
      cty <- latest$county[i]
      current <- latest$sum[i]
      thr <- get_inflection_threshold(input$user_type, backup, cty)
      
      if(current >= thr$value){
        status <- "WARNING"
        color <- "red"
        msg <- "Customers out has passed the typical inflection point. Outages this size have usually kept growing toward their peak. Act on your plan now."
      } else if(current >= 0.75 * thr$value){
        status <- "WATCH"
        color <- "gold"
        msg <- "Customers out is approaching the typical inflection point. Get ready to act."
      } else {
        status <- "NORMAL"
        color <- "green"
        msg <- "Customers out is below the typical inflection point. Keep monitoring."
      }
      
      wellPanel(
        h3(paste(cty, "-", status)),
        h4(paste("Customers out now:", format(round(current), big.mark = ","))),
        h4(paste("Warning threshold:", format(round(thr$value), big.mark = ","))),
        p(em(thr$label)),
        p(msg),
        style = paste0("border-left: 10px solid ", color, ";")
      )
    })
    do.call(tagList, cards)
  })
  
  output$checklist <- renderUI({
    req(risk_data())
    top_county <- risk_data() %>% arrange(desc(risk_score)) %>% slice(1)
    checklist <- generate_checklist(input$user_type, top_county$risk_level)
    tags$ul(lapply(checklist, function(item){
      tags$li(item)
    }
    ))
  })
  
  alert_status <- reactiveVal("")
  output$alert_status <- renderText({ alert_status() })
  
  read_alert_form <- function(){
    topic    <- trimws(input$alert_topic)
    
    problems <- character()
    if(!isTRUE(input$alert_consent))
      problems <- c(problems, "Please check the consent box.")
    if(nzchar(topic) && !valid_topic(topic))
      problems <- c(problems, "Topic can only use letters, numbers, - and _ (max 64).")
    
    list(
      problems = problems,
      topic = topic
    )
  }
  
  current_backup <- function(){
    if(is.null(input$backup_type)) "1hr" else input$backup_type
  }
  
  observeEvent(input$alert_subscribe, {
    f <- read_alert_form()
    if(length(f$problems) > 0){
      alert_status(paste(f$problems, collapse = "\n"))
      return()
    }
    
    if(!nzchar(f$topic)){
      f$topic <- new_topic()
      updateTextInput(session, "alert_topic", value = f$topic)
    }
    
    county <- input$alert_county
    thr <- get_inflection_threshold(input$user_type, current_backup(), county)$value
    cur <- get_odin_outage(county)
    
    subs <- load_subscribers()
    same <- subs$county == county & subs$topic == f$topic
    subs <- subs[!same, , drop = FALSE]
    
    subs <- rbind(subs, data.frame(
      county = county, topic = f$topic,
      user_type = input$user_type, backup_type = current_backup(),
      last_reading = cur, last_alert_epoch = NA_real_,
      stringsAsFactors = FALSE
    ))
    save_subscribers(subs)
    
    status <- paste0(
      "Alerts started for ", county, ".\n",
      "Your ntfy topic: ", f$topic, "\n",
      "In the ntfy app, tap + and subscribe to this topic.\n",
      "You'll be notified when customers out reaches ", fmt_num(thr), ".\n",
      if(is.na(cur)) "Could not read ODIN right now; monitoring will begin at the next check."
      else paste0("Current customers out: ", fmt_num(cur), ".")
    )
    if(!is.na(cur) && cur >= thr){
      status <- paste0(status, "\nNote: the count is already at or above the reference, ",
                       "so you'll only be notified after it drops below and crosses again.")
    }
    alert_status(status)
  })
  
  observeEvent(input$alert_test, {
    f <- read_alert_form()
    if(length(f$problems) > 0){
      alert_status(paste(f$problems, collapse = "\n"))
      return()
    }
    
    if(!nzchar(f$topic)){
      topic <- new_topic()
      updateTextInput(session, "alert_topic", value = topic)
      alert_status(paste0(
        "Topic created: ", topic, "\n",
        "In the ntfy app, tap + and subscribe to it.\n",
        "Then click Send Test Message again."
      ))
      return()
    }
    
    results <- character()
    r <- send_notification(f$topic,
                           "TEST from Enabled Power: phone alerts are set up. No outage action needed. Research prototype.",
                           "Enabled Power test")
    results <- c(results, paste("Phone:", if(r$ok) "sent to ntfy (check your phone)" else paste("failed -", r$detail)))
    alert_status(paste(results, collapse = "\n"))
  })
  
  observeEvent(input$alert_unsubscribe, {
    topic <- trimws(input$alert_topic)
    if(!valid_topic(topic)){
      alert_status("Enter the topic you subscribed with.")
      return()
    }
    subs <- load_subscribers()
    match_topic <- valid_topic(topic) & nzchar(subs$topic) & subs$topic == topic
    remove <- match_topic
    save_subscribers(subs[!remove, , drop = FALSE])
    alert_status(paste0("Alerts stopped (", sum(remove), " subscription(s) removed)."))
  })
  
  alert_timer <- reactiveTimer(REFRESH_INTERVAL_MS)
  observeEvent(list(alert_timer(), input$refresh), {
    tryCatch(run_alert_check(), error = function(e) {
      message("Alert check failed: ", conditionMessage(e))
    })
  })
}

shinyApp(ui, server)
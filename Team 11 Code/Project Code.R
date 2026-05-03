# Load required packages
library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(ggplot2)
library(scales) # Note: this may need install.packages("scales") or you could remove it and not format numbers with commas if preferred. Included for better aesthetics.

# Global setup: Load data once
dataset_path <- "Dataset.xlsx"

# Ensure the dataset exists
if (!file.exists(dataset_path)) {
  stop("Dataset.xlsx not found in the current directory.")
}

data_cost <- as.data.frame(read_excel(dataset_path, sheet = "City_Costs"))
data_places <- as.data.frame(read_excel(dataset_path, sheet = "Famous_Places"))
data_stays <- as.data.frame(read_excel(dataset_path, sheet = "Best_Stays"))

# Prepare city list for the UI dropdown
city_choices <- unique(trimws(data_cost$City))

# Define an attractive UI using bslib
ui <- page_sidebar(
  title = "Trip Planner and Travel Management",
  theme = bs_theme(version = 5, bootswatch = "lux", primary = "#2c3e50"),
  
  sidebar = sidebar(
    title = "Trip Details",
    selectizeInput("city", "Select City:", choices = city_choices, selected = city_choices[1]),
    numericInput("days", "Number of Days:", value = 3, min = 1, step = 1),
    numericInput("members", "Number of Members:", value = 2, min = 1, step = 1),
    numericInput("budget", "Budget (Optional):", value = NA, min = 0, step = 500),
    selectInput("transport", "Transport Type:", 
                choices = c("Train" = "train", "Bus" = "bus", "Flight" = "flight", "Car" = "car")),
    selectInput("stay_type", "Stay Type:", 
                choices = c("Standard" = "standard", "Luxury" = "luxury")),
    actionButton("calculate", "Plan My Trip", class = "btn-primary w-100", icon = icon("paper-plane"))
  ),
  
  # Main layout will hold dynamic content
  layout_columns(
    col_widths = c(12),
    uiOutput("error_ui"),
    uiOutput("results_ui")
  )
)

server <- function(input, output, session) {
  
  # Reactive calculations triggered by the "Plan My Trip" button
  trip_data <- eventReactive(input$calculate, {
    req(input$city, input$days, input$members, input$transport, input$stay_type)
    
    city <- input$city
    days <- input$days
    members <- input$members
    budget <- input$budget
    transport <- input$transport
    stay_type <- input$stay_type
    
    # 1. Filter city
    selected_city <- data_cost[tolower(trimws(data_cost$City)) == tolower(city), ]
    
    if (nrow(selected_city) == 0) {
      return(list(error = "City not found in the dataset!"))
    }
    
    # 2. Transport cost calculation
    transport_cost <- switch(transport,
      "train" = selected_city$Train_Cost[1],
      "bus" = selected_city$Bus_Cost[1],
      "flight" = selected_city$Flight_Cost[1],
      "car" = selected_city$Car_Cost[1]
    )
    
    # 3. Hotel selection
    hotel_options <- data_stays[
      tolower(trimws(data_stays$City)) == tolower(city) &
      tolower(trimws(data_stays$Type)) == stay_type,
    ]
    
    if (nrow(hotel_options) > 0) {
      best_hotel <- hotel_options[which.max(hotel_options$Rating), ]
      hotel_cost <- best_hotel$Price_Per_Night[1]
    } else {
      best_hotel <- NULL
      hotel_cost <- selected_city$Stay_Cost_Per_Day[1]
    }
    
    # 4. Cost calculations
    stay_cost <- hotel_cost * days
    food_cost <- selected_city$Food_Cost_Per_Person[1] * members * days
    activity_cost <- selected_city$Activity_Cost_Per_Day[1] * days
    total_cost <- transport_cost + stay_cost + food_cost + activity_cost
    
    # 5. Budget Check
    budget_status <- NULL
    if (is.na(budget) || budget <= 0) {
      suggested_budget <- round(total_cost * 1.10, 2)
      budget_status <- list(
        status = "info",
        title = "Suggested Budget",
        message = paste("With a 10% buffer, you should budget at least", scales::comma(suggested_budget))
      )
    } else if (budget >= total_cost) {
      budget_status <- list(
        status = "success",
        title = "Budget is Sufficient!",
        message = paste("You are under budget by", scales::comma(budget - total_cost))
      )
    } else {
      budget_status <- list(
        status = "danger",
        title = "Budget Exceeded!",
        message = paste("You need an additional", scales::comma(total_cost - budget), "for this trip.")
      )
    }
    
    # 6. Places & Itinerary Day-wise plan
    city_places <- data_places[tolower(trimws(data_places$City)) == tolower(city), ]
    day_plan <- list()
    total_places <- nrow(city_places)
    
    if (total_places > 0) {
      places_per_day <- ceiling(total_places / days)
      index <- 1
      for (d in 1:days) {
        if (index > total_places) break
        end_index <- min(index + places_per_day - 1, total_places)
        day_plan[[d]] <- paste(city_places$Attraction[index:end_index], collapse = ", ")
        index <- end_index + 1
      }
    }
    
    list(
      error = NULL,
      city = city,
      days = days,
      members = members,
      costs = list(
        transport = transport_cost,
        stay = stay_cost,
        food = food_cost,
        activity = activity_cost,
        total = total_cost
      ),
      hotel = best_hotel,
      hotel_default_cost = hotel_cost,
      budget_info = budget_status,
      places = city_places,
      itinerary = day_plan
    )
  })
  
  # Error UI output
  output$error_ui <- renderUI({
    res <- trip_data()
    if (!is.null(res$error)) {
      div(class = "alert alert-danger", res$error)
    } else {
      NULL
    }
  })
  
  # Main Results UI dynamically populated
  output$results_ui <- renderUI({
    res <- trip_data()
    req(is.null(res$error))
    
    # Cost summary boxes using bslib layout API
    v_boxes <- layout_columns(
      value_box(
        title = "Total Cost",
        value = scales::comma(res$costs$total),
        showcase = shiny::icon("dollar-sign", class = "opacity-50")
      ),
      value_box(
        title = "Transport",
        value = scales::comma(res$costs$transport),
        showcase = shiny::icon("car", class = "opacity-50")
      ),
      value_box(
        title = "Stay",
        value = scales::comma(res$costs$stay),
        showcase = shiny::icon("building", class = "opacity-50")
      ),
      value_box(
        title = "Food & Dining",
        value = scales::comma(res$costs$food),
        showcase = shiny::icon("utensils", class = "opacity-50")
      ),
      value_box(
        title = "Activities",
        value = scales::comma(res$costs$activity),
        showcase = shiny::icon("ticket-alt", class = "opacity-50")
      )
    )
    
    # Budget alert box
    budget_alert <- div(
      class = paste0("alert alert-", res$budget_info$status, " mt-3 rounded-3 shadow-sm"),
      h4(class = "alert-heading", res$budget_info$title),
      p(class = "mb-0", res$budget_info$message)
    )
    
    # Best Hotel Card
    hotel_info <- if (!is.null(res$hotel)) {
      card(
        card_header("Best Stay Recommended", class = "bg-primary text-white"),
        card_body(
          h5(res$hotel$Hotel_Name[1]),
          p(paste("Type:", res$hotel$Type[1])),
          p(paste("Rating:", res$hotel$Rating[1], "⭐")),
          p(paste("Price Per Night:", scales::comma(res$hotel$Price_Per_Night[1])))
        )
      )
    } else {
      card(
        card_header("Stay Information"),
        card_body(
          p("No specific accommodations matched the chosen style. Default daily stay cost applied:"),
          p(scales::comma(res$hotel_default_cost))
        )
      )
    }
    
    # Day-wise Plan Card
    itinerary_ui <- if (length(res$itinerary) > 0) {
      dl_content <- tagList()
      for (i in seq_along(res$itinerary)) {
        dl_content <- tagAppendChildren(dl_content,
          tags$dt(class = "text-primary", paste("Day", i)),
          tags$dd(res$itinerary[[i]])
        )
      }
      card(
        card_header("Day-wise Plan"),
        card_body(
          tags$dl(class = "row", dl_content) # Boostrap description list layout
        )
      )
    } else {
      card(
        card_header("Day-wise Plan"),
        card_body("No attractions found for this city.")
      )
    }
    
    # Famous Attractions List Card
    places_ui <- if (nrow(res$places) > 0) {
      card(
        card_header("Famous Attractions"),
        card_body(
          tags$ul(class = "list-group list-group-flush",
            lapply(1:nrow(res$places), function(i) {
              tags$li(class = "list-group-item d-flex justify-content-between align-items-center",
                      res$places$Attraction[i],
                      tags$span(class = "badge bg-secondary rounded-pill", 
                                paste0(res$places$Recommended_Time_Hours[i], " hrs")))
            })
          )
        )
      )
    } else {
      NULL
    }
    
    # Plot Card
    plot_ui <- card(
      card_header("Cost Distribution"),
      card_body(
        plotOutput("cost_pie_chart", height = "300px")
      )
    )
    
    # Assemble the dynamic result layout
    div(
      v_boxes,
      budget_alert,
      br(),
      layout_columns(
        col_widths = c(6, 6),
        hotel_info,
        plot_ui
      ),
      br(),
      layout_columns(
        col_widths = c(6, 6),
        itinerary_ui,
        places_ui
      )
    )
  })
  
  # Logic to render the pie chart visualization
  output$cost_pie_chart <- renderPlot({
    res <- trip_data()
    req(is.null(res$error))
    
    cost_df <- data.frame(
      Category = c("Transport", "Stay", "Food", "Activities"),
      Amount = c(res$costs$transport, res$costs$stay, res$costs$food, res$costs$activity)
    )
    
    # Remove $0 categories from plot
    cost_df <- cost_df[cost_df$Amount > 0, ]
    
    ggplot(cost_df, aes(x = "", y = Amount, fill = Category)) +
      geom_bar(stat = "identity", width = 1, color = "white", size = 1) +
      coord_polar("y", start = 0) +
      theme_void() +
      geom_text(aes(label = scales::comma(Amount)), position = position_stack(vjust = 0.5), color = "white", fontface = "bold") +
      scale_fill_brewer(palette = "Set2") +
      theme(legend.title = element_blank(), legend.position = "right")
  })
}

# Run the application 
shinyApp(ui = ui, server = server)

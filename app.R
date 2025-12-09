
# Load libraries 
library(here)
library(shiny)
library(bslib)
library(thematic)
library(tidyverse)
library(DT)
library(sf)
library(leaflet)
library(tmap)

# Load the data using a relative path 
cyber_df <- readRDS("data/nvd_df.rds")  
glimpse(cyber_df)

# Clean the data
cyber_df <- cyber_df |>
  mutate(
    vendor_country = if_else(vendor_country == "Unknown", NA, vendor_country),
    vendor_country = case_when(
      vendor_country == "England" ~ "United Kingdom",
      vendor_country == "Scotland" ~ "United Kingdom",
      vendor_country == "United States" ~ "United States of America",
      vendor_country == "United State" ~ "United States of America",
      vendor_country == "Czech Republic" ~ "Czechia",
      vendor_country == "German" ~ "Germany",
      .default = vendor_country
    )
  ) 

# Enable automatic theme
thematic_shiny(font = "auto")

# UI
ui <- fluidPage(
  
  # Theme
  theme = bs_theme(version = 5, bootswatch = "litera"),
  
  # Browser tab title
  tags$head(
    tags$title("Cyber Vulnerabilities Dashboard")
  ),
  
  # Page title
  titlePanel("Cyber Vulnerabilities Dashboard"),
  
  # Tabs
  tabsetPanel(
    
    # Introduction tab
    tabPanel(
      "Introduction",
      tags$div(
        
        tags$strong("About the App"), 
        tags$p("The Cyber Vulnerabilities Outlook app allows U.S. national security advisers to track cyber vulnerabilities internationally. By using this app, users can understand differences in the severity of cyber threats by country, changes in vulnerabilities over time, and factors contributing to severity. The data spans from 1988 to 2025, providing a long-term view of cyber vulnerabilities globally."),
        br(),
        
        tags$strong("About the Data"),
        tags$p("Our analysis relies solely on the National Vulnerability Database (NVD) API. We extracted the following variables: cve_id, source_identifier, year_published, date_published, date_last_modified, vulnerability_status, description, type, base_severity, exploitability_score, impact_score, obtain_all_privilege, obtain_user_privilege, obtain_other_privilege, user_interaction_required, part, vendor, and product."),
        tags$p("For country information, we used vendor country as a proxy for security standards and infrastructure. The top 500 vendors with the most CVE IDs were mapped to their country. Vendors outside this list or without available country information were labeled 'Unknown'."),
        br(),
        
        tags$strong("Recent Trends"),
        tags$p("Recent studies show that 56% of public-sector executives are uncertain whether their defenses are adequate against evolving attack strategies, and 75% of security failures stem from weak identity and access controls. Meanwhile, in the U.S. alone, the FBI reported nearly 860,000 cybercrime complaints in 2024, with financial losses soaring to $16.6 billion, up approximately 33 percent from the previous year."),
        tags$p("In October 2023, CISA and the National Security Agency (NSA) jointly published advisory AA23-278A highlighting the top ten most common cybersecurity misconfigurations. The list warns that many organizations still operate with default configurations of software and applications, and that unfettered code execution by unverified programs remains a critical risk. These misconfigurations reflect systemic weaknesses even in organizations with mature cyber-postures, underscoring the importance of tracking and mitigating vulnerabilities at the national-security level."),
        br(),
        
        tags$strong("Top Cyber Threats & Targeted Industries"),
        tags$p("Cybercriminals focus on industries where attacks yield high financial, operational, or strategic impact. According to Cyble, the top five industries most frequently targeted are:"),
        tags$p("Government & Public Sector: agencies hold critical data and infrastructure."),
        tags$p("Energy & Utilities: control systems and supply chains are high-risk."),
        tags$p("Healthcare: patient data and operational continuity make them prime targets."),
        tags$p("Manufacturing: interconnected operational technology and supply chains are vulnerable."),
        tags$p("Financial Services: access to funds and sensitive customer data attract sophisticated attacks."),
        br(),
        
        tags$strong("Data Key"),
        tags$p("cve_id: Unique identifier for a vulnerability"),
        tags$p("year_published: Year the CVE was published"),
        tags$p("base_severity: Low, Medium, or High severity rating"),
        tags$p("impact_score: Quantitative measure of vulnerability impact"),
        tags$p("exploitability_score: Likelihood the vulnerability can be exploited"),
        tags$p("part: Affected part (application, operating system, hardware)"),
        tags$p("vendor: Software or hardware vendor"),
        tags$p("product: Product name"),
        br(),
        
        tags$strong("Sources"),
        tags$p(a("CISA Cyber Threats and Advisories", href = "https://www.cisa.gov/topics/cyber-threats-and-advisories")),
        tags$p(a("EY Top Seven Government and Public Sector Cyber Trends", href = "https://www.ey.com/en_us/insights/government-public-sector/top-seven-government-and-public-sector-cyber-trends")),
        tags$p(a("CISA Advisory AA23-278A", href = "https://www.cisa.gov/news-events/cybersecurity-advisories/aa23-278a")),
        tags$p(a("Cyble Top 10 Industries Targeted by Cybercriminals", href = "https://cyble.com/blog/top-10-industries-targeted-by-cybercriminals/")),
        tags$p(a("USAFacts Cyber Attack Statistics", href = "https://usafacts.org/articles/how-many-cyber-attacks-occur-in-the-us/"))
        
      ) # end of div
    ), # end of Introduction tab
    
    # Country Impact Scores tab
    tabPanel(
      "Country Impact Scores",
      fluidRow(
        column(12, "Mean Impact Scores by Country", tmapOutput("country_map")) # end of col
      ), # end of fluid row
      tags$div(
        br(),
        tags$strong("About the Map"), 
        tags$p("This map combines the data from the NVD API with geographical data from the tmap package. The color shade within each country represents the intensity of the mean cyber vulnerability impact score within each country. Users are encouraged to click on a country of interest to gather additional country-level information and view the exact impact score.")
      )
    ), # end of Country Impact Scores tab

    # Parts tab
    tabPanel(
      "Part Impact Scores",
      sidebarLayout(
        sidebarPanel(
          
          #Year Input
          selectInput(
            "heat_year_select",
            "Select Year(s):",
            sort(unique(as.character(cyber_df$year_published))), #as character so it can be used as input 
            multiple = TRUE, 
            selected = NULL
            
          ), #end of year selection
          
          #Country (multiple okay)
          selectInput(
            "heat_country_select",
            "Select Countries:",
            unique(cyber_df$vendor_country),
            multiple = TRUE
          ), #end of country selection 
          
          #Product (multiple)
          selectInput(
            "heat_product_select",
            "Select Products:",
            choices = NULL,     
            multiple = TRUE
          ), #end of product selection
          
          # Vendor 
          selectizeInput(
            "heat_vendor_select",
            "Select Vendors:",
            choices = NULL,      
            multiple = TRUE
          ), #end of vendor selection 
          
          #Part
          checkboxGroupInput(
            "heat_part_select",
            "Select Parts:",
            choices = c("Application" = "a", "Operating System" = "o", "Hardware" = "h")
            
          ) #end of part selection
        ), # end of sidebar panel
        mainPanel(
          fluidRow(
            column(12, "Impact Score by Part", plotOutput("part_boxplots"))
          ), # end of fluid row
          fluidRow(
            column(12, "Impact Score Summary", verbatimTextOutput("part_summary")) # end of col
          ) # end of fluid row
        ) # end of mainPanel
      ) # end of sidebarLayout
    ), # end of Parts tab
    
    # Statistical Analysis tab
    tabPanel(
      "Statistical Analysis",
      sidebarLayout(
        sidebarPanel(
          
          #Year Input
          selectInput(
            "stat_year_select",
            "Select Year(s):",
            sort(unique(as.character(cyber_df$year_published))), #as character so it can be used as input 
            multiple = TRUE, 
            selected = NULL
          ), #end of year selection
          
          #Country (multiple okay)
          selectInput(
            "stat_country_select",
            "Select Countries:",
            unique(cyber_df$vendor_country),
            multiple = TRUE
          ), #end of country selection 
          
          #Product (multiple)
          selectInput(
            "stat_product_select",
            "Select Products:",
            choices = NULL,     
            multiple = TRUE
          ), #end of product selection
          
          # Vendor 
          selectizeInput(
            "stat_vendor_select",
            "Select Vendors:",
            choices = NULL,      
            multiple = TRUE
          ), #end of vendor selection 
          
          #Part
          checkboxGroupInput(
            "stat_part_select",
            "Select Parts:",
            choices = c("Application" = "a", "Operating System" = "o", "Hardware" = "h")
            
          ), #end of part selection
         
           # plot customization
          hr(), # horizontal line to separate from other filters
          h5("Scatter Plot Options", style = "font-weight: bold"), # smaller heading
          selectInput(
            "color_by",
            "Color Points By:",
            choices = c("Base Severity" = "base_severity",
                        "Part Type" = "part",
                        "None" = "none"),
            selected = "base_severity"
          ),
          checkboxInput("add_trend", "Add Trend Line", value = TRUE) # trend line checkbox
          
        ), # end of sidebar panel
        mainPanel(
         fluidRow(
           column(12, "Scatterplot: Exploitability vs Impact Scores", plotOutput("scatter_plot_1", height = "500px")) # scatter plot section
         ),
          br(),
          fluidRow(
            column(12, "Correlation Analysis", verbatimTextOutput("correlation_output")) # correlation analysis for scatter plot
          ),
         fluidRow(
           column(12, "ANOVA Test", verbatimTextOutput("anova_output")) # ANOVA analysis
           ), # end of col
         fluidRow(
           column(12, "Post-hoc Analysis (Tukey HSD)", verbatimTextOutput("posthoc_output"))#end of post hoc
           )
         ) # end of fluid row
        ) # end of mainPanel
        ), # end of sidebarLayout
     # end of Statistical Analysis tab
    # Data Table tab
    tabPanel(
      "Data Table",
      fluidRow(
        column(12, dataTableOutput("cyber_table")) # end of col
      ) # end of fluid row
    ) # end of Data Table tab
  
  ) # end of tabsetPanel
)

 # end of fluidPage


# Server
server <- function(input, output, session) {
  
  # reactive dataset that auto updates based on filter changes for statistical analysis
  stat_data <- reactive({
    data <- cyber_df
    # filters based on user input
    if (!is.null(input$stat_year_select) && length(input$stat_year_select) > 0) {
      data <- data %>% filter(year_published %in% input$stat_year_select) # filter by selected years
    }
    
    if (!is.null(input$stat_country_select) && length(input$stat_country_select) > 0) {
      data <- data %>% filter(vendor_country %in% input$stat_country_select) # filter by selected countries
    }
    
    if (!is.null(input$stat_product_select) && length(input$stat_product_select) > 0) {
      data <- data %>% filter(product %in% input$stat_product_select) # filter by selected products
    }
    
    if (!is.null(input$stat_vendor_select) && length(input$stat_vendor_select) > 0) {
      data <- data %>% filter(vendor %in% input$stat_vendor_select) # filter by selected vendors
    }
    
    if (!is.null(input$stat_part_select) && length(input$stat_part_select) > 0) {
      data <- data %>% filter(part %in% input$stat_part_select) # filter by selected parts
    }
    
    return(data) # return filtered data set
  }) # end of reactive data
  
  # scatter plot output
  output$scatter_plot_1 <- renderPlot({
    data <- stat_data() # get filtered data
    if (nrow(data) == 0) { # check if data is empty
      return(ggplot() +
               geom_text(aes(x = 0.5, y = 0.5, label = "No data avaialble for selected filters"))+ # display message if no data
               theme_void())
    }
    # base scatter plot
    p <- ggplot(data, aes(x = exploitability_score, y = impact_score))  # create ggplot with x and y axes
    
    # points with colors
    if (input$color_by == "none") {
      p <- p + geom_point(color = "blue", alpha = 0.6)  # add blue points if no color selection
    } else if (input$color_by == "base_severity") {
      p <- p + geom_point(aes(color = base_severity), alpha = 0.6) # color points by base severity
    } else if (input$color_by == "part") {
      p <- p + geom_point(aes(color = part), alpha = 0.6) # color points by part type
    }
    
    # trend line
    if (input$add_trend) {
      p <- p + geom_smooth(method = "lm", se = TRUE, color = "darkred", alpha = 0.1) # add linear trend line with confidence interval
    }
    
    if (input$color_by == "base_severity") {
      p <- p + scale_color_manual(
        values = c("LOW" = "green", "MEDIUM" = "lightblue", "HIGH" = "red"), # set colors for severity levels
        name = "Base Severity" # legend title 
      )
    } else if (input$color_by == "part") {
      p <- p + scale_color_manual(
        values = c("a" = "#E69F00", "o" = "#56B4E9", "h" = "#009E73"), # set colors for part types
        labels = c("a" = "Application", "o" = "Operating System", "h" = "Hardware"), # set readable labels
        name = "Part Type" # legend title
      )
    }
    # final styling for plot
    p + 
      labs(
        title = "Relationship Between Exploitability and Impact Scores", # plot title
        x = "Exploitability Score", # x-axis label
        y = "Impact Score",  # y-axis label
        subtitle = "Higher exploitability scores indicate easier-to-exploit vulnerabilities" # plot subtitle
      ) +
      scale_x_continuous(limits = c(0, 10.5), breaks = seq(0, 10, 2)) + # set x-axis limits and breaks
      scale_y_continuous(limits = c(0, 10.5), breaks = seq(0, 10, 2)) + # set y-axis limits and breaks
      theme_minimal() + 
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold", size = 14), # center and bold title
        plot.subtitle = element_text(hjust = 0.5, size = 10), # center subtitle
        panel.grid.minor = element_blank(),  # Remove minor grid lines
        panel.grid.major = element_line(color = "gray90", size = 0.2),  # Lighter grid lines
        axis.text = element_text(size = 10), # axis text size
        axis.title = element_text(size = 12, face = "bold") # bold axis titles
        )
  }) # end of scatter plot
  
  # Correlation analysis output 
  output$correlation_output <- renderPrint({
    data <- stat_data() # get filtered data
    if (nrow(data) == 0) return("No data available for correlation analysis") # return message if no data
    
    # Remove rows with missing values for correlation
    clean_data <- data %>% 
      filter(!is.na(exploitability_score) & !is.na(impact_score)) # remove rows with missing scores
    
    if (nrow(clean_data) == 0) return("No complete cases for correlation analysis") # return message if no complete cases
    
    cor_test <- cor.test(clean_data$exploitability_score, clean_data$impact_score) # calculate correlation test
    # output table
    cat("CORRELATION ANALYSIS\n") # section header
    cat("===================\n") # separator line
    cat("Variables: Exploitability Score vs Impact Score\n") # variables being correlated
    cat("Sample Size:", nrow(clean_data), "vulnerabilities\n")  # number of data points
    cat("Correlation Coefficient (r):", round(cor_test$estimate, 3), "\n") # correlation coefficient
    cat("P-value:", ifelse(cor_test$p.value < 0.001, "< 0.001", round(cor_test$p.value, 4)), "\n")  # p-value with formatting
    cat("95% Confidence Interval:", paste(round(cor_test$conf.int, 3), collapse = " to "), "\n") # confidence interval
    
    # Interpretation
    cat("\nINTERPRETATION\n") # interpretation header
    cat("==============\n") # separator line
    if (abs(cor_test$estimate) < 0.3) {
      cat("Weak correlation") # weak correlation interpretation
    } else if (abs(cor_test$estimate) < 0.7) {
      cat("Moderate correlation") # moderate correlation interpretation
    } else {
      cat("Strong correlation") # strong correlation interpretation
    }
    
    if (cor_test$estimate > 0) {
      cat(" - Positive relationship: Higher exploitability tends with higher impact") # positive relationship
    } else {
      cat(" - Negative relationship: Higher exploitability tends with lower impact") # negative relationship
    }
  }) # end of correlation output

  # ANOVA test output
output$anova_output <- renderPrint({
  data <- stat_data()
  
  # Check if any data exists
  if (nrow(data) == 0) return("No data available for ANOVA")
  
  # Remove missing values
  data <- data %>% 
    filter(!is.na(impact_score), !is.na(part))
  
  if (nrow(data) == 0) return("Not enough data for ANOVA")
  
  # One-way ANOVA: impact score explained by part type
  model <- aov(impact_score ~ part, data = data)
  
  summary(model)
})  #end of anova output


#Post Hoc analysis
# Post-hoc test (Tukey HSD) output
output$posthoc_output <- renderPrint({
  data <- stat_data()
  
  # Filter missing values
  data <- data %>% filter(!is.na(impact_score), !is.na(part))
  
  if (nrow(data) == 0) return("No data available for post-hoc analysis")
  
  # One-way ANOVA model
  model <- aov(impact_score ~ part, data = data)
  
  # Tukey HSD post-hoc test
  tukey <- TukeyHSD(model)
  
  print(tukey)
}) #end of post hoc 


  # DataTable output
  output$cyber_table <- renderDataTable({
    datatable(
      cyber_df,
      options = list(
        pageLength = 20, # default setting for pages is 20                 
        lengthMenu = c(10, 20, 50, 100), # choose how many rows you want to see 
        scrollX = TRUE, # scroll horizontally                
        scrollY = TRUE, # scroll vertically 
        searchHighlight = TRUE # highlight search results
      ), # end of options list
      rownames = TRUE,
      filter = "top" # gives search for cols at the top 
    ) # end of datatable
  }) # end of renderDataTable
  
  # Country map output
  output$country_map <- renderTmap({
    
    mean_impact_cve <- cyber_df |>
      filter(!is.na(vendor_country)) |>
      filter(vendor_country != "Unknown") |>
      mutate(
        vendor_country == as.factor(vendor_country),
        cve_id == as.factor(cve_id)
      ) |>
      group_by(vendor_country) |>
      summarise(
        mean_impact_score = mean(impact_score, na.rm = TRUE),
        num_cve = n_distinct(cve_id)
      ) 
    
    data(World)
    tmap_mode("view")
    world_tmap_cve <- World |>
      left_join(mean_impact_cve, by = c("name" = "vendor_country"))
    
    world_tmap_cve <- world_tmap_cve |>
      relocate(
        mean_impact_score, .after = name
        )
    
    tm_shape(world_tmap_cve) +
      tm_polygons(
        fill = "mean_impact_score",
        fill.scale = tm_scale_continuous(values = "viridis"),
        fill.legend = tm_legend(
          title = "Mean Impact Score")
      ) +
      tm_layout(title = "Mean Cyber Vulnerability Impact Score") +
      tm_view(
        set.view = c(lng = -1.5, lat = 53.4, zoom = 1)
      )
  })
  
  # Product selectize for heat 
  updateSelectizeInput(
    session,
    "heat_product_select",
    choices = sort(unique(cyber_df$product)),
    server = TRUE
  )
  
  # Vendor selectize for heat
  updateSelectizeInput(
    session,
    "heat_vendor_select",
    choices = sort(unique(cyber_df$vendor)),
    server = TRUE
  )
  
  # Product selectize for stat
  updateSelectizeInput(
    session,
    "stat_product_select",
    choices = sort(unique(cyber_df$product)),
    server = TRUE
  )
  
  # Vendor selectize for stat 
  updateSelectizeInput(
    session,
    "stat_vendor_select",
    choices = sort(unique(cyber_df$vendor)),
    server = TRUE
  )
  
  #Boxplot outputs 
  
  #reactive element for graphing 
  part_data <- reactive({
    #load the data working with 
    df <- cyber_df 
    
    # if data is nit null in heat_year_slect and length of heat_year_sleect is greater than zero filiter the data of 
    #year_published to be in heat_year_select
    if (!is.null(input$heat_year_select) && length(input$heat_year_select) > 0) {
      df <- df |> 
        filter(year_published %in% input$heat_year_select)
    } #end of condition in heat_year_select 
    
    #if the data is not null for the country selection and length of is greater than zero filiter the data 
    # so that the vendor country is in the heat_country_select 
    if (!is.null(input$heat_country_select) && length(input$heat_country_select) > 0) {
      df <- df |> 
        filter(vendor_country %in% input$heat_country_select)
    } #end of condition for country vendor 
    
    #if the data is not null for the products in product select and values are greater than zero 
    #filter the data so that product is in the product select for heat maps 
    if (!is.null(input$heat_product_select) && length(input$heat_product_select) > 0) {
      df <- df |>
        filter(product %in% input$heat_product_select)
    } #end of conditions in the product selection 
    
    #same thing for vendor selection 
    if (!is.null(input$heat_vendor_select) && length(input$heat_vendor_select) > 0) {
      df <- df |>
        filter(vendor %in% input$heat_vendor_select)
    } #end of conditions in vendor selection 
    #same for part selection 
    if (!is.null(input$heat_part_select) && length(input$heat_part_select) > 0) {
      df <- df |> 
        filter(part %in% input$heat_part_select)
    } #end of conditions in part selection 
    
    df
    
    }) #end of reactive element 
  
  #boxplot output 
  output$part_boxplots <- renderPlot({
    df <- part_data() 
    df <- df |> filter(!is.na(part))
    
    #if the number or rows in the data selected is zero don't generate a plot and give an error message 
    if (nrow(df) == 0) {
      return(ggplot() +
               geom_text(aes(0.5, 0.5, label = "No data available for chosen filters")) +
               theme_void())
      }
      
      #Convert part codes for graphing 
      df <- df |>
        mutate(
          part_label = recode(part,
                              "a" = "Application",
                              "o" = "Operating System",
                              "h" = "Hardware"
          )
        )
      
      #create the plot using the df data, x axis is the part labels, y is the impact score and want to color by parts 
      ggplot(df, aes(x = part_label, y = impact_score, fill = part_label)) +
        geom_boxplot(alpha = 0.75) +
        labs(
          x = "Part Type",
          y = "Impact Score",
          title = "Distribution of Impact Scores by Part"
        ) +
        theme_minimal(base_size = 14) 
        

    
  }) #end of boxplot outputs 
  
  #summary output based on boxplots 
  
  output$part_summary <- renderPrint({
    df <- part_data()
    
    #if number of rows in the data set are zero return a error message 
    if (nrow(df) == 0) {
      return("No data available for summary with the selected filters.")
    }
    
    #edit df so that the labels are readable 
    df <- df |>
      mutate(
        part_label = recode(part,
                            "a" = "Application",
                            "o" = "Operating System",
                            "h" = "Hardware"
        ) 
      )
    
    #filter the data to get rid of na for analysis 
    df <- df |>
      filter(!is.na(part))
    
    #create the summary for the boxplots 
    summary_stats <- df |>
      group_by(part_label) |>
      summarise(
        n = n(),
        mean_impact = round(mean(impact_score, na.rm = TRUE), 2),
        median_impact = round(median(impact_score, na.rm = TRUE), 2),
        iqr = round(IQR(impact_score, na.rm = TRUE), 2),
        min = round(min(impact_score, na.rm = TRUE), 2),
        max = round(max(impact_score, na.rm = TRUE), 2)
      )
    
    print(summary_stats)
    
    highest <- summary_stats |>
      arrange(desc(mean_impact)) |>
      slice(1)
    top_part <- highest$part_label
    high_mean <- highest$mean_impact
    
    interpretation_text <- glue::glue(
      "{top_part} shows the highest average impact score ({high_mean}). 
      Greater median and IQR values indicate more severe and variable vulnerabilities.")
    
    cat(interpretation_text)
    
    }) #end of summary output for boxplots 
  

  

  
  } # end of server

# Run the app
shinyApp(ui = ui, server = server)


  

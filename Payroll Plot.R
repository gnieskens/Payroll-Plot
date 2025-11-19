#load packages
library(shiny)
library(mlbplotR)
library(dplyr)
library(ggplot2)
library(readr)
library(readxl)
library(stringr)

# Read the payroll data csv
payroll_data <- read_csv("Payroll Data - Sheet1.csv") %>%
  mutate(
    Team = if_else(Team == "ATH", "OAK", Team)
  )
# join with teams.csv for team abbreviations
teams <- read_csv("teams.csv")
teams <- teams %>%
  mutate(
    Team = if_else(Team == "ATH", "OAK", Team)
  )

# Join payroll data with teams data and clean up abbreviations for plotting
paydata <- inner_join(payroll_data, teams, by = "Team")
paydata<- paydata %>%
  mutate(
    `2026 Projected Payroll` = as.numeric(str_remove_all(`2026 Projected Payroll`, "[$M]"))
  )
paydata <- paydata %>%
  mutate(team = recode(Team,
                       "ARI" = "AZ",
                       "CHW" = "CWS",
                       "KCR" = "KC",
                       "SDP" = "SD",
                       "SFG" = "SF",
                       "TBR" = "TB",
                       "WSN" = "WSH"))

# Get variable list for selection in shiny app
varlist <- names(paydata)

myplot <- function(league, x_var, y_var){
  paydata_tmp <- paydata
  if (league == "NL") paydata_tmp <- filter(paydata_tmp, League == "NL")
  if (league == "AL") paydata_tmp <- filter(paydata_tmp, League == "AL")
  
  x_avg <- mean(paydata_tmp[[x_var]], na.rm = TRUE)
  y_avg <- mean(paydata_tmp[[y_var]], na.rm = TRUE)
  
  ggplot(paydata_tmp, aes(.data[[x_var]], .data[[y_var]])) +
    geom_mlb_logos(aes(team_abbr = team), width = 0.075) +
    geom_hline(yintercept = y_avg, color = "red", linetype = "dashed") +
    geom_vline(xintercept = x_avg, color = "red", linetype = "dashed") +
    labs(
      x = "Wins in 2025",
      y = "Projected Payroll for 2026 (in Millions)"
    ) +
    ggtitle("     Projected Payroll vs Recent Performance") +
    scale_x_continuous(breaks = seq(40, 100, by = 5)) +
    scale_y_continuous(breaks = seq(50, ceiling(max(paydata_tmp[[y_var]], na.rm = TRUE)/25)*25, by = 25)) +
    theme(text = element_text(size = 18))
}

ui <- fluidPage(
  theme = bslib::bs_theme(version = 4, bootswatch = "superhero"),
  
  fluidRow(
    # Sidebar panel
    column(4,
           wellPanel(
             h3("Exploring MLB Team Payroll Data"),
             hr(),
             selectInput("xvar", "Select Horizontal Variable:", varlist, selected = varlist[1]),
             selectInput("yvar", "Select Vertical Variable:", varlist, selected = varlist[2]),
             radioButtons("league", "Select League:", choices = c("NL", "AL", "All Teams"), selected = "All Teams")
           )
    ),
    
    # Main panel
    column(8,
           hr(),
           plotOutput("plot", height = "650px", width = "800px"),
           hr(),
           p("Data is collected from Fangraphs."),
           p("I took the projected payrolls for next season as of 11/18 with the 2025 win totals to show which teams are in the 'risk averse circle'."),
           p("The risk-averse circle is the group of teams that do not have a big enough payroll to absorb the financial risk, but are not bad enough to freely take upside gambles in Free Agency.")
    )
  )
)

server <- function(input, output, session) {
  output$plot <- renderPlot({
    myplot(input$league, input$xvar, input$yvar)
  }, res = 96)
}

shinyApp(ui, server)


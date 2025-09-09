# ===============================================================================
# PROJECT: 2008 crisis

# Shiny dashboard I have created analyzes how countries from different income
# groups responded to and recovered from the 2008 global financial crisis.

# I decided to divide the data into 3 groups:
# Pre-crisis phase from 2005 to 2007
# Crisis years from 2008 to 2009
# Recovery phase from 2010 to2016


# Load Required Libraries
library(shiny)         
# Core Shiny framework for creating web applications
library(shinydashboard) 
# Enhanced dashboard layout and components for Shiny
library(plotly)        
# Interactive plotting library for creating dynamic charts
library(ggplot2)        
# Grammar of graphics plotting system
library(dplyr)         
# Data manipulation and transformation functions
#library(DT)            
# DataTables implementation for interactive tables in Shiny
library(httr2)         
# Modern HTTP client for API requests (newer version)
library(httr)          
# HTTP client library for web API interactions (older version)
library(mosaic)         
# Simplified and powerful tools for teaching and learning statistics
library(tidyverse)     
# Collection of core tidy packages


# Countries selected based on UNCTAD report on the 2008–2009 financial crisis impact:
# https://unctad.org/system/files/official-document/gdsmdp20101_en.pdf

# I chose diverse regions and income groups, all significantly affected by the global financial crisis.

#download the data from worldbank
req <- request("https://api.worldbank.org/v2/country/IRL;ESP;GBR;LVA;UKR;ARG;ZAF;IND;THA;EGY/indicator/NY.GDP.MKTP.KD.ZG?per_page=1200&format=json&date=2005:2016")
#This code creates a request to download annual GDP growth data from the World Bank for 10 countries , covering the years 2005 to 2016. It prepares the data in JSON format with enough entries per page to include all years and countries.

req
req_dry_run(req)
response <- req_perform(req)
resp_status(response)
resp_status_desc(response)
##200 and ok means that we have downloaded it successfully.
result <- resp_body_json(response)
#extracts the content of the API response and converts it from JSON format into an R-readable list or data structure.
result <- result[[2]]
#we dont need the first row 


Country <- unlist(lapply(result, '[[', "countryiso3code"))
CountryName <- unlist(lapply(result, function(x) x$country$value))
Year <- unlist(lapply(result, '[[', "date"))
GDP_growth <- unlist(lapply(result, '[[', "value"))
#these extracts the information. we have to work on vectors not on lists
Year <- as.numeric(Year)
#This Converts the Year column from character to numeric format so it can be used for calculations, filtering, or plotting.


##absolutely same happens to the following lines:
req <- request("https://api.worldbank.org/v2/country/IRL;ESP;GBR;LVA;UKR;ARG;ZAF;IND;THA;EGY/indicator/NE.GDI.TOTL.ZS?per_page=1200&format=json&date=2005:2016")
req
req_dry_run(req)
response <- req_perform(req)
resp_status(response)
resp_status_desc(response)
result <- resp_body_json(response)
result <- result[[2]]
Capital_formation <- unlist(lapply(result, '[[', "value"))

req <- request("https://api.worldbank.org/v2/country/IRL;ESP;GBR;LVA;UKR;ARG;ZAF;IND;THA;EGY/indicator/SL.UEM.TOTL.ZS?per_page=1200&format=json&date=2005:2016")
req
req_dry_run(req)
response <- req_perform(req)
resp_status(response)
resp_status_desc(response)
result <- resp_body_json(response)
result <- result[[2]]
Unemployment <- unlist(lapply(result, '[[', "value"))

req <- request("https://api.worldbank.org/v2/country/IRL;ESP;GBR;LVA;UKR;ARG;ZAF;IND;THA;EGY/indicator/SL.UEM.1524.ZS?per_page=1200&format=json&date=2005:2016")
req
req_dry_run(req)
response <- req_perform(req)
resp_status(response)
resp_status_desc(response)
result <- resp_body_json(response)
result <- result[[2]]
Youth_unemployment <- unlist(lapply(result, '[[', "value"))

req <- request("https://api.worldbank.org/v2/country/IRL;ESP;GBR;LVA;UKR;ARG;ZAF;IND;THA;EGY/indicator/SL.EMP.VULN.ZS?per_page=1200&format=json&date=2005:2016")
req
req_dry_run(req)
response <- req_perform(req)
resp_status(response)
resp_status_desc(response)
result <- resp_body_json(response)
result <- result[[2]]
Vulnerable_emp <- unlist(lapply(result, '[[', "value"))

req <- request("https://api.worldbank.org/v2/country/IRL;ESP;GBR;LVA;UKR;ARG;ZAF;IND;THA;EGY/indicator/FP.CPI.TOTL.ZG?per_page=1200&format=json&date=2005:2016")
req
req_dry_run(req)
response <- req_perform(req)
resp_status(response)
resp_status_desc(response)
result <- resp_body_json(response)
result <- result[[2]]


##now we have variables and should make one big tibble .
crisisdata <- tibble(
  Country = Country,
  CountryName = CountryName,
  Year = Year,
  GDP_growth = GDP_growth,
  Capital_formation = Capital_formation,
  Unemployment = Unemployment,
  Youth_unemployment = Youth_unemployment,
  Vulnerable_emp = Vulnerable_emp)

view(crisisdata)

##check the lengths. it should be 120, 10 countries x 12 years
lengths(crisisdata)

#summary anaysis gives us quick statistical overview of your dataset
summary(crisisdata) 

##check if there are any NA s once again
anyNA(crisisdata)


#now we need income groups from worldbank 
req <- request("https://api.worldbank.org/v2/country/IRL;ESP;GBR;LVA;UKR;ARG;ZAF;IND;THA;EGY/?format=json&per_page=1000")
response <- req_perform(req)
result <- resp_body_json(response)[[2]]

#unlist once again so we will be able to work on them smoothly 


CountryID <- unlist(lapply(result, '[[', "id"))
CountryName <- unlist(lapply(result, '[[', "name"))
IncomeLevel <- unlist(lapply(result, function(x) x$incomeLevel$value))

##create a tibble 
countrybyincome <- tibble(
  Country = CountryID,
  CountryName = CountryName,
  IncomeLevel = IncomeLevel
)

view(countrybyincome)

##now we the income level information to crisisdata by matching country names  so we can analyze differences by income group.
crisisdata <- left_join(crisisdata, countrybyincome %>% select(CountryName, IncomeLevel), by = "CountryName")
view(crisisdata)


#our tibble is ready :)

#Analysis question1:
# How did investment levels (capital formation) behave across countries
# and income groups in the years leading up to the 2008 financial crisis (2005–2007)?

#Variables: 
#Unemployment: The percentage of people in the labor force who are actively looking for a job but don’t have one
#Capital_formation: The percentage of a country's GDP invested in things like buildings, infrastructure, equipment (a measure of investment)

#Filter the dataset to include only the years before the crisis
before_crisis <- crisisdata %>%
  filter(Year %in% c(2005, 2006, 2007))

#Calculate the correlation between unemployment and capital formation
# for each country to understand the relationship between the two
correlation_check <- crisisdata %>%
  group_by(CountryName) %>%
  summarise(cor = cor(Unemployment, Capital_formation))
correlation_check

#This chart shows how investment and unemployment were connected during the 2008 
#crisis in each country. A negative number like –0.98 for Spain means that as 
#investment dropped, unemployment rose—a strong sign that the crisis hurt jobs when
#economies stopped investing. A positive number for example we got  0.37 for Argentina
#suggests that investment and unemployment moved somewhat in the same direction, which 
#is less typical. Countries like Egypt, Ireland, and the UK had very strong negative 
#relationships, meaning they suffered worse job losses when investment fell. In contrast,
#Thailand’s near-zero value means there was almost no link between investment and unemployment.


crisis_filtered <- crisisdata %>%
  filter(!CountryName %in% c("Thailand", "India", "Argentina"))

#because, based on the correlation  these three countries had either weak or positive 
#correlations between Unemployment and Capital Formation:

# Create a scatter plot to visualize the relationship between
# unemployment and capital formation during the pre-crisis period
ggplot(before_crisis) +
  aes(x = Unemployment, y = Capital_formation, color = Country) +
  geom_point(size = 4, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "black") +
  labs(
    title = "Unemployment and Capital Formation (2005–2007)",
    subtitle = "Colored by country",
    x = "Unemployment Rate (%)",
    y = "Gross Capital Formation (% of GDP)"
  ) +
  scale_color_manual(values = c(
    "IRL" = "green",
    "ESP" = "red",
    "GBR" = "white",
    "LVA" = "darkred",
    "EGY" = "brown",
    "ZAF" = "black",
    "UKR" = "yellow"
  )) +
  theme_minimal()

#We see a clear negative trend — countries with higher unemployment tended to have 
#lower investment levels. For example, South Africa (ZAF) had the highest unemployment 
#and the lowest capital formation. This suggests that healthier labor markets may be 
#linked with stronger investment activity, which is typical of stable, growing economies. 
#The dashed line represents the trend that as unemployment rises, investment tends to fall.




#Analysis questions2:

#How did GDP growth change in each country before, during, and after the crisis years (2006–2010)?

#Filter dataset for the years around the crisis

#Variables: 
#GDP_growth: The percentage change in a country’s economy (Gross Domestic Product) 
#from one year to the next. Positive = growth; Negative = recession


crisis_period <-crisisdata %>%
  filter(Year>=2006 & Year<=2010)

view(crisis_period)

#Plot GDP Growth with lines and points, add a vertical line at 2008
ggplot(crisis_period) + 
  aes(x = Year, y = GDP_growth, color = Country) + 
  geom_line(size=1) +
  geom_point()+
  labs(title = "GDP Growth During the Crisis (2006–2010)", x = "Year", y ="GDP Growth (%)") + 
  geom_smooth(method = "lm", formula = y~x, se = FALSE, color="red")+
  theme_classic()+
  geom_vline(xintercept = 2008,linetype="dashed", color = "darkgreen")


#this section of code helps us understand and visually analyze
#How the financial crisis impacted countries differently.
#Who recovered faster and who remained in recession.

#This line graph shows how GDP growth changed between 2006 and 2010 during the 
#global financial crisis. Most countries experienced a sharp decline in 2008–2009, 
#which aligns with the global recession triggered by the U.S. housing market crash 
#and the collapse of major financial institutions. Countries like Ireland , Latvia 
#and Ukraine  suffered the most severe downturns, likely due to high pre-crisis
#growth fueled by credit booms and exposure to international markets. In contrast,
#countries like Egypt  and India  maintained relatively stable growth,
#possibly because they had less financial integration and stronger domestic demand. 
#The recovery trend after 2009 shows that while some countries quickly bounced back,
#others had a slower or weaker recovery.


#analysis question3:


#How did key labor market indicators respond to the 2008 global financial crisis between 2007 and 2009?
#compare labor market indicators by country in 2007, 2008, and 2009.

#Subquestions:
#How did Unemployment, Youth Unemployment, and Vulnerable Employment change during this period?
#Variables:
#Employment_Type: The type of labor issue being measured:
#Unemployment: % of people without a job but looking.
#Youth_unemployment: % of jobless people aged 15–24.
#Vulnerable Employment: % of workers in insecure jobs (informal).
#Value: The actual percentage for each of the employment types listed above,

#first of all i used pivot_longer to group data by employment type and then made another column with that name

crisis_long <- crisisdata %>%
  select(Country, CountryName, Year, Unemployment, Youth_unemployment, Vulnerable_emp) %>%
  pivot_longer(cols = c(Unemployment, Youth_unemployment, Vulnerable_emp),
               names_to = "Employment_Type",
               values_to = "Value")

crisis_employment_filtered <- crisis_long %>%
  filter(Year %in% c(2007,2008,2009))


#I made plot with geom_line so here change through time is more visible
#Line plot shows trends across 3 years per country per employment group
#Clear  increases in Unemployment lines.

ggplot(crisis_employment_filtered) +
  aes(x = Year, y = Value, color = Country) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = c(2007, 2008, 2009))+
  facet_wrap(~ Employment_Type, scale="free") +
  labs(title = "Labor Market Trends: 2007 to 2009",
       x = "Year",
       y = "Percentage (%)")+
  theme_minimal()


#This chart shows how labor market indicators changed from 2007 to 2009 during the global crisis.
#Unemployment and youth unemployment sharply increased in countries like Latvia , Ireland and Spain , 
#indicating a strong labor market shock. Youth were especially hit hard, with their unemployment 
#rates rising much faster than the general population, reflecting their vulnerability in times of 
#crisis. Vulnerable employment, however, remained mostly stable—especially high in countries
#like India  and South Africa suggesting that while formal jobs were lost, many workers
#fell back into informal or insecure work. This emphasizes how the crisis not only
#caused job loss but also worsened job quality in several economies.



##Analysis Question 4:

## How did capital formation (investment) behave during the 2008 global 
## financial crisis and its aftermath across countries

#Variables
#Capital_formation: The amount a country invests in business assets, construction, and infrastructure.

ggplot(crisisdata)+
  aes(x = Year, y = Capital_formation, color = Country) +
  geom_smooth(se = FALSE) +
  scale_x_continuous(breaks = c(2005, 2008, 2010, 2015)) +
  geom_vline(xintercept = 2008, linetype = "dashed", color = "black") +
  labs(
    title = "Investment Trends Around the 2008 Crisis",
    subtitle = "Capital Formation 2005–2016",
    x = "Year",
    y = "Capital Formation") +
  theme_bw()

## i chose geomsmooth over geomline because when i want to reveal general patterns
## or underlying trends rather than precise yearly values.

##India’s investment level didn’t fall sharply after the 2008 crisis because its 
##economy was more protected from global shocks than many others.India’s growth was 
##driven mostly by strong domestic demand Unlike countries that depended heavily
##on exports or global financial markets



#Analysis Question N5:

# Which countries recovered better after the 2008 global crisis and which did not?
#Which countries experienced the highest unemployment during the 2008 crisis?

#Variable:
#Unemployment: The percentage of the labor force without jobs.
#IncomeLevel: The World Bank’s classification of a country’s income level 
#(Low, Lower-Middle, Upper-Middle, High).

# Filter for the year 2008
unemp_2008 <- crisisdata %>%
  filter(Year == 2009)

# Arrange data from highest to lowest unemployment
unemp_2008_sorted <- unemp_2008 %>%
  arrange(desc(Unemployment))


# Bar chart with countries ordered by unemployment rate
ggplot(unemp_2008_sorted) +
  aes(x = reorder(CountryName, -Unemployment), y = Unemployment, fill = IncomeLevel) +
  geom_bar(stat = "identity") +
  labs(
    title = "Unemployment Rate During the 2008 Crisis",
    x = "Country",
    y = "Unemployment (%)"
  ) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90))
#this will turn the texts on x vertically, to make it more beautiful
# we could use coordflip as well. 

#This chart shows that in the 2008 crisis, upper-middle-income countries had very
#different unemployment rates — from very high in South Africa which wasover 22% to very 
#low in Thailand which was under 3%. In contrast, high-income and lower-middle-income countries 
#had similar unemployment levels, between 6% and 11%. This big difference in the 
#upper-middle group happened because their economies are very different inside the same group.
#Some had weak job markets or big problems even before the crisis, while others were more stable and flexible. 
#High-income countries had stronger systems to protect jobs, so their unemployment stayed more balanced. 




###dashboard

ui <- dashboardPage(
  dashboardHeader(title = "2008 Crisis Dashboard"),
  
  dashboardSidebar(
    conditionalPanel(
      condition = "['GDP Growth', 'Labor Market', 'Investment Trends', 'Unemployment Rate'].includes(input.tabs)",
      checkboxGroupInput(
        inputId = "selected_countries",
        label = "Select up to 4 Countries:",
        choices = unique(crisisdata$CountryName),
        selected = unique(crisisdata$CountryName)[1:3]
      ),
      textOutput("country_limit_msg")
    ),
    conditionalPanel(
      condition = "input.tabs === 'Investment Trends'",
      sliderInput("year_range", "Select Year Range:", min = 2005, max = 2016, value = c(2005, 2016), step = 1, sep = "")
    )
  ),
  
  dashboardBody(
    fluidPage(
      tabBox(
        id = "tabs",
        height = "850px",
        width = NULL,
        title = "Different Analysis",
        
        tabPanel("Investment Levels",
                 fluidRow(
                   box(
                     title = "Unemployment and Capital Formation (2005–2007)",
                     width = 12,
                     plotlyOutput("investmentLevelsPlot")
                   )
                 ),
                 fluidRow(
                   box(
                     width = 12,
                     status = "info",
                     solidHeader = TRUE,
                     p("Countries with higher unemployment tended to have lower capital formation before the crisis. South Africa had the highest unemployment and lowest investment. A negative relationship is visible.")
                   )
                 )
        ),
        
        tabPanel("GDP Growth",
                 fluidRow(
                   box(
                     title = "GDP Growth During the Crisis (2006–2010)",
                     width = 12,
                     plotlyOutput("gdpGrowthPlot")
                   )
                 )
        ),
        
        tabPanel("Labor Market",
                 fluidRow(
                   infoBox("Unemployment", "Rose broadly in most countries", icon = icon("users"), width = 4, color = "orange"),
                   infoBox("Vulnerable Employment", "Remained high in IND, THA", icon = icon("briefcase"), width = 4, color = "blue"),
                   infoBox("Youth Unemployment", "Sharp rise in ESP, IRL, LVA, USA", icon = icon("user-graduate"), width = 4, color = "red")
                 ),
                 fluidRow(
                   box(
                     title = "Labor Market Trends: 2007 to 2009",
                     width = 12,
                     plotlyOutput("employmentPlot")
                   )
                 )
        ),
        
        tabPanel("Investment Trends",
                 fluidRow(
                   box(
                     title = "Investment Trends Around the 2008 Crisis",
                     width = 12,
                     plotlyOutput("investmentPlot")
                   )
                 ),
                 fluidRow(
                   box(
                     width = 12,
                     status = "info",
                     solidHeader = TRUE,
                     p("India’s capital formation stayed strong after 2008, possibly due to internal demand. Other countries show dips during crisis years.")
                   )
                 )
        ),
        
        tabPanel("Unemployment Rate",
                 fluidRow(
                   box(
                     title = "Unemployment Rate During the 2008 Crisis",
                     width = 12,
                     plotlyOutput("unemploymentPlot")
                   )
                 )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  valid_country_selection <- reactive({
    tab <- input$tabs
    count <- length(input$selected_countries)
    if (tab == "Investment Levels") TRUE else count >= 2 && count <= 4
  })
  
  output$country_limit_msg <- renderText({
    if (!valid_country_selection()) {
      "⚠️ Please select between 2 and 4 countries for this tab."
    } else {
      ""
    }
  })
  
  output$investmentLevelsPlot <- renderPlotly({
    before_crisis <- crisisdata %>%
      filter(Year %in% c(2005, 2006, 2007)) %>%
      filter(!CountryName %in% c("Thailand", "India", "Argentina"))
    
    ggplotly(
      ggplot(before_crisis) +
        aes(x = Unemployment, y = Capital_formation, color = Country) +
        geom_point(size = 4, alpha = 0.8) +
        geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "black") +
        labs(x = "Unemployment Rate (%)", y = "Gross Capital Formation (% of GDP)") +
        theme_minimal()
    )
  })
  
  output$gdpGrowthPlot <- renderPlotly({
    req(valid_country_selection())
    data <- crisisdata %>% filter(Year %in% 2006:2010, CountryName %in% input$selected_countries)
    
    ggplotly(
      ggplot(data) +
        aes(x = Year, y = GDP_growth, color = CountryName) +
        geom_line(size = 1) +
        geom_point() +
        geom_vline(xintercept = 2008, linetype = "dashed", color = "red") +
        theme_classic()
    )
  })
  
  output$employmentPlot <- renderPlotly({
    req(valid_country_selection())
    filtered <- crisis_employment_filtered %>% filter(CountryName %in% input$selected_countries)
    
    ggplotly(
      ggplot(filtered) +
        aes(x = Year, y = Value, color = CountryName) +
        geom_line(size = 1.2) +
        facet_wrap(~Employment_Type, scales = "free") +
        theme_minimal()
    )
  })
  
  output$investmentPlot <- renderPlotly({
    req(valid_country_selection())
    range_data <- crisisdata %>%
      filter(Year >= input$year_range[1], Year <= input$year_range[2],
             CountryName %in% input$selected_countries)
    
    ggplotly(
      ggplot(range_data) +
        aes(x = Year, y = Capital_formation, color = CountryName) +
        geom_smooth(se = FALSE) +
        geom_vline(xintercept = 2008, linetype = "dashed", color = "black") +
        scale_x_continuous(breaks = seq(input$year_range[1], input$year_range[2], by = 1)) +
        labs(x = "Year", y = "Capital Formation") +
        theme_bw()
    )
  })
  
  output$unemploymentPlot <- renderPlotly({
    req(valid_country_selection())
    sorted <- crisisdata %>% filter(Year == 2009) %>% arrange(desc(Unemployment))
    
    ggplotly(
      ggplot(sorted) +
        aes(x = reorder(CountryName, -Unemployment), y = Unemployment, fill = IncomeLevel) +
        geom_bar(stat = "identity") +
        labs(x = "Country", y = "Unemployment (%)") +
        theme(axis.text.x = element_text(angle = 90)) +
        theme_bw()
    )
  })
}

shinyApp(ui = ui, server = server)

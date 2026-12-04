library(shiny)
library(dplyr)
library(readr)
library(leaflet)
library(stringr)
library(USpopcenters)
library(ggplot2)

counter_file <- "visit_count.rds"
if (!file.exists(counter_file)) {
  saveRDS(0, counter_file)       
}                                 

race_colors <- c(
  "Black" = "#880E4F",
  "AIAN" = "#AD1457",
  "White" = "#D81B60",
  "Asian" = "#EC407A",
  "Latino" = "#F48FB1",
  "Total" = "#F8BBD0")

race_order <- c("Black", "AIAN", "White", "Asian", "Latino", "Total")

breast_cancer <- read_csv(
  "IHME_USA_BREAST_CANCER_COUNTY_RACE_ETHN_2000_2019_MX_2019_BOTH_Y2026M03D25.csv",
  show_col_types = FALSE
)

breast_cancer <- breast_cancer %>%
  filter(
    metric_name == "Rate",
    age_name == "Age-standardized",
    year == 2019
  )

county_data <- breast_cancer %>%
  filter(str_detect(location_name, "\\(.*\\)$")) %>%
  mutate(
    state = str_extract(location_name, "(?<=\\().*(?=\\))"),
    county = str_remove(location_name, " \\(.*\\)$")
  )

state_choices <- sort(unique(county_data$state))
county_choices <- sort(unique(county_data$county))
race_choices <- sort(unique(county_data$race_name))


analysis_data <- county_data


# COUNTY MAP COORDINATES

data("county2020", package = "USpopcenters")

clean_regex <- paste0(
  "(?i)\\s+(county|parish|borough|census area|municipality|city)$"
)

county_coordinates <- county2020 %>%
  transmute(
    join_key = paste(
      str_to_lower(str_remove(COUNAME, clean_regex)),
      str_to_lower(STNAME),
      sep = "-"
    ),
    latitude = LATITUDE,
    longitude = LONGITUDE
  )

geocoded_data <- county_data %>%
  distinct(location_name, county, state) %>%
  mutate(
    co_clean = str_to_lower(str_remove(county, clean_regex)),
    st_clean = str_to_lower(state),
    join_key = paste(co_clean, st_clean, sep = "-")
  ) %>%
  left_join(county_coordinates, by = "join_key") %>%
  filter(!is.na(latitude), !is.na(longitude))


# USER INTERFACE

ui <- navbarPage(
  
  title = "Breast Cancer Mortality Explorer",
  id = "tabs",
  
  header = tags$head(
    tags$style(HTML("

      body {
        background-color: #fff8fb;
        font-family: Arial, sans-serif;
        color: #4a0e2e;
      }

      h1, h2, h3, h4 {
        color: #ad1457;
        text-align: center; font-weight: 510;
      }

      h1 {
        font-size: 32px;
        line-height: 1.25;
        margin: 12px auto 22px auto;
        max-width: 1050px;
      }

      p {
        font-size: 16px;
        line-height: 1.75;
        color: #704257;
        text-align: left;
      }

      .navbar {
        background-color: #c2185b;
        border: none;
        border-radius: 0;
        margin-bottom: 22px;
      }

      .navbar-default .navbar-brand {
        font-weight: bold;
        letter-spacing: 0.2px;
      }

      .navbar-default .navbar-nav > li > a:hover,
      .navbar-default .navbar-brand:hover {
        color: #ffe6ee;
        background-color: #880e4f;
      }

      .navbar-default .navbar-brand,
      .navbar-default .navbar-nav > li > a {
        color: white;
      }

      .navbar-default .navbar-nav > .active > a {
        background-color: #880e4f;
        color: white;
      }

      .section-card {
        background: transparent;
        border: none;
        border-bottom: 1px solid #f0c9d9;
        border-radius: 0;
        padding: 30px 10px;
        margin: 10px 0 22px 0;
        box-shadow: none;
      }

      .section-card:last-child {
        border-bottom: none;
      }

    
      .stat-card {
        background-color: #ffffff;
        border: 1px solid #f5d8e4;
        border-top: 4px solid #d81b60;
        border-radius: 10px;
        padding: 18px 16px;
        margin: 8px 0;
        min-height: 132px;
        text-align: center;
        box-shadow: 0 3px 12px rgba(136, 14, 79, 0.045);
      }

      .stat-card h2 {
        font-size: 30px;
        font-weight: bold;
      }

      .stat-card h3 {
        margin-top: 4px;
        margin-bottom: 8px;
        font-size: 23px;
        font-weight: 700;
      }

      .info-card {
        background-color: #fff0f5;
        border: none;
        border-radius: 10px;
        padding: 22px;
        margin: 8px 0;
        min-height: 160px;
      }

      .filter-panel {
        background-color: #ffffff;
        border: 1px solid #f2d3df;
        border-radius: 12px;
        padding: 18px 22px 6px 22px;
        margin: 22px 0 28px 0;
        box-shadow: 0 3px 12px rgba(136, 14, 79, 0.04);
      }

      .filter-panel label {
        color: #880e4f;
        font-weight: 600;
      }

      .intro-text {
        max-width: 950px;
        margin: 15px auto 28px auto;
        text-align: center;
      }

      .intro-text p,
      p.intro-text {
        text-align: center;
      }

      .stat-card p,
      .info-card p {
        text-align: center;
      }

      .takeaway p {
        text-align: left;
      }

      .map-container {
        width: 100%;
        margin: 15px auto;
        border-radius: 12px;
        overflow: hidden;
      }

      .takeaway {
        background-color: #fff0f5;
        border-left: 4px solid #c2185b;
        padding: 16px 20px;
        margin: 18px 0;
        border-radius: 0 8px 8px 0;
      }

      .graph-description {
        background: transparent;
        border-left: 3px solid #e8a2bd;
        padding: 4px 0 4px 16px;
        margin: 18px 4px 4px 4px;
        border-radius: 0;
        font-size: 14px;
        line-height: 1.7;
        text-align: left;
      }

      .graph-description p {
        color: #704257;
        text-align: left;
        margin: 0;
      }

      .section-card h3 {
        text-align: left;
        font-size: 23px;
        font-weight: 650;
        margin: 0 0 16px 0;
      }

      .section-card > p {
        text-align: left;
        max-width: 1100px;
        margin-left: 0;
        margin-right: auto;
      }

      .section-card {
        max-width: 1320px;
        margin-left: auto;
        margin-right: auto;
      }

      .section-card .shiny-plot-output,
      .section-card .shiny-html-output,
      .section-card .shiny-table-output {
        width: 100%;
      }

      .section-card .graph-description {
        max-width: 1100px;
        margin-left: auto;
        margin-right: auto;
      }

      .btn-primary {
        background-color: #c2185b;
        border-color: #c2185b;
      }

      .btn-primary:hover {
        background-color: #880e4f;
        border-color: #880e4f;
      }

      .container-fluid {
        padding-left: 22px;
        padding-right: 22px;
        max-width: 1500px;
      }

      .section-card h3 {
        margin-top: 4px;
        margin-bottom: 18px;
      }

      .info-card img {
        display: block;
        max-width: 100%;
        height: auto;
        margin: 0 auto;
        border-radius: 10px;
      }

      @media (max-width: 768px) {
        h1 { font-size: 26px; }
        .container-fluid {
          padding-left: 12px;
          padding-right: 12px;
        }
        .section-card { padding: 16px; }
      }

      .row {
        margin-left: -8px;
        margin-right: -8px;
      }

      .row > [class*='col-'] {
        padding-left: 8px;
        padding-right: 8px;
      }

      .shiny-input-container {
        width: 100%;
      }

      .website-tab-link {
        color: #c2185b;
        font-weight: 600;
        text-decoration: underline;
        text-underline-offset: 4px;
      }

      .website-tab-link:hover {
        color: #880e4f;
        text-decoration: none;
      }

    "))
  ),
  
  
  # HOME
  
  tabPanel(
    "Home",
    
    div(
      class = "intro-text",
      br(),
      
      h1("Exploring Breast Cancer Mortality Across U.S. Counties and Racial and Ethnic Groups")
    ),
    
    
    fluidRow(
      
      column(
        4,
        div(
          class = "stat-card",
          h3("2019"),
          p("Year of breast cancer mortality data we explore.")
        )
      ),
      
      column(
        4,
        div(
          class = "stat-card",
          h3("United States"),
          p("County-level data from counties across the United States.")
        )
      ),
      
      column(
        4,
        div(
          class = "stat-card",
          h3("IHME"),
          p("Data collected and provided by the Institute for Health Metrics and Evaluation.")
        )
      )
    ),
    
    
    div(
      class = "section-card",
      
      h3("County Locations in the 2019 Breast Cancer Mortality Dataset"),
      
      p(
        "Explore the geographic locations of counties included in our dataset. Select a marker to see its county name."
      ),
      
      div(
        class = "map-container",
        leafletOutput("homepageMap", height = "480px")
      )
    ),
    
    div(
      class = "section-card",
      
      h3("About This Project"),
      
      p(
        "Breast cancer affects people across the United States, but mortality patterns are not the same in every population or community. This project explores 2019 county-level breast cancer mortality estimates across racial and ethnic groups: Black, American Indian and Alaska Native (AIAN), White, Asian, Latino, and the overall Total category. The estimates come from the Institute for Health Metrics and Evaluation (IHME). By comparing groups and locations, we aim to better understand patterns in breast cancer outcomes and the importance of health equity."
      )
    ),
    
    
    div(
      class = "section-card",
      
      h3("Explore the Website"),
      
      fluidRow(
        
        column(
          4,
          div(
            class = "info-card",
            h4(actionLink("go_explore_data", "Explore Data", class = "website-tab-link")),
            p(
              "Use interactive filters to compare mortality estimates by state, county, and racial or ethnic group."
            )
          )
        ),
        
        column(
          4,
          div(
            class = "info-card",
            h4(actionLink("go_data_analysis", "Data Analysis", class = "website-tab-link")),
            p(
              "View additional graphs comparing mortality distributions and counties with the highest estimates."
            )
          )
        ),
        
        column(
          4,
          div(
            class = "info-card",
            h4(actionLink("go_summary", "Summary", class = "website-tab-link")),
            p(
              "Learn about breast cancer, risk factors, health disparities, and what we learned from our project."
            )
          )
        )
      )
    ),
    
    
    div(
      class = "section-card",
      
      h3("Why This Data Matters"),
      
      p(
        "Mortality data can help reveal differences in health outcomes across populations and communities. These differences may be related to healthcare access, screening, early diagnosis, treatment availability, education and many other social and economic factors."
      )
    ),
    
    
    div(                                   
      class = "stat-card",               
      h3(textOutput("visitor_count")),    
      p("Total visits to our site!")                                                                                
    ),
    
    div(
      class = "section-card",
      
      h3("The Project Creators"),
      
      p(
        "The creators of this project are Addi Johnson and Zariyah Williams. You can learn more about us under the About Us tab!"
      )
    )
  ),
  
  
  
  # EXPLORE DATA
  
  tabPanel(
    "Explore Data",
    
    h2("Explore Breast Cancer Mortality"),
    
    p(
      class = "intro-text",
      "Use the filters below to compare estimated breast cancer mortality across states, counties, and racial and ethnic groups. The graphs and tables on this page update when you change your selections."
    ),
    
    div(
      class = "filter-panel",
      fluidRow(
        
        column(
          4,
          selectInput(
            "state_filter",
            "Select State:",
            choices = c("All States", state_choices)
          )
        ),
        
        column(
          4,
          selectInput(
            "county_filter",
            "Select County:",
            choices = c("All Counties", county_choices)
          )
        ),
        
        column(
          4,
          selectInput(
            "race_filter",
            "Select Racial/Ethnic Groups:",
            choices = race_choices,
            selected = race_choices,
            multiple = TRUE
          )
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Mortality Rate Comparison"),
      
      plotOutput("mortalityPlot", height = "480px"),
      
      div(
        class = "graph-description",
        p(
          "Graph Description: This graph compares the average estimated breast cancer mortality rates across the selected racial and ethnic groups. It allows us to identify differences between groups and explore patterns in mortality. This figure compares the average breast cancer mortality rates across the selected racial and ethnic groups. Users can filter the data by state, county, or race, which changes the chart. When comparing all states, counties, and racial and ethnic groups, the Asian and Latino groups have the lowest mortality rates, below 0.00010, while the Black group has the highest, above 0.00020. This is more than double the rates of the Asian and Latino groups, showing a large difference between the highest and lowest mortality rates. AIAN and White groups fall in the middle, with rates similar to the overall Total average."
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Top 10 Highest-Rate Counties"),
      
      plotOutput("lollipopPlot", height = "480px"),
      
      div(
        class = "graph-description",
        p(
          "Graph Description: This graph displays the ten counties with the highest average estimated breast cancer mortality rates based on the selected filters. It helps identify geographic differences in mortality estimates."
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Racial Disparity Gap"),
      
      plotOutput("dumbbellPlot", height = "520px"),
      
      div(
        class = "graph-description",
        p(
          "Graph Description: This graph compares the lowest and highest average mortality estimates among the selected racial and ethnic groups within each location. Larger gaps indicate greater differences between the groups."
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Mortality Estimates by Race and Ethnicity"),
      
      tableOutput("mortalityTable"),
      div(
        class = "graph-description",
        p(
          "Graph Description: This table compares breast cancer mortality rates per 100,000 between the Black, AIAN, White, Asian, and Latino groups, along with an overall Total row. The table is ordered from highest to lowest average mortality rate. The Black group has the highest mortality rate, with an average of 18.53, followed by the AIAN group, with an average of 14.67. The difference between the highest and lowest mortality rates is 10.29, which is a large gap and greater than the difference shown in the state comparison table. The Latino group has the lowest average mortality rate, at 8.24." 
          
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Mortality Estimates by State"),
      
      tableOutput("stateTable"),
      div(
        class = "graph-description",
        p(
          "Graph Description: This figure compares the average breast cancer mortality rates for each state. You can also use the filters to show selected states. When all states are included, the average mortality rates per 100,000 are displayed from highest to lowest. Mississippi has the highest mortality rate, at 16.98, followed by Louisiana, at 16.17. Alaska has the lowest mortality rate, at 9.96. Other than Alaska, all states have mortality rates above 10.7, creating a noticeable gap between Alaska and the next-lowest rates. For many states, the difference between neighboring rates is between 0.1 and 0.2. A few exceptions include the 0.29 difference between Iowa and California and the 0.00 difference between Washington and New York." 
        )
      )
    )
  ),

  # DATA ANALYSIS
  
  tabPanel(
    "Data Analysis",
    
    h2("Data Analysis"),
    
    p(
      class = "intro-text",
      "These graphs provide additional ways to examine the 2019 breast cancer mortality estimates. They use the full county-level dataset and remain unchanged when the filters on the Explore Data page are adjusted."
    ),
    
    div(
      class = "section-card",
      
      h3("Distribution of Mortality Estimates by Race and Ethnicity"),
      
      p(
        "This boxplot compares mortality estimates across racial and ethnic groups. It shows the median, the middle 50% of estimates, and how much estimates vary across counties."
      ),
      
      plotOutput("raceBoxplot", height = "520px"),
      uiOutput("raceDescriptionWithAnova")
    ),
    
    div(
      class = "section-card",
      
      h3("10 Counties with the Highest Average Mortality Estimates"),
      
      p(
        "This dot plot ranks the ten counties with the highest average estimates across the racial and ethnic groups in the dataset."
      ),
      
      plotOutput("topCountyDotplot", height = "520px"),
      
      div(
        class = "graph-description",
        p(
          "Graph Description: This dot plot ranks the ten counties with the highest average estimated breast cancer mortality rates across the racial and ethnic groups in our dataset. It allows us to identify counties with higher estimates and compare geographic patterns."
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Understanding the Analysis"),
      
      p(
        "Comparing groups and locations helps identify patterns in breast cancer mortality. These comparisons are descriptive and do not establish why differences exist."
      ),
      
      p(
        "The averages shown are calculated from the available group estimates. They should not be interpreted as population-weighted rates or as evidence that any one factor caused the observed differences."
      )
    )
  ),
  
  # SUMMARY

  
  tabPanel(
    "Summary",
    
    h2("Breast Cancer in the United States"),
    
    p(
      class = "intro-text",
      "Breast cancer is one of the most common cancers affecting women in the United States. Learning about its risk factors, prevention, and differences in mortality helps explain why research and access to healthcare are important."
    ),
    
    div(
      class = "section-card",
      
      h3("Breast Cancer Statistics"),
      
      p(
        "Breast cancer is a major public health concern in the United States. It can affect people of different ages and backgrounds, although it is much more common in women than in men. The American Cancer Society reports that approximately 1 in 8 women in the United States will develop invasive breast cancer during their lifetime. Breast cancer outcomes also differ across racial and ethnic groups. Black women have the highest breast cancer death rates among racial and ethnic groups in the United States, despite having slightly lower incidence rates than White women."
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Differences Across Racial and Ethnic Groups"),
      
      p(
        "Breast cancer does not affect all racial and ethnic groups equally. Differences can be seen in both the number of new diagnoses and the number of deaths."
      ),
      p(
        "Black women are more likely to die from breast cancer than White women. Differences in mortality may be influenced by the stage at which cancer is diagnosed, access to healthcare, treatment availability, and broader social and economic conditions."
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Breast Cancer Risk Factors"),
      
      
      
      p("Age: The risk of breast cancer generally increases as people get older. Although breast cancer is more common in middle-aged and older women, younger people can also develop it."
      ),
      
      
      
      p("Family History and Genetics: Having close relatives with breast cancer can increase a person's risk. Inherited changes in genes such as BRCA1 and BRCA2 are also associated with a higher risk of breast cancer."
      ),
      
      
      
      p("Personal and Lifestyle Factors: Certain reproductive and hormonal factors, alcohol consumption, physical activity, and personal medical history can influence breast cancer risk."
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Early Detection and Screening"),
      
      p(
        "Screening mammograms can help detect breast cancer before symptoms develop. Finding cancer earlier may provide more treatment options and improve outcomes."
      ),
      
      p(
        "Screening recommendations depend on age, medical history, and individual risk. People should discuss their screening needs with a healthcare professional."
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Why Geographic Differences Matter"),
      
      p(
        "Breast cancer mortality estimates can vary between counties and states. Looking at geographic patterns can help identify communities that may benefit from additional research and healthcare resources."
      ),
      
      p(
        "Differences between locations may reflect factors such as healthcare access, screening availability, socioeconomic conditions, and differences in population characteristics."
      )
    ),
    
    # WHAT DID WE LEARN SECTION
    
    div(
      class = "section-card",
      
      h2("What Did We Learn?"),
      
      div(
        class = "takeaway",
        
        h4("1. Mortality differs across racial and ethnic groups"),
        
        p(
          "Breast cancer mortality is not equal across populations. Comparing racial and ethnic groups helps highlight differences in health outcomes."
        )
      ),
      
      div(
        class = "takeaway",
        
        h4("2. Location is important"),
        
        p(
          "Mortality estimates vary across counties. Geographic comparisons help us see that breast cancer outcomes are not identical throughout the country."
        )
      ),
      
      div(
        class = "takeaway",
        
        h4("3. Incidence and mortality are different"),
        
        p(
          "The number of people diagnosed with breast cancer is not the same as the number of people who die from it. Looking at mortality separately helps reveal differences in outcomes."
        )
      ),
      
      div(
        class = "takeaway",
        
        h4("4. Healthcare access matters"),
        
        p(
          "Screening, early diagnosis, treatment availability, and access to quality healthcare are important parts of understanding breast cancer outcomes."
        )
      ),
      
      div(
        class = "takeaway",
        
        h4("5. Data helps us identify patterns"),
        
        p(
          "Comparing estimates across populations and locations helps researchers identify differences and ask further questions about health disparities."
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Important Note"),
      
      p(
        "The information on this page is intended for educational purposes. It is not a substitute for professional medical advice, screening recommendations, or diagnosis."
      )
    )
  ),
  
  
  # KNOWLEDGE CHECK
  
  
  tabPanel(
    "Knowledge Check",
    
    h2("Breast Cancer Knowledge Check"),
    
    p(
      class = "intro-text",
      "Test your knowledge about breast cancer, risk factors, screening, and health disparities. Answer all five questions to see your score."
    ),
    
    div(
      class = "section-card",
      
      h3("Question 1"),
      
      p("Which factor is associated with an increased risk of breast cancer?"),
      
      radioButtons(
        "q1",
        NULL,
        choices = c(
          "Having blue eyes" = "b",
          "Being left-handed" = "c",
          "Getting older" = "a",
          "Having a certain blood type" = "d"
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Question 2"),
      
      p("Which genes are commonly associated with inherited breast cancer risk?"),
      
      radioButtons(
        "q2",
        NULL,
        choices = c(
          "BRCA1 and BRCA2" = "a",
          "INS and GCG" = "b",
          "ACTB and GAPDH" = "c",
          "COL1A1 and COL1A2" = "d"
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Question 3"),
      
      p("What is the purpose of a screening mammogram?"),
      
      radioButtons(
        "q3",
        NULL,
        choices = c(
          "To determine someone's blood type" = "b",
          "To treat breast cancer" = "c",
          "To measure blood pressure" = "d",
          "To help detect breast cancer before symptoms appear" = "a"
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Question 4"),
      
      p("Which racial group has the highest breast cancer mortality rate among women in the United States?"),
      
      radioButtons(
        "q4",
        NULL,
        choices = c(
          "White women" = "b",
          "Black women" = "a",
          "Asian women" = "c",
          "Hispanic women" = "d"
        )
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Question 5"),
      
      p("Does having a breast cancer risk factor mean someone will definitely develop breast cancer?"),
      
      radioButtons(
        "q5",
        NULL,
        choices = c(
          "Yes, it always leads to breast cancer" = "a",
          "No, risk factors increase likelihood but do not guarantee disease" = "b",
          "Yes, if the person is over 50" = "c",
          "No, because risk factors do not matter" = "d"
        )
      )
    ),
    
    div(
      class = "section-card",
      
      actionButton(
        "check_quiz",
        "Submit Answers",
        class = "btn-primary"
      ),
      
      br(),
      br(),
      
      uiOutput("quizResult")
    )
  ),
  
  
  # ABOUT US
  
  tabPanel(
    "About Us",
    
    h2("About Us"),
    
    p(
      class = "intro-text",
      "Meet the students behind this project."
    ),
    
    fluidRow(
      
      column(
        6,
        
        div(
          class = "info-card",
          
          h3("Zariyah Williams"),
          
          style = "text-align: center;",
          tags$img(
            src = "ZariyahW.jpg", 
            width = "300px"
          ),
          
          br(),
          br(),
          
          p(
            "My name is Zariyah Williams, and I am a first-year student at Washington and Lee University, pursuing majors in Biology and Business with a focus on pre-veterinary studies. I am a Gates Scholar, Good Nabor, and Army ROTC cadet, and I am involved in SABU, NAACP, and HEART. Outside of academics, I enjoy learning about animal medicine and welfare, volunteering, and working out. For this project, I partnered with Addi to research breast cancer and develop our app. I focused on the app’s functionality and content, including the R code. This project is especially meaningful to me because, like many others, my family has been affected by breast cancer. I hope our work helps raise awareness and supports a better understanding of this disease. "
          )
        )
      ),
      
      column(
        6,
        
        div(
          class = "info-card",
          
          h3("Addi Johnson"),
          
          style = "text-align: center;",
          tags$img(
            src = "AddiJ.JPEG", 
            width = "300px"
          ),
          
          br(),
          br(),
          
          p(
            "My name is Addi Johnson and I am a current junior studying Neuroscience and Spanish on the pre-PA track. At Washington and Lee, I am on the volleyball team, a Career Fellow, and the Vice President of Knots for Tots. my interests outside of the academic setting include volleyball, needlepointing, and traveling. For this project, I worked on multiple of the tables under the 'Explore Data' tab, the descriptions about those graphs and others, and splitting the work to create the home page. Along with this, I helped with the debugging process on multiple of the pages of the app and I helped to fine tune all of the writing within the app by adding details and checking grammar. I helped with the research in the initial research stages, and I helped to create the about us page. Finally, I created the our project tab and helped with the statistical analysis testing, the ANOVA, that was done on our data. Overall, throughout this project I learned so much about the Shiny app and the creation process. I feel like I also got expontentially better at the debugging process and started being able to debug faster and faster as the project went on. I also learned so much about Breast Cancer and what affects its mortality rates, and this is information that I will carry with me as I, as a women, continue to be on the lookout for this disease within myself and my family and friends."
          )
        )
      )
    )
  ),
  
  # REFERENCES
 
  
  tabPanel(
    "References",
    
    h2("References"),
    
    div(
      class = "section-card",
      
      h3("Data Source"),
      
      p(
        "Institute for Health Metrics and Evaluation (IHME). United States county-level breast cancer mortality data, 2019."
      ),
      
      tags$a(
        href = "https://www.healthdata.org/",
        "Institute for Health Metrics and Evaluation",
        target = "_blank"
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Breast Cancer Statistics"),
      
      p(
        "American Cancer Society. Key Statistics for Breast Cancer."
      ),
      
      tags$a(
        href = "https://www.cancer.org/cancer/types/breast-cancer/key-statistics.html",
        "American Cancer Society - Breast Cancer Statistics",
        target = "_blank"
      ),
      
      br(),
      br(),
      
      p(
        "American Cancer Society. Cancer Facts and Statistics for African American and Black People."
      ),
      
      tags$a(
        href = "https://www.cancer.org/research/cancer-facts-statistics/cancer-facts-figures-for-african-americans.html",
        "American Cancer Society - Black Cancer Statistics",
        target = "_blank"
      )
    ),
    
    div(
      class = "section-card",
      
      h3("Risk Factors and Screening"),
      
      tags$a(
        href = "https://www.cdc.gov/breast-cancer/risk-factors/",
        "CDC - Breast Cancer Risk Factors",
        target = "_blank"
      ),
      
      br(),
      br(),
      
      tags$a(
        href = "https://www.cdc.gov/breast-cancer/",
        "CDC - Breast Cancer Information",
        target = "_blank"
      )
    )
  )
)

# 4. SERVER

server <- function(input, output, session) {
  
# homepage links
  observeEvent(input$go_explore_data, {
    updateNavbarPage(session, "tabs", selected = "Explore Data")
  })
  
  observeEvent(input$go_data_analysis, {
    updateNavbarPage(session, "tabs", selected = "Data Analysis")
  })
  
  observeEvent(input$go_summary, {
    updateNavbarPage(session, "tabs", selected = "Summary")
  })
  
  # CLICK TRAKER
 
  isolate({
    current_count <- readRDS(counter_file)
    new_count <- current_count + 1
    saveRDS(new_count, counter_file)
  })
  
  output$visitor_count <- renderText({
    format(new_count, big.mark = ",")
  })
  
  # HOMEPAGE MAP
  
  output$homepageMap <- renderLeaflet({
    
    leaflet(geocoded_data) %>%
      addTiles() %>%
      setView(
        lng = -98.5795,
        lat = 39.8283,
        zoom = 4
      ) %>%
      addCircleMarkers(
        lng = ~longitude,
        lat = ~latitude,
        radius = 5,
        color = "#FF1493",
        fillColor = "#FF69B4",
        fillOpacity = 0.7,
        popup = ~paste0(
          "<b>County:</b> ",
          location_name
        ),
        clusterOptions = markerClusterOptions()
      )
  })
 
  # STATE AND COUNTY FILTERS
  
  observeEvent(input$state_filter, {
    
    if (input$state_filter == "All States") {
      
      choices <- county_choices
      
    } else {
      
      choices <- county_data %>%
        filter(state == input$state_filter) %>%
        pull(county) %>%
        unique() %>%
        sort()
    }
    
    updateSelectInput(
      session,
      "county_filter",
      choices = c("All Counties", choices),
      selected = "All Counties"
    )
  })
  
  
  # FILTERED DATA
  
  
  filtered_data <- reactive({
    
    data <- county_data
    
    if (input$state_filter != "All States") {
      
      data <- data %>%
        filter(state == input$state_filter)
    }
    
    if (input$county_filter != "All Counties") {
      
      data <- data %>%
        filter(county == input$county_filter)
    }
    
    if (
      is.null(input$race_filter) ||
      length(input$race_filter) == 0
    ) {
      
      data <- data %>%
        filter(FALSE)
      
    } else {
      
      data <- data %>%
        filter(race_name %in% input$race_filter)
    }
    
    data
  })
  
  
  # GRAPH 1: INTERACTIVE MORTALITY RATE BY RACE
  
  output$mortalityPlot <- renderPlot({
    
    data <- filtered_data()
    
    validate(
      need(
        nrow(data) > 0,
        "No data available. Try changing your filters."
      )
    )
    
    plot_data <- data %>%
      group_by(race_name) %>%
      summarise(
        rate = mean(val, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(race_name = factor(race_name, levels = race_order))
    
    ggplot(
      plot_data,
      aes(
        x = race_name,
        y = rate
      )
    ) +
      
      geom_col(
        aes(fill = race_name),
        width = 0.7
      ) +
      scale_fill_manual(values = race_colors) +
      
      labs(
        x = "Race/Ethnicity",
        y = "Mean Estimated Mortality Rate (dataset units)"
      ) +
      
      theme_minimal(base_size = 15) +
      
      theme(
        axis.text.x = element_text(
          angle = 30,
          hjust = 1,
          size = 15
        ),
        axis.text.y = element_text(size = 15),
        axis.title = element_text(size = 15),
        panel.grid.minor = element_blank()
      )
  })
  
  
  # GRAPH 2: INTERACTIVE TOP 10 COUNTIES
  
  
  output$lollipopPlot <- renderPlot({
    
    df <- filtered_data() %>%
      group_by(location_name) %>%
      summarise(
        avg_rate = mean(val, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      filter(is.finite(avg_rate)) %>%
      arrange(desc(avg_rate)) %>%
      slice_head(n = 10)
    
    validate(
      need(
        nrow(df) > 0,
        "No data available for the selected filters."
      )
    )
    
    ggplot(
      df,
      aes(
        x = avg_rate,
        y = reorder(location_name, avg_rate)
      )
    ) +
      
      geom_segment(
        aes(
          x = 0,
          xend = avg_rate,
          yend = location_name
        ),
        color = "#f48fb1",
        linewidth = 1.3
      ) +
      
      geom_point(
        color = "#ad1457",
        size = 4.5
      ) +
      
      geom_text(
        aes(label = round(avg_rate, 5)),
        hjust = -0.35,
        color = "#880e4f",
        fontface = "bold",
        size = 4
      ) +
      
      scale_x_continuous(
        expand = expansion(mult = c(0, 0.2))
      ) +
      
      labs(
        x = "Mean Estimated Mortality Rate (dataset units)",
        y = NULL
      ) +
      
      theme_minimal(base_size = 15) +
      
      theme(
        panel.grid.major.y = element_blank(),
        axis.text = element_text(size = 15),
        axis.title = element_text(size = 15)
      )
  })
  
  
  # GRAPH 3: INTERACTIVE RACIAL DISPARITY GAP
  
  
  output$dumbbellPlot <- renderPlot({
    
    group_col <- if (
      input$state_filter == "All States"
    ) {
      "state"
    } else {
      "county"
    }
    
    df <- filtered_data() %>%
      group_by(
        location = .data[[group_col]],
        race_name
      ) %>%
      summarise(
        rate = mean(val, na.rm = TRUE),
        .groups = "drop"
      )
    
    gap_summary <- df %>%
      group_by(location) %>%
      filter(n_distinct(race_name) >= 2) %>%
      summarise(
        min_rate = min(rate, na.rm = TRUE),
        max_rate = max(rate, na.rm = TRUE),
        gap = max_rate - min_rate,
        .groups = "drop"
      ) %>%
      arrange(desc(gap)) %>%
      slice_head(n = 12)
    
    validate(
      need(
        nrow(gap_summary) > 0,
        "Select at least two racial or ethnic groups to view disparity gaps."
      )
    )
    
    plot_df <- df %>%
      inner_join(gap_summary, by = "location") %>%
      mutate(race_name = factor(race_name, levels = race_order))
    
    ggplot(
      plot_df,
      aes(
        x = rate,
        y = reorder(location, gap)
      )
    ) +
      
      geom_segment(
        data = gap_summary,
        aes(
          x = min_rate,
          xend = max_rate,
          y = location,
          yend = location
        ),
        color = "#f8bbd0",
        linewidth = 2
      ) +
      
      geom_point(
        aes(color = race_name),
        size = 4
      ) +
      
      scale_color_manual(values = race_colors, drop = FALSE) +
      
      labs(
        x = "Mean Estimated Mortality Rate (dataset units)",
        y = NULL,
        color = "Racial/Ethnic Group"
      ) +
      
      theme_minimal(base_size = 15) +
      
      theme(
        panel.grid.major.y = element_blank(),
        legend.position = "bottom",
        axis.text = element_text(size = 15),
        axis.title = element_text(size = 15),
        legend.text = element_text(size = 13)
      )
  })
  
  
  # TABLE 1: MORTALITY BY RACE
  
  
  output$mortalityTable <- renderTable({
    
    data <- filtered_data()
    
    validate(
      need(
        nrow(data) > 0,
        "No data available for the selected groups."
      )
    )
    
    data %>%
      group_by(
        `Race/Ethnicity` = race_name
      ) %>%
      summarise(
        `Mean Estimated Mortality Rate` = mean(
          val,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      arrange(
        desc(`Mean Estimated Mortality Rate`)
      )
    
  },
  striped = TRUE,
  bordered = TRUE,
  hover = TRUE,
  digits = 7
  )
  
  
  # TABLE 2: MORTALITY BY STATE
  
  
  output$stateTable <- renderTable({
    
    data <- filtered_data()
    
    validate(
      need(
        nrow(data) > 0,
        "No data available for the selected groups."
      )
    )
    
    data %>%
      group_by(State = state) %>%
      summarise(
        `Mean Estimated Mortality Rate` = mean(
          val,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      arrange(
        desc(`Mean Estimated Mortality Rate`)
      )
    
  },
  striped = TRUE,
  bordered = TRUE,
  hover = TRUE,
  digits = 7
  )
  
  # DATA ANALYSIS GRAPH 4: BOXPLOT 
  
  
  output$raceBoxplot <- renderPlot({
    
    df <- analysis_data %>%
      filter(is.finite(val)) %>%
      mutate(race_name = factor(race_name, levels = race_order))
    
    validate(
      need(nrow(df) > 0, "No data available.")
    )
    
    ggplot(
      df,
      aes(
        x = val,
        y = race_name
      )
    ) +
      geom_boxplot(
        aes(fill = race_name),
        color = "#880E4F",
        alpha = 0.9,
        outlier.color = "#880E4F",
        outlier.size = 2
      ) +
      scale_fill_manual(values = race_colors) +
      
      labs(
        x = "Mean Estimated Mortality Rate (dataset units)",
        y = "Race/Ethnicity"
      ) +
      
      theme_minimal(base_size = 15) +
      
      theme(
        axis.text = element_text(size = 15),
        axis.title = element_text(size = 15),
        panel.grid.minor = element_blank()
      )
  })
  
  
  
  # TOP 10 COUNTIES DOT PLOT
  
  
  output$topCountyDotplot <- renderPlot({
    
    df <- analysis_data %>%
      group_by(location_name) %>%
      summarise(
        avg_rate = mean(val, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      filter(is.finite(avg_rate)) %>%
      arrange(desc(avg_rate)) %>%
      slice_head(n = 10)
    
    validate(
      need(nrow(df) > 0, "No data available.")
    )
    
    ggplot(
      df,
      aes(
        x = avg_rate,
        y = reorder(location_name, avg_rate)
      )
    ) +
      
      geom_point(
        color = "#ad1457",
        size = 5
      ) +
      
      geom_text(
        aes(label = round(avg_rate, 5)),
        hjust = -0.5,
        color = "#880e4f",
        size = 5,
        fontface = "bold"
      ) +
      
      scale_x_continuous(
        expand = expansion(mult = c(0.03, 0.22))
      ) +
      
      labs(
        x = "Mean Estimated Mortality Rate (dataset units)",
        y = "County"
      ) +
      
      theme_minimal(base_size = 15) +
      
      theme(
        axis.text = element_text(size = 15),
        axis.title = element_text(size = 15),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank()
      )
  })
  
  output$raceDescriptionWithAnova <- renderUI({
    df <- analysis_data %>%
      filter(is.finite(val), !is.na(race_name)) %>%
      mutate(race_name = droplevels(factor(race_name)))
    
    validate(
      need(
        n_distinct(df$race_name) >= 2,
        "At least two racial or ethnic groups are needed for the ANOVA."
      )
    )
    
    anova_model <- aov(val ~ race_name, data = df)
    anova_stats <- summary(anova_model)[[1]]
    
    df_between <- anova_stats[1, "Df"]
    df_within <- anova_stats[2, "Df"]
    f_val <- round(anova_stats[1, "F value"], 2)
    p_val <- anova_stats[1, "Pr(>F)"]
    
    p_text <- ifelse(p_val < 0.001, "< 0.001", paste("=", round(p_val, 3)))
    sig_text <- ifelse(
      p_val < 0.05,
      "suggesting that at least one group mean differs.",
      "showing no statistically significant evidence of a difference between group means."
    )
    
    div(
      class = "graph-description",
      p(
        paste0(
          "The boxplot compares the distribution of county-level mortality estimates across racial and ethnic groups. ",
          "A one-way ANOVA gives F(", df_between, ", ", df_within, ") = ",
          f_val, ", p ", p_text, ", ", sig_text, " ",
          "The test identifies whether group means differ overall; it does not show which groups differ or explain why."
        )
      )
    )
  })
  
  
  # KNOWLEDGE CHECK
  
  
  quiz_score <- eventReactive(
    input$check_quiz,
    {
      
      answers <- c(
        q1 = "a",
        q2 = "a",
        q3 = "a",
        q4 = "a",
        q5 = "b"
      )
      
      user_answers <- c(
        q1 = input$q1,
        q2 = input$q2,
        q3 = input$q3,
        q4 = input$q4,
        q5 = input$q5
      )
      
      if (
        any(vapply(user_answers, is.null, logical(1))) ||
        any(is.na(user_answers)) ||
        any(user_answers == "")
      ) {
        return(NA_integer_)
      }
      
      sum(user_answers == answers)
    }
  )
  
  output$quizResult <- renderUI({
    
    score <- quiz_score()
    
    if (is.null(score)) {
      return(
        p("Submit your answers to see your results.")
      )
    }
    
    if (is.na(score)) {
      return(
        div(
          class = "alert alert-warning",
          "Please answer all five questions before submitting."
        )
      )
    }
    
    explanations <- list(
      
      "Age is an important risk factor because breast cancer risk generally increases as people get older.",
      
      "BRCA1 and BRCA2 are genes associated with inherited breast cancer risk.",
      
      "Screening mammograms can help detect breast cancer before symptoms develop.",
      
      "Black women have the highest breast cancer mortality rate among racial and ethnic groups in the United States.",
      
      "Risk factors can increase the likelihood of breast cancer, but they do not guarantee that someone will develop the disease."
    )
    
    div(
      class = "section-card",
      
      h3(
        paste("Your Score:", score, "out of 5")
      ),
      
      p(
        if (score == 5) {
          "Excellent! You answered every question correctly."
        } else if (score >= 3) {
          "Good job! You have a solid understanding of breast cancer."
        } else {
          "Thanks for participating! Review the explanations below to learn more."
        }
      ),
      
      h4("Correct Answers and Explanations"),
      
      tags$ol(
        lapply(
          explanations,
          function(x) tags$li(x)
        )
      )
    )
  })
}


# RUN APP


shinyApp(
  ui = ui,
  server = server
)
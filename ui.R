dashboardPage(
  dashboardHeader(title = "Cause od deaths"),
  dashboardSidebar(
    collapsed = TRUE,
    sidebarMenu(
      menuItem("Plots", tabName = "Plots",icon = icon("area-chart")), #, icon = icon("")
      menuItem("Corelation", tabName = "Corelation",icon=icon("th")), 
      menuItem("Pies", tabName = "Pies",icon = icon("pie-chart")),
      menuItem("Barplots", tabName = "Barplots",icon = icon("bar-chart")),
      menuItem("Maps", tabName = "Maps",icon=icon("map-marker"))
    )
  ),
  dashboardBody(
    tabItems(
      # plot a barplot
      tabItem(tabName = "Plots",
              box(selectInput("cause", "Cause of deaths: ",name_of_cause), width = 6),
              box(selectInput("state", "State",names_of_states), width = 6),
              box(plotOutput("myplot"), width = 6),
              box(plotOutput("myplot2"), width = 6),
              
              box(selectInput("cause5B", "Cause of deaths: ",name_of_cause), width = 6),
              box(selectInput("state5B", "State",names_of_states), width = 6),
              box(plotOutput("myplot5B"), width = 6),
              box(plotOutput("myplot5C"), width = 6)
      ),
      # Korelace
      #tabItem(tabName = "Corelation",
      #        box(selectInput("state2", "State",names_of_states), width = 4),
      #        box(plotOutput("myplot4", height = "600px"), width = 12)
     # ),
      # Korelace
      tabItem(tabName = "Corelation",
              box(selectInput("state2", "State", names_of_states), width = 4),
              box(selectInput("cause2", "Causes of deaths", name_of_cause, multiple = TRUE), width = 4),
              box(plotOutput("myplot4", height = "600px"), width = 12)
      ),
      
      #pies
      tabItem(tabName = "Pies",
              box(plotOutput("myplotpie",height = "300px"), width = 12),
              box(sliderInput("year","Year",min = 1990, max = 2019,value = 1990,step = 1,animate = animationOptions(interval = 1000, loop = TRUE)),width = 5,
                  box(selectInput("cause3", "Cause of deaths: ",name_of_cause3), width = 10)),
              box(plotOutput("myplotpie1"), width = 7)
      ),
      #Barploty
      tabItem(tabName = "Barplots",
              box(sliderInput("year2","Year",min = 1990, max = 2019,value = 1990,step = 1,animate = animationOptions(interval = 2000, loop = TRUE)),width = 6,
                  box(selectInput("cause4", "Cause of deaths: ",name_of_cause4), width = 10)),
              box(plotOutput("myplot6A"), width = 12),
              box(plotOutput("myplot1A"), width = 12),
              box(plotOutput("myplot2A"), width = 12),
              box(plotOutput("myplot3A"), width = 12),
              box(plotOutput("myplot4A"), width = 12),
              box(plotOutput("myplot5A"), width = 12)
      ),
      #mapa
      tabItem(tabName = "Maps",
              box(sliderInput("yearmap","Year",min = 1990, max = 2019,value = 1990,step = 1,animate = animationOptions(interval = 2000, loop = TRUE)),width = 7),
              box(selectInput("causemap", "Cause of deaths: ",name_of_causemap), width = 4),
              
              box(leafletOutput("deathMap",height = "630px"), width = 6),
              box(DT::dataTableOutput("deathTable"),
                  width = 6)     
              
      )
    )        
  )
)


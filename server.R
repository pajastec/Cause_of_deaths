function(input,output){
  output$myplot <- renderPlot({
    plot(What_years,f_state(input$state)[,input$cause],xlab="Year",ylab="Number of deaths",las=2,type="bar",xaxt="n",main=paste(colnames(f_state(input$state)[input$cause]),"in",input$state ))
    axis(1, at=1990:2019,las=2, labels=1990:2019)
  }) 
  output$myplot2 <- renderPlot({
    barplot(f_state(input$state)[,input$cause],col=blues9,las=2,names=What_years,xlab="Year",ylab="Number of deaths",type="bar",main=paste(colnames(f_state(input$state)[input$cause]),"in",input$state ))
  })
  output$myplot5B <- renderPlot({
    plot(What_years,f_state(input$state5B)[,input$cause5B],xlab="Year",ylab="Number of deaths",las=2,type="bar",xaxt="n",main=paste(colnames(f_state(input$state5B)[input$cause5B]),"in",input$state5B ))
    axis(1, at=1990:2019,las=2, labels=1990:2019)
  }) 
  output$myplot5C <- renderPlot({
    barplot(f_state(input$state5B)[,input$cause5B],col=blues9,las=2,names=What_years,xlab="Year",ylab="Number of deaths",type="bar",main=paste(colnames(f_state(input$state5B)[input$cause5B]),"in",input$state5B ))
  })
  #output$myplot4 <- renderPlot({
   # corrplot(cor(f_state2(input$state2)[,4:34]))
  #})
  output$myplot4 <- renderPlot({
    # Subset the data for the selected state and causes
    selected_causes <- input$cause2
    selected_causes_zkratky <- name_of_cause2[match(selected_causes, name_of_cause3)]
    data_subset <- f_state2(input$state2)[, c("Year", selected_causes_zkratky)]
    
    # Compute the correlation matrix and plot it
    corrplot(cor(data_subset[, -1]))  # Exclude the "Year" column from the correlation computation
  })
  
  output$myplotpie<-renderPlot({
    pie(table(f_year3(input$year)[,35]),labels = paste(names(table(f_year3(input$year)[,35]))," (",table(f_year3(input$year)[,35]),"států)"),col =c("grey24","goldenrod3","skyblue4","firebrick3","green4","firebrick4"),radius = 1,main="Počty států na kontinentech")
  }) 
  output$myplotpie1<-renderPlot({
    pie(piecontinent(input$year,as.numeric(subset(numeric_name_of_cause(), Nazev==input$cause3)$cislo)),col =c("skyblue4","grey24","goldenrod3","green4","firebrick3","firebrick4"),radius = 1,main=paste("Zastoupení ",input$cause3," vzhledem ke kontinentům"),labels = paste(names(piecontinent(input$year,as.numeric(subset(numeric_name_of_cause(), Nazev==input$cause3)$cislo))),paste(round(piecontinent(input$year,as.numeric(subset(numeric_name_of_cause(), Nazev==input$cause3)$cislo))/sum(piecontinent(input$year,as.numeric(subset(numeric_name_of_cause(), Nazev==input$cause3)$cislo)))*100,2),"%")))
  }) 
 # output$myplotpie1<-renderPlot({
  #  pie(piecontinent(input$year,as.numeric(subset(numeric_name_of_cause(), Nazev==input$cause3)$cislo)),col =c("skyblue4","grey24","goldenrod3","green4","firebrick3","firebrick4"),radius = 1,main=paste("Zastoupení ",input$cause3," vzhledem ke kontinentům"),labels = paste(names(piecontinent(input$year,as.numeric(subset(numeric_name_of_cause(), Nazev==input$cause3)$cislo))),paste(piecontinent(input$year,as.numeric(subset(numeric_name_of_cause(), Nazev==input$cause3)$cislo)),"smrti")))
  #}) 
  
  output$myplot1A<-renderPlot({
    ggplot(data=Africastates4(input$year2), aes(x=Africastates4(input$year2)[,1], y=Africastates4(input$year2)[,input$cause4]))+ggtitle(paste(input$cause4," in Africa ",input$year2))+xlab("States of Africa") +ylab("Percent (or number) of deaths")+geom_bar(stat="identity")+theme(axis.text.x = element_text(size = 12,angle = 90, vjust = 0.1,hjust = 1),axis.text.y = element_text(size = 10))
  }) 
  
  output$myplot2A<-renderPlot({
    ggplot(data=Asiastates4(input$year2), aes(x=Asiastates4(input$year2)[,1], y=Asiastates4(input$year2)[,input$cause4]))+ggtitle(paste(input$cause4," in Asia ",input$year2))+xlab("States of Asia") +ylab("Percent (or number) of deaths")+geom_bar(stat="identity",fill="goldenrod3")+theme(axis.text.x = element_text(size = 12,angle = 90, vjust = 0.1,hjust = 1),axis.text.y = element_text(size = 10))
  }) 
  
  output$myplot3A<-renderPlot({
    ggplot(data=Oceaniastates4(input$year2), aes(x=Oceaniastates4(input$year2)[,1], y=Oceaniastates4(input$year2)[,input$cause4]))+ggtitle(paste(input$cause4," in Oceania ",input$year2))+xlab("States of Oceania") +ylab("Percent (or number) of deaths")+geom_bar(stat="identity",fill="green4")+theme(axis.text.x = element_text(size = 12,angle = 90, vjust = 0.1,hjust = 1),axis.text.y = element_text(size = 10))
  }) 
  
  output$myplot4A<-renderPlot({
    ggplot(data=NorthAmericastates4(input$year2), aes(x=NorthAmericastates4(input$year2)[,1], y=NorthAmericastates4(input$year2)[,input$cause4]))+ggtitle(paste(input$cause4," in North America ",input$year2))+xlab("States of North America") +ylab("Percent (or number) of deaths")+geom_bar(stat="identity",fill="firebrick3")+theme(axis.text.x = element_text(size = 12,angle = 90, vjust = 0.1,hjust = 1),axis.text.y = element_text(size = 10))
  }) 
  
  output$myplot5A<-renderPlot({
    ggplot(data=SouthAmericastates4(input$year2), aes(x=SouthAmericastates4(input$year2)[,1], y=SouthAmericastates4(input$year2)[,input$cause4]))+ggtitle(paste(input$cause4," in South America ",input$year2))+xlab("State of South America") +ylab("Percent (or number) of deaths")+geom_bar(stat="identity",fill="firebrick4")+theme(axis.text.x = element_text(size = 12,angle = 90, vjust = 0.1,hjust = 1),axis.text.y = element_text(size = 10))
  }) 
  
  output$myplot6A<-renderPlot({
    ggplot(data=Europestates4(input$year2), aes(x=Europestates4(input$year2)[,1], y=Europestates4(input$year2)[,input$cause4]))+ggtitle(paste(input$cause4," in Europe ",input$year2))+xlab("States of Europe") +ylab("Percent (or number) of deaths")+geom_bar(stat="identity",fill="skyblue4")+theme(axis.text.x = element_text(size = 12,angle = 90, vjust = 0.1,hjust = 1),axis.text.y = element_text(size = 10))
  }) 
  
  output$deathMap <- renderLeaflet({
    world <- ne_countries(scale = "medium", returnclass = "sf")
    year_data <- f_yearmap(input$yearmap)[, c("Code", input$causemap)]
    
    world_death_data <- world %>%
      left_join(year_data, by = c("iso_a3" = "Code"))
    
    world_death_data$deaths <- world_death_data[[input$causemap]]
    
    leaflet(world_death_data) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = "lightblue",
        color = "black",
        weight = 1,
        smoothFactor = 0.5,
        label = ~paste0(iso_a3, ": ", deaths, " deaths"),
        labelOptions = labelOptions(
          noHide = FALSE,
          direction = "auto",
          style = list("font-weight" = "normal", padding = "3px 8px"),
          textOnly = FALSE,
          opacity = 0.9
        )
      )
  })
  output$deathTable <- DT::renderDataTable({
    f_yearmap(input$yearmap)[, c("Country.Territory","Code", input$causemap)]}, options = list(scrollY = "520px", paging = FALSE))
  
  
  
}

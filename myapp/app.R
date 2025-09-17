

#library(webr)


#library(plyr)
library(readxl)
#library(openxlsx)
#library(data.table)
library(shiny)
#library(shinyAce)
#source("chooser.R")

#library(lavaan)

#library(mnormt)
#library(curl)
#library(plspm)
library(shinycssloaders)
library(shiny)


library(DT)
library(data.table)

library(leaflet)
library(sf)


########################################
########UI (User Interface)#############
########################################

modul_peta_ui <- function(id) {
  
  
  
  ns <- NS(id)
  
  fluidPage(
  
    
    
    h3("MEMBUAT LEGEND DI PETA",
       style="color:red; text-align:center"),
    
    br(),
    br(),
    br(),
    
    
    
    fluidRow(
      
      column(3,
             
             textAreaInput(ns("warna_keterangan_legend"), 
                           "Warna untuk Keterangan Legend", 
                           value = "green\nyellow\norange\nred", 
                           height = 100, width = 250),
             
             
             br()
             
      ),
      
      
      column(3,
             
             
             textAreaInput(ns("label_keterangan_legend"), 
                           "Label untuk Keterangan Legend", 
                           value = "Bagus\nKurang Bagus\nTidak Bagus\nSangat Tidak Bagus", 
                           height = 100, width = 250),
             
             
             br()
             
      ),
      
      
      column(3,
             
             
             textAreaInput(ns("judul_keterangan_legend"), 
                           "Judul Legend", 
                           value = "Ketikan Judul Legend Anda di Sini", 
                           height = 100, width = 250),
             
             
             radioButtons(ns("posisi_legend"), 
                          h4("Posisi Kota Legend:",style="color:orange;text-shadow: -1px 0 black,
             0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 
                          c("topright", "bottomright", "bottomleft", "topleft"), inline=TRUE, selected = "topleft"   ),
             
             
             
             br()
             
      ),
      
      
      
      
      column(3,
             
             br()
             
             
      )
      
      
    ), #Akhir fluidrow
    
    
    
    fluidRow(
      
      column(8,
             
             leafletOutput(ns("mymap"), width = "100%", height = "900px"  ),
             
             
             
             br()
             
      ),
      
      
      column(4,
             
             
             
             fluidRow(
               
               column(8,
                      DT::dataTableOutput(ns("mytable"), width = "100%"),
                      
                      br()
                      
               ),
               
               column(4,
                      
                      textAreaInput(ns("get_warna"), 
                                    "Warna Wilayah", 
                                    value = "red\ngreen\nyellow\norange\norange\nred\ngreen\nyellow\norange\norange\nred\ngreen\nyellow\norange\norange\nred\ngreen\nyellow\norange\norange\nred", 
                                    height = 550, width = 150),
                      
                      
                      br()
                      
               )
               
             ), #Akhir fluidrow
             
             
             
             
             
             
             
             br()
             
      )
      
      
    ), #akhir fluidrow
    
    
    
    
    
    
    
    
    
    
    
    br()
    
  ) #Akhir Fluidpage
  
  
} #Akhir dari modul_peta_ui

#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui











































































########################################
################Server##################
########################################



modul_peta_server <- function(input, output, session) {
  
  
  
  
  
  
  
  
  
  output$mymap <- renderLeaflet({
    
    
    tambah_marker <- makeIcon(
      iconUrl = c("www/marker2.gif"),
      iconWidth = 20, 
      iconHeight = 20
      
    )
    
    
    get_warna = input$get_warna
    get_warna = strsplit(get_warna, "\n")
    get_warna = unlist(get_warna)
    get_warna = as.character(get_warna)
    
    
    
    
    
    
    shp_peta_indonesia <- st_read("shp_medan/shp_medan_fix.shp") 
    
    
    warna = c("orange")
    
    
    
    
    
    warna_keterangan_legend = input$warna_keterangan_legend
    warna_keterangan_legend = strsplit(warna_keterangan_legend, "\n")
    warna_keterangan_legend = unlist(warna_keterangan_legend)
    warna_keterangan_legend = as.character(warna_keterangan_legend)
    
    
    
    
    
    label_keterangan_legend = input$label_keterangan_legend
    label_keterangan_legend = strsplit(label_keterangan_legend, "\n")
    label_keterangan_legend = unlist(label_keterangan_legend)
    label_keterangan_legend = as.character(label_keterangan_legend)
    
    
    
    judul_keterangan_legend = input$judul_keterangan_legend
    judul_keterangan_legend = strsplit(judul_keterangan_legend, "\n")
    judul_keterangan_legend = unlist(judul_keterangan_legend)
    judul_keterangan_legend = as.character(judul_keterangan_legend)
    
    
    
    leaflet(shp_peta_indonesia) %>%
      addTiles() %>%
      #addProviderTiles(providers$Stamen.TonerLite) %>%
      setView(lng = 98.6669, lat = 3.4412, zoom = 11) %>%
      addPolygons(
        fillColor = get_warna,
        color = warna,
        weight = 1,
        opacity = 1,
        dashArray = 1,
        fillOpacity = 1
        
        
      )%>%  addMarkers( lng = ~longitude, 
                        lat = ~latitude, 
                        label = ~NAME_3, 
                        icon = tambah_marker ) %>%
      addLegend(input$posisi_legend,
                colors =c(warna_keterangan_legend),
                labels= c(label_keterangan_legend),
                title= judul_keterangan_legend,
                opacity = 1)
    
    
    
    
  })
  
  
  
  
  
  ###############
  ###############
  
  
  output$mytable = DT::renderDataTable({
    
    
    get_warna = input$get_warna
    get_warna = strsplit(get_warna, "\n")
    get_warna = unlist(get_warna)
    get_warna = as.character(get_warna)
    
    
    
    
    
    shp_peta_indonesia <- st_read("shp_medan/shp_medan_fix.shp") 
    
    wilayah <- shp_peta_indonesia$NAME_3
    
    dframe = data.frame(wilayah, get_warna)
    
    colnames(dframe) = c("Wilayah", "Warna Wilayah")
    
    
    print(dframe)
    
  }) 
  
  
  
  
  
  
  
  
  
  
} #akhir dari modul_peta_server

#akhir dari modul_peta_server
#akhir dari modul_peta_server
#akhir dari modul_peta_server

















































































ui <- fluidPage(
  
  
  #includeHTML("intro_home.html"),
  
  
  uiOutput("modul_peta"),
  
  
  br()
  
) #Akhir dari UI











server <- function(input, output) {
  
  
  
  
  
  output$modul_peta <- renderUI({
    
    
    
    #source("module//modul_peta.R")
    callModule(module = modul_peta_server, id = "modul_peta")
    modul_peta_ui(id = "modul_peta")
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
} #Akhir dari server










shinyApp(ui, server)















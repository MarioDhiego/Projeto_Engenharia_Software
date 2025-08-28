# Funções de módulo Mapa
# Função de UI
mod_mapa_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),  #USado para parar a animação dos ícones a cada reatidade dos filtros
  div(class = "navbar_dash",
      #Controle----
      ##Painel com filtros por localidade e ano----
      panel(
        fluidRow(
          column(1,
                 #Filtro de Ano: Dados sobre infrações por anos
                 selectInput(
                   inputId = NS(id, "ano"),
                   label = "Ano",
                   choices = sort(unique(base_filtro[["ano"]]), decreasing = TRUE),
                   width = "100px"
                 )
          ),
          column(2,
                 #Filtro de Localidade: Três Níveis(Estado, RI e Municípios do Pará)
                 selectInput(
                   inputId = NS(id, "localidade"),
                   label = "Localidade",
                   choices = list(
                     "Pará" = unique(base_filtro %>% filter(nivel == "Estadual") %>% pull(localidade_infracao)),
                     "Regiões" = unique(base_filtro %>% filter(nivel == "Regional") %>% pull(localidade_infracao))
                   ),selected = "Pará",
                   width = "200px"
                 )
                 
          )
        ),
        fluidRow(
          column(12,
                 ##Mapa - Distribuição Espacial das Infrações de Trânsito----
                 box(
                   title = textOutput(NS(id, "titulo_total_infracao_graf_mapa")),
                   status = "primary",
                   collapsed = F,
                   headerBorder = T,
                   width = 12,
                   withSpinner(
                     leafletOutput(NS(id, "infracao_mapa"),height = "600px"),
                     type = 8,
                     color = "#3C8DBD",
                     size = 0.5 
                   ), #Função de Carregamento
                   footer = 
                     list(
                       div(
                         style = "display: flex; justify-content: space-between;",
                         div(
                           tags$h6(tags$b("Fonte:", style = 'font-family: sans-serif;'), "Detran-PA"),
                           tags$h6(tags$b("Elaboração:"), "Detran-PA")
                         ),
                         div(
                           style = "display: flex; justify-content: center; align-items: center;"
                           # ,
                           # downset_ui(NS(id, "grafbardown"))
                         )
                       )
                     )
                   )
              ),
        )      
      ),
      fluidRow(
        ##Tabela Detalhada----     
        box(
            #title = textOutput(NS(id, "txt3")),
            status = "primary",
            collapsed = F,
            headerBorder = T,
            width = 12,
            withSpinner(
              reactableOutput(NS(id, "tabelainfracao")),
              type = 8,
              color = "#3C8DBD",
              size = 0.5 
            ), #Função de Carregamento
            footer = 
              list(
                div(
                  style = "display: flex; justify-content: space-between;",
                  div(
                    tags$h6(tags$b("Fonte:", style = 'font-family: sans-serif;'), "Detran-PA"),
                    tags$h6(tags$b("Elaboração:"), "Detran-PA")
                  ),
                  div(
                    style = "display: flex; justify-content: center; align-items: center;"
                    # ,
                    # downset_ui(NS(id, "grafbardown"))
                  )
                )
              )
        )
      ) 
   ),
  # ⬇️ SCRIPT PARA PARAR ANIMAÇÃO DOS ÍCONES
  tags$script(HTML(glue::glue("
      setTimeout(function() {{
        var el1 = document.getElementById('{ns('icone_total_infracao')}');
        if (el1) el1.classList.remove('fa-beat');

        var el2 = document.getElementById('{ns('icone_veiculo_estado')}');
        if (el2) el2.classList.remove('fa-beat');

        var el3 = document.getElementById('{ns('icone_veiculo_fora_estado')}');
        if (el3) el3.classList.remove('fa-beat');
      }}, 3000);
    ")))
  )
  
}

# Função do modulo servidor
mod_mapa_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    #Composição do texto do Infobox,gráficos
    texto_nivel <- reactive({
      nivel <- base_filtro %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        pull(nivel)
      switch(
        nivel,
        "Estadual" = "Estado do ",
        "Regional" = "RI - ",
        "Municipal" = "Município de "
      )
    })
    
    
    ##Mapa - Distribuição Espacial das Infrações de Trânsito----
    ###Título Dinâmico
    titulo_total_infracao_graf_mapa <- reactive({
      paste0(
        "Distribuição Espacial das Infrações de Trânsito - ",texto_nivel()," ",input$localidade)})
    
    output$titulo_total_infracao_graf_mapa <- renderText({
      titulo_total_infracao_graf_mapa() 
    
    })
    ###Mapa
    output$infracao_mapa <- renderLeaflet({
      
      # --- Filtrando dados ---
      df <- total_infracoes_pa_ri_muni %>%
          filter(localidade_infracao != "Pará", ano == input$ano)
      
      # Se não for "Pará", aplica filtro adicional por RI
      if (input$localidade != "Pará") {
        df <- df %>% filter( regiao_infracao == input$localidade)
      }
      
      # Faz merge seguro com geometrias
      x <- geopa %>% left_join(df, by = c("name_muni" = "localidade_infracao"))
      
      # --- Quebras para color scale ---
      z <- x$valor
      bk <- unique(getJenksBreaks(z, 6, subset = NULL))
      
      if (length(bk) < 5) {
        bins <- pretty(z, n = 5)  # fallback
      } else {
        bins <- bk
      }
      
      # --- Paleta de cores ---
      pal <- colorBin(
        palette = c("#B6EDF0", "#74B4E8", "#1F83E0", "#1D44B8", "#090991"),
        domain  = x$valor,
        bins    = bins
      )
      
      # --- Conteúdo do tooltip ---
      conteudo <- sprintf(
        "<strong>Município de %s</strong><br/> <b>População:</b> %s<br/> 
     <b>Percentual:</b> %s%% ",
        x$name_muni,
        ifelse(is.na(x$valor), "Não disponível",
               format(x$valor, big.mark = ".", decimal.mark = ",")),
        format(round((x$valor / sum(x$valor, na.rm = TRUE)) * 100, 2),
               decimal.mark = ",")
      ) %>% lapply(htmltools::HTML)
      
      # --- Mapa Leaflet ---
      leaflet(x, options = leafletOptions(minZoom = 0, maxZoom = 15)) %>%
        addTiles() %>%
        addPolygons(
          weight = 2,
          opacity = 1,
          color = "black",
          fillOpacity = 1,
          fillColor = ~ pal(valor),
          dashArray = 1,
          smoothFactor = 1.5,
          highlightOptions = highlightOptions(
            weight = 3,
            color = "white",
            dashArray = "3",
            fillOpacity = 0.5,
            bringToFront = TRUE
          ),
          label = conteudo,
          labelOptions = labelOptions(
            style = list("font-weight" = "normal", padding = "3px 8px"),
            textsize = "15px",
            direction = "auto"
          )
        ) %>%
        addLegend(
          pal = pal,
          values = ~valor,
          opacity = 0.7,
          title = "População",
          position = "bottomright",
          na.label = "Não disponível",
          labFormat = labelFormat_decimal(big.mark = ".", decimal.mark = ",")
        )
    })
    #Tabela Detalhada----
    ##Título Dinâmico
    ##Tabela
    output$tabelainfracao <- renderReactable({
      niveis <- reactive({
        nivel <- base_filtro %>%
          filter(ano == input$ano, localidade_infracao == input$localidade) %>%
          pull(nivel)
      })
      
      if (niveis() == "Estadual") {
        dados <- total_infracoes_pa_ri_muni %>%
          filter(
            localidade_infracao %in% (
              base_filtro %>% filter(nivel == "Municipal") %>% pull(localidade_infracao)
            ),
            ano == input$ano
          ) %>%
          select(regiao_infracao, localidade_infracao, valor) %>%
          arrange(desc(valor)) %>%
          mutate(rank = row_number())
        
      } else if (niveis() == "Regional") {
        dados <- total_infracoes_pa_ri_muni %>%
          filter(
            localidade_infracao %in% (
              base_filtro %>% filter(nivel == "Municipal") %>% pull(localidade_infracao)
            ),
            ano == input$ano,regiao_infracao == input$localidade) %>%
          select(regiao_infracao, localidade_infracao, valor) %>%
          arrange(desc(valor)) %>%
          mutate(rank = row_number())
      }
      
   
      dados <- dados %>%
        mutate(rank = case_when(
          rank == 1 ~ "🥇",
          rank == 2 ~ "🥈",
          rank == 3 ~ "🥉",
          TRUE ~ as.character(rank)
        ))
      
      dados %>% reactable(
        defaultPageSize = 12,
        striped = FALSE,
        highlight = TRUE,
        bordered = TRUE,
        outlined = TRUE,
        resizable = TRUE,
        showSortable = TRUE,
        pagination = T,
        # columns =  list(
        #   ri = colDef(name = "Região de Integração"),
        #   localidade = 
        #     colDef(name = "Municípios", sticky = "left"),
        #   Masculino = 
        #     colDef(name = "Masculino", format = colFormat(separators = T)),
        #   Feminino = 
        #     colDef(name = "Feminino", format = colFormat(separators = T)),
        #   Masc_percentual = 
        #     colDef(name = "Masculino(%)", format = colFormat(digits = 1)),
        #   Fem_percentual = 
        #     colDef(name = "Feminino(%)", format = colFormat(digits = 1))
        #   
        # ),
        defaultColDef = colDef(
          footerStyle = list(fontWeight = "bold"),
          headerStyle = list(background = "#f7f7f8")
        ),
        language = reactableLang(
          noData = "Sem informação",
          pageInfo = "{rowStart} a {rowEnd} de {rows} linhas",
          pagePrevious = "Anterior",
          pageNext = "Próximo",
          pagePreviousLabel = "Anterior",
          pageNextLabel = "Proximo"
        )
      )
    })
  })
}
# Play do Módulo
ui = dashboardPage(
  header = dashboardHeader(),
  sidebar = dashboardSidebar(),
  body = dashboardBody(fluidPage(mod_mapa_ui("mod_mapa"))))

mod_server <- function(input, output) {
  mapa_Server("mod_mapa")
}

shinyApp(ui, server)
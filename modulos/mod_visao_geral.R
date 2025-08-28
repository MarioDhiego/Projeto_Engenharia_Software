# Funções de módulo de Visão Geral
# Função de UI
mod_geral_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),  #USado para parar a animação dos ícones a cada reatidade dos filtros
  div(class = "navbar_dash",
      #Infobox----
      fluidRow(
        ##Total de infrações na localidade----
        bs4InfoBoxOutput(NS(id,"total_infracao_kpi")),
        ##Infrações por veículos registrados no Estado (PA)-----
        bs4InfoBoxOutput(NS(id,"infracao_fluxo_veiculo_estado_kpi")),
        ##Infrações por veículos registrados fora do Estado----
        bs4InfoBoxOutput(NS(id,"infracao_fluxo_veiculo_fora_estado_kpi")), 	
      ),
      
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
                     "Regiões" = unique(base_filtro %>% filter(nivel == "Regional") %>% pull(localidade_infracao)),
                     "Municípios" = unique(base_filtro %>% filter(nivel == "Municipal") %>% pull(localidade_infracao))
                   ),selected = "Pará",
                   width = "200px"
                 )
                 
          )
        ),
        fluidRow(
          column(6,
                 ##Gráfico de Linha - Total de Infrações----
                 box(
                   title = textOutput(NS(id, "titulo_total_infracao_grf_linha")),
                   solidHeader = FALSE,
                   maximizable = TRUE,
                   status = "primary",
                   collapsed = FALSE,
                   headerBorder = TRUE,
                   width = 12,
                   withSpinner(
                     echarts4rOutput(NS(id, "total_infracao_graf_linha"),
                                     width = "100%", 
                                     height = "75vh"),
                     type = 8,
                     color = "blue",
                     size = 0.8 
                   ), #Função de Carregamento
                   footer = 
                     list(
                       div(
                         style = "display: flex; justify-content: space-between;",
                         div(
                           tags$h6(tags$b("Fonte:", style = 'font-family: sans-serif;'), "DTI/DETRAN-PA"),
                           tags$h6(tags$b("Elaboração:"), "CNP/DETRAN-PA")
                         ),
                         div(
                           style = "display: flex; justify-content: center; align-items: center;"
                           # ,
                           # downset_ui(NS(id, "grafbardown"))
                         )
                       )
                     ))
          ),
          column(6,
                 ##Gráfico de linha Fluxo de veículos----
                 box(
                   title = textOutput(NS(id, "titulo_infracao_fluxo")),
                   solidHeader = FALSE,
                   maximizable = TRUE,
                   status = "primary",
                   collapsed = FALSE,
                   headerBorder = TRUE,
                   width = 12,
                   withSpinner(
                     echarts4rOutput(NS(id, "infracao_fluxo_graf_linha"),
                                     width = "100%", 
                                     height = "75vh"),
                     type = 8,
                     color = "blue",
                     size = 0.8 
                   ), #Função de Carregamento
                   footer = 
                     list(
                       div(
                         style = "display: flex; justify-content: space-between;",
                         div(
                           tags$h6(tags$b("Fonte:", style = 'font-family: sans-serif;'), "DTI/DETRAN-PA"),
                           tags$h6(tags$b("Elaboração:"), "CNP/DETRAN-PA")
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
        ##Tabela Rankeado - Total de Infrações Rankeadas das RI, e municípios dentro das RI's ----     
        box(
            title = textOutput(NS(id, "titulo_total_infracao_tab")),
            solidHeader = FALSE,
            maximizable = TRUE,
            status = "primary",
            collapsed = FALSE,
            headerBorder = TRUE,
            width = 12,
            withSpinner(
              reactableOutput(NS(id, "tabela_infracao")),
              type = 8,
              color = "#3C8DBD",
              size = 0.8 
            ), #Função de Carregamento
            footer = 
              list(
                div(
                  style = "display: flex; justify-content: space-between;",
                  div(
                    tags$h6(tags$b("Fonte:", style = 'font-family: sans-serif;'), "DTI/DETRAN-PA"),
                    tags$h6(tags$b("Elaboração:"), "CNP/DETRAN-PA"),
                    uiOutput(NS(id,"nota_dinamica"))
                  ),
                  div(
                    style = "display: flex; justify-content: center; align-items: center;"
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
mod_geral_server <- function(id) {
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
    #KPI InfoBox----
    ##Total de infrações na localidade----	
    output$total_infracao_kpi <- renderbs4InfoBox({
      
      # Infobox com ícone animado
      shinyjs::runjs(paste0("
               setTimeout(function() {
               var el = document.getElementById('", NS(id, "icone_total_infracao"), "');
               if (el) el.classList.remove('fa-beat');
               }, 3000);"))  
      #Trasnformação dos dados  
      total_infracao <- total_infracoes_pa_ri_muni %>% 
        filter(ano == input$ano, localidade_infracao == input$localidade) %>% pull(valor)
      #Infobox
      bs4InfoBox(
        title = HTML(paste0(
          "<div style='position: relative;'>",
          "<b>Total de Infrações</b><br>",
          texto_nivel(), input$localidade, " - ", input$ano,
          "<i class='fas fa-circle-question' title='Soma de todas as infrações registradas na localidade' ",
          "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
          "</div>"
        )),
        # value = formatC(total_infracao, format = "d", big.mark = "."),
        value = HTML(paste0("<span style='font-size: 2em;'>", 
                            formatC(total_infracao, format = "d", big.mark = ".", decimal.mark = ","), 
                            "</span>")),
        icon = icon("car-crash", class = "fa-beat",id = NS(id, "icone_total_infracao")),
        color = "warning",
        fill = TRUE
      )
      
    })
    ##Infrações por veículos registrados no Estado (PA)----
    output$infracao_fluxo_veiculo_estado_kpi   <- renderbs4InfoBox({
      #Composição do texto do Infobox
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
      # Infobox com ícone animado
      shinyjs::runjs(paste0("
               setTimeout(function() {
               var el = document.getElementById('", NS(id, "icone_veiculo_estado"), "');
               if (el) el.classList.remove('fa-beat');
               }, 3000);"))  
      #tratamento dos dados
      infracao_veiculo_estado <- fluxo_infracoes_pa_ri_muni %>% 
        filter(ano == input$ano, localidade_infracao == input$localidade,
               categoria == "Local") %>% pull(valor)
      #Infobox
      bs4InfoBox(
        title = HTML(paste0(
          "<div style='position: relative;'>",
          "<b>Veículos de registro local</b><br>",
          texto_nivel(), input$localidade, " - ", input$ano,
          "<i class='fas fa-circle-question' title='Infrações cometidas por veículos registrados no Estado do Pará' ",
          "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
          "</div>"
        )),
        # value = formatC(infracao_veiculo_estado, format = "d", big.mark = "."),
        value = HTML(paste0("<span style='font-size: 2em;'>", 
                            formatC(infracao_veiculo_estado, format = "d", big.mark = ".", decimal.mark = ","), 
                            "</span>")),
        icon = icon("car-crash", class = "fa-beat", id = NS(id, "icone_veiculo_estado")),
        color = "danger",
        fill = TRUE
      )
      
    })
    ##Infrações por veículos registrados fora do Estado----
    output$infracao_fluxo_veiculo_fora_estado_kpi   <- renderbs4InfoBox({
      #Composição do texto do Infobox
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
      # Infobox com ícone animado
      shinyjs::runjs(paste0("
               setTimeout(function() {
               var el = document.getElementById('", NS(id, "icone_veiculo_fora_estado"), "');
               if (el) el.classList.remove('fa-beat');
               }, 3000);")) 
      #Tratamento dos dados
      infracao_veiculo_fora_estado <- fluxo_infracoes_pa_ri_muni %>% 
        filter(ano == input$ano, localidade_infracao == input$localidade,
               categoria == "Entrada") %>% pull(valor)
      #Infobox
      bs4InfoBox(
        title = HTML(paste0(
          "<div style='position: relative;'>",
          "<b>Veículos de registro externo</b><br>",
          texto_nivel(), input$localidade, " - ", input$ano,
          "<i class='fas fa-circle-question' title='Infrações cometidas por veículos de outros estados em trânsito na localidade selecionada' ",
          "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
          "</div>"
        )),
        # value = formatC(infracao_veiculo_estado, format = "d", big.mark = "."),
        value = HTML(paste0("<span style='font-size: 2em;'>", 
                            formatC(infracao_veiculo_fora_estado, format = "d", big.mark = ".", decimal.mark = ","), 
                            "</span>")),
        icon = icon("car-crash", class = "fa-beat",, id = NS(id, "icone_veiculo_fora_estado")),
        color = "success",
        fill = TRUE
      )
      
    })
    #Graficos----
    ##Total de Infrações----
    ###Título Dinâmico
    titulo_total_infracao <- reactive({
      paste0(
        "Total infrações - ",texto_nivel()," ",input$localidade)})
    
    output$titulo_total_infracao_grf_linha <- renderText({
      titulo_total_infracao() 
    
    })
    ##Gráfico de Linha Total de Infrações----
    output$total_infracao_graf_linha <- 
      renderEcharts4r({
      total_infracoes_pa_ri_muni %>% 
          filter( localidade_infracao == input$localidade) %>%
        e_chart(x = ano) %>%
        e_line(
          serie = valor,
          color = "#3C8DBD",
          name = "Quantidade",
          legend = F,
          symbol = "roundRect",
          symbolSize = 6,
          legendHoverLink = T,
          itemStyle = list (barBorderRadius =  5)
        ) %>%
        e_tooltip(
          trigger = "axis",
          formatter =
            e_tooltip_pointer_formatter("decimal", digits = 0, locale = "pt-BR"),
          axisPointer = list(type = 'shadow')
        ) %>%
        e_x_axis(
          axisLabel = list(show = T, fontSize = 11),
          splitLine = list(show = T),
          name = "Ano",
          splitLine = list(show = T),
          nameTextStyle = list(fontWeight = "bold", fontSize = 14)
        ) %>%
        e_y_axis(
          name = "Quantidade",
          nameTextStyle =
            list(fontWeight = "bold", fontSize = 14),
          scale = T,
          axisLabel = list(
            formatter = htmlwidgets::JS(
              "
              function (value, index) {
              return value.toLocaleString('pt-BR', 
              { minimumFractionDigits: 0, maximumFractionDigits: 0 });
              }
            "
            )
          )
        ) %>%
        e_locale("pt-Br") %>%
        e_datazoom(toolbox = F,  fillerColor = "#E5F5F9") %>%
        e_grid(show = T)
    })
    ##Fluxo de Infrações Entra, Saída, local----
    ###Título Dinâmico
    titulo_infracao_fluxo <- reactive({
      paste0(
        "Fluxo de Infrações - ",texto_nivel()," ",input$localidade)})
    
    output$titulo_infracao_fluxo <- renderText({
      titulo_infracao_fluxo() 
      
    })
    output$infracao_fluxo_graf_linha <- renderEcharts4r({
      if (input$localidade == "Pará") {
        ####Pará Fluxo
        fluxo_infracoes_pa_ri_muni %>% filter(localidade_infracao == "Pará") %>%
          pivot_wider(names_from = categoria, values_from = valor) %>%
          e_chart(x = ano) %>%
          e_bar(
            serie = Entrada,
            color = "green",
            name = "Entrada",
            legend = TRUE,
            symbol = "roundRect",
            symbolSize = 12,
            legendHoverLink = TRUE,
            itemStyle = list (barBorderRadius = 0,        # cantos retos
                              borderColor = "black",      # borda preta
                              borderWidth = 1             # espessura da borda 
            )
          ) %>%
          e_bar(
            serie = Saida,
            color = "black",
            name = "Saída",
            legend = TRUE,
            symbol = "roundRect",
            symbolSize = 12,
            legendHoverLink = TRUE,
            itemStyle = list (barBorderRadius = 0,        # cantos retos
                              borderColor = "black",      # borda preta
                              borderWidth = 1             # espessura da borda 
                              )
          ) %>%
          e_bar(
            serie = Local,
            color = "red",
            name = "Local",
            legend = TRUE,
            symbol = "roundRect",
            symbolSize =12,
            legendHoverLink = TRUE,
            itemStyle = list (barBorderRadius = 0,        # cantos retos
                              borderColor = "black",      # borda preta
                              borderWidth = 1             # espessura da borda 
                              )
          ) %>%
          e_tooltip(
            trigger = "axis",
            formatter =
              e_tooltip_pointer_formatter("decimal", digits = 0, locale = "pt-BR"),
            axisPointer = list(type = 'shadow')
          ) %>%
          e_x_axis(
            axisLabel = list(show = T, fontSize = 11),
            splitLine = list(show = T),
            name = "Ano",
            splitLine = list(show = T),
            nameTextStyle = list(fontWeight = "bold", fontSize = 14)
          ) %>%
          e_y_axis(
            name = "Quantidade",
            nameTextStyle =
              list(fontWeight = "bold", fontSize = 14),
            scale = T,
            axisLabel = list(
              formatter = htmlwidgets::JS(
                "
              function (value, index) {
              return value.toLocaleString('pt-BR', 
              { minimumFractionDigits: 0, maximumFractionDigits: 0 });
              }
            "
              )
            )
          ) %>%
          e_locale("pt-Br") %>%
          e_datazoom(toolbox = F,  fillerColor = "#E5F5F9") %>%
          e_grid(
            show = TRUE,
            width = "80%",
            height = "80%",
            left = "15%"
          )  %>%
        e_animation(duration = 600) %>%
          e_toolbox_feature(feature = "saveAsImage") %>%
          e_toolbox_feature(feature = "dataZoom") %>%
          e_toolbox_feature(feature = "dataView") %>%
          e_flip_coords()
      }else{
        #### RI e Município Fluxo
        fluxo_infracoes_pa_ri_muni %>% filter(localidade_infracao == input$localidade) %>%
          pivot_wider(names_from = categoria, values_from = valor) %>%
          e_chart(x = ano) %>%
          e_bar(
            serie = Entrada,
            color = "green",
            name = "Entrada",
            legend = TRUE,
            symbol = "roundRect",
            symbolSize = 12,
            legendHoverLink = TRUE,
            itemStyle = list (barBorderRadius = 0,        # cantos retos
                              borderColor = "black",      # borda preta
                              borderWidth = 1
                              )
          ) %>%
          e_bar(
            serie = Local,
            color = "red",
            name = "Local",
            legend = T,
            symbol = "roundRect",
            symbolSize = 12,
            legendHoverLink = T,
            itemStyle = list (barBorderRadius = 0,        # cantos retos
                              borderColor = "black",      # borda preta
                              borderWidth = 1
                              )
          ) %>%
          e_tooltip(
            trigger = "axis",
            formatter =
              e_tooltip_pointer_formatter("decimal", digits = 0, locale = "pt-BR"),
            axisPointer = list(type = 'shadow')
          ) %>%
          e_x_axis(
            axisLabel = list(show = T, fontSize = 11),
            splitLine = list(show = T),
            name = "Ano",
            splitLine = list(show = T),
            nameTextStyle = list(fontWeight = "bold", fontSize = 14)
          ) %>%
          e_y_axis(
            name = "Fluxo",
            nameTextStyle =
              list(fontWeight = "bold", fontSize = 14),
            scale = T,
            axisLabel = list(
              formatter = htmlwidgets::JS(
                "
              function (value, index) {
              return value.toLocaleString('pt-BR', 
              { minimumFractionDigits: 0, maximumFractionDigits: 0 });
              }
            "
              )
            )
          ) %>%
          e_locale("pt-Br") %>%
          e_datazoom(toolbox = F,  fillerColor = "#E5F5F9") %>%
          e_grid(
            show = TRUE,
            width = "80%",
            height = "80%",
            left = "15%"
          ) %>% 
          e_animation(duration = 600) %>%
          e_toolbox_feature(feature = "saveAsImage") %>%
          e_toolbox_feature(feature = "dataZoom") %>%
          e_toolbox_feature(feature = "dataView")
      }
    })
    ##Tabela Rankeado - Total de Infrações Rankeadas das RI, e municípios dentro das RI's ----     
    ##Título Dinâmico
    titulo_total_infracao_tab <- reactive({
      paste0(
        "Total de Infrações - ",texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_total_infracao_tab <- renderText({
      titulo_total_infracao_tab() 
      
    })

    # Lógica hierárquica entre os níveis: Estadual, Regional, Municipal
    # 1. Define reativo para capturar o nível atual da localidade selecionada
    niveis <- reactive({
      nivel <- base_filtro %>%
        filter(
          ano == input$ano,                     # filtra pelo ano escolhido
          localidade_infracao == input$localidade  # filtra pela localidade escolhida
        ) %>%
        pull(nivel)                             # retorna o nível correspondente (Estadual / Regional / Municipal)
    })
    
    ##Tabela
    output$tabela_infracao <- renderReactable({
     
      # 2. Caso o nível selecionado seja "Estadual"
      #    → compara as Regiões de Integração (RI) dentro do Pará
     
      if (niveis() == "Estadual") {
        
        dados <- total_infracoes_pa_ri_muni %>%
          filter(
            localidade_infracao %in% (
              base_filtro %>% 
                filter(nivel == "Regional") %>%         # pega todas as localidades do nível Regional
                pull(localidade_infracao)
            ),
            ano == input$ano                            # mantém o ano selecionado
          ) %>%
          select(regiao_infracao, valor) %>%            # seleciona somente RI e valor
          arrange(desc(valor)) %>%                      # ordena do maior para o menor valor
          mutate(percentual = (valor / sum(valor, na.rm = TRUE)) * 100) %>%  # calcula % da RI em relação ao total do estado
          mutate(rank = row_number())                   # cria ranking das regiões
        
       
        # 3. Caso o nível selecionado seja "Regional"
        #    → detalha os municípios pertencentes à RI escolhida
        
      } else if (niveis() == "Regional") {
        
        dados <- total_infracoes_pa_ri_muni %>%
          filter(
            localidade_infracao %in% (
              base_filtro %>% 
                filter(nivel == "Municipal") %>%        # pega todas as localidades do nível Municipal
                pull(localidade_infracao)
            ),
            ano == input$ano,                           # mantém o ano selecionado
            regiao_infracao == input$localidade         # restringe para a RI escolhida
          ) %>%
          select(regiao_infracao, localidade_infracao, valor) %>%  # RI, município e valor
          arrange(desc(valor)) %>%                                   # ordena do maior para o menor valor
          mutate(percentual = (valor / sum(valor, na.rm = TRUE)) * 100) %>%  # % do município dentro da RI
          mutate(rank = row_number())                                # ranking dos municípios
        
       
        # 4. Caso contrário → nível "Municipal"
        #    → detalha o município específico + fluxo de infrações
       
      } else {
        
        # Base principal com totais do município
        dados <- total_infracoes_pa_ri_muni %>%
          filter(
            localidade_infracao %in% (
              base_filtro %>%
                filter(nivel == "Municipal") %>%        # pega somente localidades municipais
                pull(localidade_infracao)
            ),
            ano == input$ano
          ) %>%
          select(regiao_infracao, localidade_infracao, valor)   # mantém RI, município e valor
        
        # Base de fluxo (se infração foi cometida por veículo local ou externo)
        dados2 <- fluxo_infracoes_pa_ri_muni %>% 
          filter(
            localidade_infracao %in% (
              base_filtro %>%
                filter(nivel == "Municipal") %>%        # municípios
                pull(localidade_infracao)
            ),
            ano == input$ano
          ) %>%
          select(-ano, -uf_infracao, -indicador) %>%   # remove colunas que não são necessárias
          pivot_wider(                                 # transforma categorias em colunas
            names_from = categoria,
            values_from = valor
          )
        
        # Junta os totais com o fluxo
        dados <- left_join(
          dados, dados2,
          by = c("regiao_infracao", "localidade_infracao")
        ) %>%
          arrange(desc(valor)) %>%     # ordena do maior para o menor
          mutate(rank = row_number()) %>%  # ranking
          {
            # Truque: coloca o município selecionado no topo da tabela
            bind_rows(
              filter(., localidade_infracao == input$localidade),   # primeiro o município escolhido
              filter(., localidade_infracao != input$localidade)    # depois os demais
            )
          }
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
        columns =  list(
        regiao_infracao = colDef(name = "Região de Integração"),
        localidade_infracao = colDef(name = "Município"),
        valor = colDef(name = "Qtd. Infrações",format = colFormat(separators = T,locales = "pt-BR")),
        Entrada = colDef(name = "Entrada",format = colFormat(separators = T,locales = "pt-BR")),
        Local = colDef(name = "Local",format = colFormat(separators = T,locales = "pt-BR")),
        percentual = colDef(name = "Percentual",format = colFormat(suffix = "%",digits = 2,locales = "pt-BR")),
        rank = colDef(name = "Classificação",align = "right")
        ),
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
    #Nota Dinâmica----
    output$nota_dinamica <- renderUI({
      if (niveis() == "Municipal") {
        div(
          tags$h6(
            tags$b("Nota:"),
            tags$br(),
            tags$b("Entrada:"), "Quantidade de Veículos infratores com registro fora do Estado do Pará.",
            tags$br(),
            tags$b("Local:"),"Quantidade de Veículos infratores com registro no Estado do Pará."
          )
        )
      }
    })
    
    
    
    
  })
}
# Play do Módulo
ui = dashboardPage(
  header = dashboardHeader(),
  sidebar = dashboardSidebar(),
  body = dashboardBody(fluidPage(mod_geral_ui("mod_geral"))))

server <- function(input, output) {
  mod_geral_server("mod_geral")
}

shinyApp(ui, server)
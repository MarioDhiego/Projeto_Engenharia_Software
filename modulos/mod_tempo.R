# Funções de módulo de Temporal----
# Função de UI
mod_tempo_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),
    #USado para parar a animação dos ícones a cada reatidade dos filtros
    div(
      class = "navbar_dash",
      #Infobox----
      fluidRow(
        ##Horário mais recorrente de infrações----
        bs4InfoBoxOutput(NS(id, "infracao_horario_kpi")),
        ##Dia da semana mais crítico-----
        bs4InfoBoxOutput(NS(id, "infracao_dia_kpi")),
        ##Mês mais crítico----
        bs4InfoBoxOutput(NS(id, "infracao_mes_kpi")),
      ),
      
      #Controle----
      ##Painel com filtros por localidade e ano----
      panel(fluidRow(
        column(
          1,
          #Filtro de Ano: Dados sobre infrações por anos
          selectInput(
            inputId = NS(id, "ano"),
            label = "Ano",
            choices = sort(unique(base_filtro[["ano"]]), decreasing = TRUE),
            width = "100px"
          )
        ), column(
          2,
          #Filtro de Localidade: Três Níveis(Estado, RI e Municípios do Pará)
          selectInput(
            inputId = NS(id, "localidade"),
            label = "Localidade",
            choices = list(
              "Pará" = unique(
                base_filtro %>% filter(nivel == "Estadual") %>% pull(localidade_infracao)
              ),
              "Regiões" = unique(
                base_filtro %>% filter(nivel == "Regional") %>% pull(localidade_infracao)
              ),
              "Municípios" = unique(
                base_filtro %>% filter(nivel == "Municipal") %>% pull(localidade_infracao)
              )
            ),
            selected = "Pará",
            width = "200px"
          )
          
        )
      ), fluidRow(column(
        6,
        ##Gráfico de linha - Horário mais recorrente de infrações----
        box(
          title = textOutput(NS(id, "titulo_infracao_horario_graf_linha")),
          status = "primary",
          collapsed = F,
          headerBorder = T,
          width = 12,
          withSpinner(
            echarts4rOutput(NS(id, "grafico_linha_hora_infracao"), height = "300px"),
            type = 8,
            color = "#3C8DBD",
            size = 0.5
          ),
          #Função de Carregamento
          footer =
            list(
              div(
                style = "display: flex; justify-content: space-between;",
                div(
                  tags$h6(
                    tags$b("Fonte:", style = 'font-family: sans-serif;'),
                    "Detran-PA"
                  ),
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
      ), column(
        6,
        ##Gráfico de Barras - Dia da semana mais crítico----
        box(
          title = textOutput(NS(id, "titulo_infracao_dia_graf_bar")),
          status = "primary",
          collapsed = F,
          headerBorder = T,
          width = 12,
          withSpinner(
            echarts4rOutput(NS(id, "infracao_dia_graf_bar"), height = "300px"),
            type = 8,
            color = "#3C8DBD",
            size = 0.5
          ),
          #Função de Carregamento
          footer =
            list(
              div(
                style = "display: flex; justify-content: space-between;",
                div(
                  tags$h6(
                    tags$b("Fonte:", style = 'font-family: sans-serif;'),
                    "Detran-PA"
                  ),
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
      ), )),
      fluidRow(
        ##Gráfico de Linha - Mês mais crítico----
        box(
          title = textOutput(NS(id, "titulo_infracao_mes_graf_linha")),
          status = "primary",
          collapsed = F,
          headerBorder = T,
          width = 12,
          withSpinner(
            echarts4rOutput(NS(id, "infracao_mes_graf_linha")),
            type = 8,
            color = "#3C8DBD",
            size = 0.5
          ),
          #Função de Carregamento
          footer =
            list(
              div(
                style = "display: flex; justify-content: space-between;",
                div(
                  tags$h6(
                    tags$b("Fonte:", style = 'font-family: sans-serif;'),
                    "Detran-PA"
                  ),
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
    tags$script(HTML(
      glue::glue(
        "
      setTimeout(function() {{
        var el1 = document.getElementById('{ns('icone_total_infracao')}');
        if (el1) el1.classList.remove('fa-beat');

        var el2 = document.getElementById('{ns('icone_veiculo_estado')}');
        if (el2) el2.classList.remove('fa-beat');

        var el3 = document.getElementById('{ns('icone_veiculo_fora_estado')}');
        if (el3) el3.classList.remove('fa-beat');
      }}, 3000);
    "
      )
    ))
  )
  
}

# Função do modulo servidor
mod_tempo_server <- function(id) {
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
    ##Horário mais recorrente de infrações----
    output$infracao_horario_kpi <- renderbs4InfoBox({
      # Infobox com ícone animado
      shinyjs::runjs(
        paste0(
          "
               setTimeout(function() {
               var el = document.getElementById('",
          NS(id, "icone_hora_infracao"),
          "');
               if (el) el.classList.remove('fa-beat');
               }, 3000);"
        )
      )
      #Trasnformação dos dados
      hora_infracao <- hora_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%  
        arrange(desc(valor)) %>% slice(1)
      # Objetos para KPI Bloco
      categoria <- hora_infracao %>% pull(categoria)
      valor <- hora_infracao %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      
      #Infobox
      bs4InfoBox(
        title = HTML(
          paste0(
            "<div style='position: relative;'>",
            "<b>Horário mais recorrente de infrações</b><br>",
            "<span style='font-size: 1.2rem; font-weight: 600;'>", categoria, "</span><br>",
            texto_nivel(),
            input$localidade,
            " - ",
            input$ano,
            "<i class='fas fa-circle-question' title='Soma de todas as infrações registradas na localidade' ",
            "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
            "</div>"
          )
        ),
        value = HTML(
          paste0(
            "<span style='font-size: 2em;'>",
            formatC(
              valor,
              format = "d",
              big.mark = ".",
              decimal.mark = ","
            ),
            "</span><span style='font-size: 1.5em'>",
            " ",
            label_ocorrencia,
            "</span>"
          )
        ),
        icon = icon(
          "car-crash",
          class = "fa-beat",
          id = NS(id, "icone_hora_infracao")
        ),
        color = "warning",
        fill = TRUE
      )
    })
    
    ##Dia da semana mais crítico-----
    output$infracao_dia_kpi   <- renderbs4InfoBox({
      # Infobox com ícone animado
      shinyjs::runjs(
        paste0(
          "
               setTimeout(function() {
               var el = document.getElementById('",
          NS(id, "icone_dia_infracao"),
          "');
               if (el) el.classList.remove('fa-beat');
               }, 3000);"
        )
      )
      #Trasnformação dos dados
      dia_infracao <- dia_semana_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>% 
        arrange(desc(valor)) %>% slice(1)
      # Objetos para KPI Bloco
      categoria <- dia_infracao %>% pull(categoria)
      valor <- dia_infracao %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      
      #Infobox
      bs4InfoBox(
        title = HTML(
          paste0(
            "<div style='position: relative;'>",
            "<b>Dia da semana mais crítico</b><br>",
            "<span style='font-size: 1.2rem; font-weight: 600;'>", categoria, "</span><br>",
            texto_nivel(),
            input$localidade,
            " - ",
            input$ano,
            "<i class='fas fa-circle-question' title='Soma de todas as infrações registradas na localidade' ",
            "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
            "</div>"
          )
        ),
        value = HTML(
          paste0(
            "<span style='font-size: 2em;'>",
            formatC(
              valor,
              format = "d",
              big.mark = ".",
              decimal.mark = ","
            ),
            "</span><span style='font-size: 1.5em'>",
            " ",
            label_ocorrencia,
            "</span>"
          )
        ),
        icon = icon(
          "car-crash",
          class = "fa-beat",
          id = NS(id, "icone_dia_infracao")
        ),
        color = "warning",
        fill = TRUE
      )
      
    })
    ##Mês mais crítico----
    output$infracao_mes_kpi <- renderbs4InfoBox({
      # Infobox com ícone animado
      shinyjs::runjs(
        paste0(
          "
               setTimeout(function() {
               var el = document.getElementById('",
          NS(id, "icone_mes_infracao"),
          "');
               if (el) el.classList.remove('fa-beat');
               }, 3000);"
        )
      )
      #Trasnformação dos dados
      hora_infracao <- mes_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>% 
        arrange(desc(valor)) %>% slice(1)
      # Objetos para KPI Bloco
      categoria <- hora_infracao %>% pull(categoria)
      valor <- hora_infracao %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      
      #Infobox
      bs4InfoBox(
        title = HTML(
          paste0(
            "<div style='position: relative;'>",
            "<b>Mês mais crítico</b><br>",
            "<span style='font-size: 1.2rem; font-weight: 600;'>", categoria, "</span><br>",
            texto_nivel(),
            input$localidade,
            " - ",
            input$ano,
            "<i class='fas fa-circle-question' title='Soma de todas as infrações registradas na localidade' ",
            "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
            "</div>"
          )
        ),
        value = HTML(
          paste0(
            "<span style='font-size: 2em;'>",
            formatC(
              valor,
              format = "d",
              big.mark = ".",
              decimal.mark = ","
            ),
            "</span><span style='font-size: 1.5em'>",
            " ",
            label_ocorrencia,
            "</span>"
          )
        ),
        icon = icon(
          "car-crash",
          class = "fa-beat",
          id = NS(id, "icone_mes_infracao")
        ),
        color = "warning",
        fill = TRUE
      )
      
      
    })
    #Graficos----
    ##Gráfico de linha - Horário mais recorrente de infrações----
    ###Título Dinâmico
    titulo_infracao_horario_graf_linha <- reactive({
      paste0("Frequência de Infrações por Hora - ", texto_nivel(), " ", input$localidade)
    })
    
    output$titulo_infracao_horario_graf_linha <- renderText({
      titulo_infracao_horario_graf_linha()
      
    })
    ###Gráfico de Linha
    output$grafico_linha_hora_infracao <-
      renderEcharts4r({
        hora_pa_ri_muni %>%
          filter(localidade_infracao == input$localidade,ano == input$ano) %>%
          e_chart(x = categoria) %>%
          e_area(
            serie = valor,
            color = "#3C8DBD",
            name = "Ocorrências",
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
            name = "Hora",
            splitLine = list(show = T),
            nameTextStyle = list(fontWeight = "bold", fontSize = 14)
          ) %>%
          e_y_axis(
            name = "N° Infrações",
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
          e_datazoom(toolbox = F, fillerColor = "#E5F5F9") %>%
          e_grid(show = T)
      })
    ##Gráfico de Barras - Dia da semana mais crítico----
    ###Título Dinâmico
    titulo_infracao_dia_graf_bar <- reactive({
      paste0("Frequência de Infrações por Dia da Semana - ",
             texto_nivel(),
             " ",
             input$localidade)
    })
    
    output$titulo_infracao_dia_graf_bar <- renderText({
      titulo_infracao_dia_graf_bar()
      
    })
    output$infracao_dia_graf_bar <- renderEcharts4r({
        dia_semana_pa_ri_muni %>% filter(localidade_infracao == input$localidade, ano == input$ano) %>%
          e_chart(x = categoria) %>%
          e_bar(
            serie = valor,
            color = "red",
            name = "Ocorrências",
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
            name = "Dia",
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
          # e_datazoom(toolbox = F, fillerColor = "#E5F5F9") %>%
          e_grid(show = T)
    })
    ##Gráfico de Linha - Mês mais crítico----
    ###Título Dinâmico
    titulo_infracao_mes_graf_linha <- reactive({
      paste0("Total de Infrações Registradas por Mês - ",
             texto_nivel(),
             " ",
             input$localidade)
    })
    
    output$titulo_infracao_mes_graf_linha <- renderText({
      titulo_infracao_mes_graf_linha()
      
    })
    ###Gráfico
    output$infracao_mes_graf_linha <- renderEcharts4r({
      mes_pa_ri_muni %>% filter(localidade_infracao == "Pará",ano == input$ano) %>%
        e_chart(x = categoria) %>%
        e_line(
          serie = valor,
          # color = "red",
          name = "Ocorrências",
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
        e_datazoom(toolbox = F, fillerColor = "#E5F5F9") %>%
        e_grid(show = T)
    })
  })
}
# Play do Módulo
ui = dashboardPage(header = dashboardHeader(),
                   sidebar = dashboardSidebar(),
                   body = dashboardBody(fluidPage(mod_tempo_ui("mod_tempo"))))

server <- function(input, output) {
  mod_tempo_Server("mod_tempo")
}

shinyApp(ui, server)
# Funções de módulo Tipo de Infração
# Função de UI
mod_tipo_infracao_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),  #USado para parar a animação dos ícones a cada reatidade dos filtros
  div(class = "navbar_dash",
      #Infobox----
      fluidRow(
        ##Total de Infrações (bloco selecionado)----
        bs4InfoBoxOutput(NS(id,"total_infracao_bloco_kpi"),width = 4),
        ##Gravidade de infrações mais comum Infrações----
        bs4InfoBoxOutput(NS(id,"infracao_gravidade_kpi"),width = 4),
        ##Tipo de Autuação Mais Comum----
        bs4InfoBoxOutput(NS(id,"infracao_autuacao_kpi"),width = 4)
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
                 ##Gráfico de Barras Horizontal - Infrações por Categoria----
                 box(
                   title = textOutput(NS(id, "titulo_infracao_categoria_graf_barra_h")),
                   status = "primary",
                   collapsed = F,
                   headerBorder = T,
                   width = 12,
                   withSpinner(
                     echarts4rOutput(NS(id, "infracao_categoria_graf_barra_h"),height = "300px"),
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
                     ))
          ),
          column(6,
                 ##Gráfico de Barras Gravidade das Infrações----
                 box(
                   title = textOutput(NS(id, "titulo_infracao_gravidade_graf_bar")),
                   status = "primary",
                   collapsed = F,
                   headerBorder = T,
                   width = 12,
                   withSpinner(
                     echarts4rOutput(NS(id, "infracao_gravidade_graf_bar"),height = "300px"),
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
          
        ),
        fluidRow(
          column(6,
                 ##Gráfico de Setor Autuação das Infrações----
                 box(
                   title = textOutput(NS(id, "titulo_infracao_autuacao_graf_setor")),
                   status = "primary",
                   collapsed = F,
                   headerBorder = T,
                   width = 12,
                   withSpinner(
                     echarts4rOutput(NS(id, "infracao_autuacao_graf_setor"),height = "300px"),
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
          column(6,
                 ##Gráfico de Barras Situação das Infrações----
                 box(
                   title = textOutput(NS(id, "titulo_infracao_situacao_graf_bar")),
                   status = "primary",
                   collapsed = F,
                   headerBorder = T,
                   width = 12,
                   withSpinner(
                     echarts4rOutput(NS(id, "infracao_situacao_graf_bar"),height = "300px"),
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
        ##Tabela Detalhada Categoria de Infrações, Artigo, texo resumido da lei e quantidade----     
        box(
            title = textOutput(NS(id, "titulo_tabela_detalhada")),
            status = "primary",
            collapsed = F,
            headerBorder = T,
            width = 12,
            #Select Categoria
            selectInput(
              inputId = NS(id, "categoria"),
              label = "Categoria de Infrações",
              choices = sort(unique(bloco_infracoes_artigo_pa_ri_muni[["categoria_01"]]), decreasing = TRUE), 
              width = "200px"
            ),
            withSpinner(
              reactableOutput(NS(id, "infracao_tabela_detalhada")),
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
mod_tipo_infracao_server <- function(id) {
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
    ##Total de Infrações (bloco selecionado)----	
    output$total_infracao_bloco_kpi <- renderbs4InfoBox({
      # Ícone animado temporário
      shinyjs::runjs(paste0("
           setTimeout(function() {
           var el = document.getElementById('", NS(id, "icone_bloco_infracao"), "');
           if (el) el.classList.remove('fa-beat');
           }, 3000);"))  
      
      # Dados
      ano_local_bloco_valor <- bloco_infracoes_pa_ri_muni %>% 
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        arrange(desc(valor)) %>% 
        slice(1)
      
      # Objetos para KPI Bloco
      categoria <- ano_local_bloco_valor %>% pull(categoria)
      valor <- ano_local_bloco_valor %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      # InfoBox
      bs4InfoBox(
        title = HTML(paste0(
          "<div style='position: relative;'>",
          "<b>Bloco de infrações mais frequente</b><br>",
          "<span style='font-size: 1.2rem; font-weight: 600; color: #336;'>", categoria, "</span><br>",
          texto_nivel(), input$localidade, " - ", input$ano,
          "<i class='fas fa-circle-question' title='Blocos formados por semelhança entre artigos do CTB' ",
          "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
          "</div>"
        )),
        value = HTML(paste0(
          "<span style='font-size: 2em;'>", 
          formatC(valor, format = "d", big.mark = ".", decimal.mark = ","), 
          "</span><span style='font-size: 1.5em'>"," ", label_ocorrencia, "</span>"
        )),
        icon = icon("car-crash", class = "fa-beat", id = NS(id, "icone_bloco_infracao")),
        color = "warning",
        fill = TRUE
      )
    })
    ##Gravidade de infrações mais comum Infrações----
    output$infracao_gravidade_kpi   <- renderbs4InfoBox({
      # Ícone animado temporário
      shinyjs::runjs(paste0("
           setTimeout(function() {
           var el = document.getElementById('", NS(id, "icone_gravidade_infracao"), "');
           if (el) el.classList.remove('fa-beat');
           }, 3000);"))  
      
      # Dados
      ano_local_gravidade_valor <- gravidade_pa_ri_muni %>% 
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        arrange(desc(valor)) %>% 
        slice(1)
      
      # Objetos para KPI Bloco
      categoria <- ano_local_gravidade_valor %>% pull(categoria)
      valor <- ano_local_gravidade_valor %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      # InfoBox
      bs4InfoBox(
        title = HTML(paste0(
          "<div style='position: relative;'>",
          "<b>Tipo de Gravidade Predominante</b><br>",
          "<span style='font-size: 1.2rem; font-weight: 600;'>", categoria, "</span><br>",
          texto_nivel(), input$localidade, " - ", input$ano,
          "<i class='fas fa-circle-question' title='Gravidade de infrações mais frequente' ",
          "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
          "</div>"
        )),
        value = HTML(paste0(
          "<span style='font-size: 2em;'>", 
          formatC(valor, format = "d", big.mark = ".", decimal.mark = ","), 
          "</span><span style='font-size: 1.5em'>"," ", label_ocorrencia, "</span>"
        )),
        icon = icon("exclamation-circle", class = "fa-beat", id = NS(id, "icone_gravidade_infracao")),
        color = "fuchsia",
        fill = TRUE
      )
      
    })
    ##Tipo de Autuação Mais Comum--------
    output$infracao_autuacao_kpi   <- renderbs4InfoBox({
      # Ícone animado temporário
      shinyjs::runjs(paste0("
           setTimeout(function() {
           var el = document.getElementById('", NS(id, "icone_autuacao_infracao"), "');
           if (el) el.classList.remove('fa-beat');
           }, 3000);"))  
      
      # Dados
      ano_local_autuacao_valor <- tipo_auto_infracao_pa_ri_muni %>% 
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        arrange(desc(valor)) %>% 
        slice(1)
      
      # Objetos para KPI Bloco
      categoria <- ano_local_autuacao_valor %>% pull(categoria)
      valor <- ano_local_autuacao_valor %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      # InfoBox
      bs4InfoBox(
        title = HTML(paste0(
          "<div style='position: relative;'>",
          "<b>Tipo de Autuação Mais Comum</b><br>",
          "<span style='font-size: 1.2rem; font-weight: 600;'>", categoria, "</span><br>",
          texto_nivel(), input$localidade, " - ", input$ano,
          "<i class='fas fa-circle-question' title='Gravidade infrações mais frequente' ",
          "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
          "</div>"
        )),
        value = HTML(paste0(
          "<span style='font-size: 2em;'>", 
          formatC(valor, format = "d", big.mark = ".", decimal.mark = ","), 
          "</span><span style='font-size: 1.5em'>"," ", label_ocorrencia, "</span>"
        )),
        icon = icon("clipboard", class = "fa-beat", id = NS(id, "icone_autuacao_infracao")),
        color = "indigo",
        fill = TRUE
      )
      
    })
    #Graficos----
    ##Gráfico de Barras Horizontal - Infrações por Categoria----
    ###Título Dinâmico
    titulo_infracao_categoria_graf_barra_h <- reactive({
      paste0(
        "Infrações por Categoria - ",texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_infracao_categoria_graf_barra_h <- renderText({
      titulo_infracao_categoria_graf_barra_h() 
    
    })
   
    output$infracao_categoria_graf_barra_h <- 
      renderEcharts4r({
      bloco_infracoes_pa_ri_muni %>% 
          filter(localidade_infracao == input$localidade, valor > 0,
                 ano == input$ano) %>% arrange(valor) %>% 
        e_chart(x = categoria) %>%
        e_bar(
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
          # name = "Categorias",
          # nameLocation = "middle",
          splitLine = list(show = T),
          nameTextStyle = 
            list(fontWeight = "bold", 
                 fontSize = 14)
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
        e_grid(show = T,containLabel = T)
    })
    ##Gráfico de Barras Gravidade das Infrações----
    ###Título Dinâmico
    titulo_infracao_gravidade_graf_bar <- reactive({
      paste0(
        "Gravidade das Infrações - ",texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_infracao_gravidade_graf_bar <- renderText({
      titulo_infracao_gravidade_graf_bar() 
      
    })
    
    output$infracao_gravidade_graf_bar <- 
      renderEcharts4r({
        gravidade_pa_ri_muni %>% 
          filter(localidade_infracao == input$localidade,
                 ano == input$ano) %>% arrange(valor) %>% 
          e_chart(x = categoria) %>%
          e_bar(
            serie = valor,
            color = "red",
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
            # name = "Categorias",
            # nameLocation = "middle",
            splitLine = list(show = T),
            nameTextStyle = 
              list(fontWeight = "bold", 
                   fontSize = 14)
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
          # e_datazoom(toolbox = F,  fillerColor = "#E5F5F9") %>%
          e_grid(show = T,containLabel = T)
        
    })
  ##Gráfico de Setor Autuação das Infrações----
    ###Título Dinâmico
    titulo_infracao_autuacao_graf_setor <- reactive({
      paste0(
        "Tipo de Atuação das Infrações - ",texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_infracao_autuacao_graf_setor <- renderText({
      titulo_infracao_autuacao_graf_setor() 
      
    })
    output$infracao_autuacao_graf_setor <- renderEcharts4r({
      tipo_auto_infracao_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        mutate(percentual = (valor / sum(valor, na.rm = TRUE)) * 100) %>%
        e_charts(x = categoria) %>%
        e_pie(serie = valor,
              selectedMode = TRUE,
              cursor = "pointer") %>%
        e_tooltip(
          trigger = "item",
          formatter = htmlwidgets::JS(
            "
      function(params) {
        var valor = params.data.value.toLocaleString('pt-BR');
        var percentual = params.percent.toFixed(2).replace('.', ',');
        return '<b>' + params.name + '</b>' + ' : ' + valor + ' (' + percentual + '%)';
      }
    "
          )
        )
      
    })
    ##Gráfico de Barras Situação das Infrações----
    titulo_infracao_situacao_graf_bar <- reactive({
      paste0(
        "Situação das Infrações - ",texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_infracao_situacao_graf_bar <- renderText({
      titulo_infracao_situacao_graf_bar() 
      
    })
    
    output$infracao_situacao_graf_bar <- 
      renderEcharts4r({
        situacao_infracoes_pa_ri_muni %>% 
          filter(localidade_infracao == input$localidade,
                 ano == input$ano) %>% arrange(valor) %>% 
          e_chart(x = categoria) %>%
          e_bar(
            serie = valor,
            color = "#3C8D4D",
            name = "Quantidade",
            legend = F,
            symbol = "roundRect",
            symbolSize = 6,
            legendHoverLink = T,
            itemStyle = list (barBorderRadius =  5)
          ) %>%  
          e_flip_coords() %>% 
          e_tooltip(
            trigger = "axis",
            axisPointer = list(type = 'shadow'),
            formatter = htmlwidgets::JS("
    function(params) {
      var nome = params[0].name;
      var valor = params[0].value;

      // Se for array, pega o número (posição 0)
      if (Array.isArray(valor)) {
        valor = valor[0];
      }

      // Força conversão para número e formata PT-BR
      valor = Number(valor).toLocaleString('pt-BR');

      return '<b>' + nome + '</b><br/>' +
             '<span style=\"display:inline-block;margin-right:5px;border-radius:10px;width:10px;height:10px;background-color:' + 
             params[0].color + ';\"></span>' +
             'Quantidade: ' + valor;
    }
  ")
          ) %>% 
          e_x_axis(
            axisLabel = list(show = T, fontSize = 11),
            splitLine = list(show = T),
            # name = "Categorias",
            # nameLocation = "middle",
            splitLine = list(show = T),
            nameTextStyle = 
              list(fontWeight = "bold", 
                   fontSize = 14)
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
          # e_datazoom(toolbox = F,  fillerColor = "#E5F5F9") %>%
          e_grid(show = T,containLabel = T)
        
      })
    ##Tabela Detalhada Categoria de Infrações, Artigo, texo resumido da lei e quantidade----
    ##Título Dinâmico
    titulo_tabela_detalhada <- reactive({
      paste0(
        "Situação das Infrações - ",texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_tabela_detalhada <- renderText({
      titulo_tabela_detalhada() 
      
    })
    ##Tabela
    output$infracao_tabela_detalhada <- renderReactable({
      
      
      bloco_infracoes_artigo_pa_ri_muni %>% 
        filter(
          ano == input$ano,
          localidade_infracao == input$localidade,
          categoria_01 == input$categoria
        ) %>%
        select(ano,
               categoria_01,
               categoria_02,
               categoria_03,
               categoria_04,
               valor) %>% arrange(desc(valor)) %>% 
        reactable(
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
  body = dashboardBody(fluidPage(mod_tipo_infracao_ui("mod_tipo_infracao"))))

server <- function(input, output) {
  mod_tipo_infracao_Server("mod_tipo_infracao")
}

shinyApp(ui, server)
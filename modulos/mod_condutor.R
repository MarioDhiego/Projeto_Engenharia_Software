# Funções de módulo de Perfil do Condutor
# Função de UI
mod_condutor_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),
    #USado para parar a animação dos ícones a cada reatidade dos filtros
    div(
      class = "navbar_dash",
      #Infobox----
      fluidRow(
        ##Sexo predominante e veículo mais autuado----
        bs4InfoBoxOutput(NS(id, "infracao_sexo_tipo_veículo_kpi"), width = 4),
        ##Sexo predominante e Categoria de Infração----
        bs4InfoBoxOutput(NS(id, "infracao_sexo_tipo_infracao_kpi"), width = 4),
        ##Sexo Predominante e Gravidade de infração mais comum----
        bs4InfoBoxOutput(NS(id, "infracao_sexo_gravidade_kpi"), width = 4)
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
        ##Gráfico de Barras Horizontal - Total de infrações por por sexo e tipo de Veículo----
        box(
          title = textOutput(NS(
            id, "titulo_total_infracao_sexo_tipo_veiculo_graf_bar_h"
          )),
          status = "primary",
          collapsed = F,
          headerBorder = T,
          width = 12,
          withSpinner(
            echarts4rOutput(NS(
              id, "total_infracao_sexo_tipo_veiculo_graf_bar_h"), height = "400px"),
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
      ), 
      column(
        6,
        ##Gráfico de Barras Horizontal - Total de infrações por por sexo e Gravidade de Infração----
        box(
          title = textOutput(NS(id, "titulo_infracao_sexo_gravidade_graf_bar_h")),
          status = "primary",
          collapsed = F,
          headerBorder = T,
          width = 12,
          withSpinner(
            echarts4rOutput(NS(id, "infracao_sexo_gravidade_graf_bar_h"), height = "400px"),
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
      ))),
      fluidRow(
        column(6,
               ##Gráfico de Barras Horizontal - Total de infrações por por sexo e Tipo de Infração----
               box(
                 title = textOutput(NS(id, "titulo_sexo_categoria_infracao_graf_bar_h")),
                 status = "primary",
                 collapsed = F,
                 headerBorder = T,
                 width = 12,
                 withSpinner(
                   echarts4rOutput(NS(id,"infracao_sexo_categoria_infracao_graf_bar_h"), height = "400px"),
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
               ),
        column(6,
               ##Gráfico de Setor - Total de infrações por Sexo----
               box(
                 title = textOutput(NS(id, "titulo_infracao_sexo_graf_setor")),
                 status = "primary",
                 collapsed = F,
                 headerBorder = T,
                 width = 12,
                 withSpinner(
                   echarts4rOutput(NS(id, "infracao_sexo_graf_setor"), height = "400px"),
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
      fluidRow(
        ##Gráfico de linha - Evolução do total de infrações por Sexo----
        box(
          title = textOutput(NS(id, "titulo_infracao_graf_linha")),
          status = "primary",
          collapsed = F,
          headerBorder = T,
          width = 12,
          withSpinner(
            echarts4rOutput(NS(id, "total_infracao_sexo_graf_linha"), height = "400px"),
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
mod_condutor_server <- function(id) {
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
    ##Sexo predominante e veículo mais autuado----
    output$infracao_sexo_tipo_veículo_kpi <- renderbs4InfoBox({
      # Ícone animado temporário
      shinyjs::runjs(
        paste0(
          "
           setTimeout(function() {
           var el = document.getElementById('",
          NS(id, "icone_veiculo_infracao"),
          "');
           if (el) el.classList.remove('fa-beat');
           }, 3000);"
        )
      )
      
      # Dados
      ano_local_sexo_veiculo_valor <- sexo_x_tipo_veiculo__pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        arrange(desc(valor)) %>%
        slice(1)
      
      # Objetos para KPI Bloco
      categoria_sexo <- ano_local_sexo_veiculo_valor %>% pull(categoria_sexo)
      categoria_veiculo <- ano_local_sexo_veiculo_valor %>% pull(categoria_tipo_veiculo)
      valor <- ano_local_sexo_veiculo_valor %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      # InfoBox
      bs4InfoBox(
        title = HTML(
          paste0(
            "<div style='position: relative;'>",
            "<b>Infrator por sexo e tipo de Veículo</b><br>",
            "<span style='font-size: 1.2rem; font-weight: 600; color: #336;'>",
            categoria_sexo,
            " - ",
            categoria_veiculo,
            "</span><br>",
            texto_nivel(),
            input$localidade,
            " - ",
            input$ano,
            "<i class='fas fa-circle-question' title='Exibe o sexo com maior número de infrações no período/local selecionados e, para esse sexo, o tipo de veículo mais recorrente.' ",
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
          id = NS(id, "icone_veiculo_infracao")
        ),
        color = "warning",
        fill = TRUE
      )
    })
    ##Sexo predominante e Categoria de Infração----
    output$infracao_sexo_tipo_infracao_kpi <- renderbs4InfoBox({
      
      # Ícone animado temporário
      shinyjs::runjs(
        paste0(
          "
           setTimeout(function() {
           var el = document.getElementById('",
          NS(id, "icone_categoria_infracao"),
          "');
           if (el) el.classList.remove('fa-beat');
           }, 3000);"
        )
      )
      
      # Dados
      ano_local_sexo_infracao_valor <- sexo_x_tipo_infracao_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        arrange(desc(valor)) %>%
        slice(1)
      
      # Objetos para KPI Bloco
      categoria_sexo <- ano_local_sexo_infracao_valor %>% pull(categoria_sexo)
      categoria_veiculo <- ano_local_sexo_infracao_valor %>% pull(categoria_tipo_infracao)
      valor <- ano_local_sexo_infracao_valor %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      # InfoBox
      bs4InfoBox(
        title = HTML(
          paste0(
            "<div style='position: relative;'>",
            "<b>Infrator por sexo e Categoria de Infração</b><br>",
            "<span style='font-size: 1.2rem; font-weight: 600; color: #336;'>",
            categoria_sexo,
            " - ",
            categoria_veiculo,
            "</span><br>",
            texto_nivel(),
            input$localidade,
            " - ",
            input$ano,
            "<i class='fas fa-circle-question' title='Exibe o sexo com maior número de infrações no período/local selecionados e, para esse sexo, o tipo de veículo mais recorrente.' ",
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
          "traffic-light",
          class = "fa-beat",
          id = NS(id, "icone_categoria_infracao")
        ),
        color = "lightblue",
        fill = TRUE
      )
      
    })
    ##Sexo Predominante e Gravidade de infração----
    output$infracao_sexo_gravidade_kpi   <- renderbs4InfoBox({
      # Ícone animado temporário
      shinyjs::runjs(
        paste0(
          "
           setTimeout(function() {
           var el = document.getElementById('",
          NS(id, "icone_gravidade_infracao"),
          "');
           if (el) el.classList.remove('fa-beat');
           }, 3000);"
        )
      )
      
      # Dados
      ano_local_gravidade_valor <- sexo_x_gravidade_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        arrange(desc(valor)) %>%
        slice(1)
      
      # Objetos para KPI Bloco
      categoria_01 <- ano_local_gravidade_valor %>% pull(categoria_sexo)
      categoria_02 <- ano_local_gravidade_valor %>% pull(categoria_gravidade)
      valor <- ano_local_gravidade_valor %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      # InfoBox
      bs4InfoBox(
        title = HTML(
          paste0(
            "<div style='position: relative;'>",
            "<b>Infrator por Sexo e Gravidade de infração</b><br>",
            "<span style='font-size: 1.2rem; font-weight: 600;'>",
            categoria_01,
            " - ",
            categoria_02,
            "</span><br>",
            texto_nivel(),
            input$localidade,
            " - ",
            input$ano,
            "<i class='fas fa-circle-question' title='Gravidade infrações mais frequente' ",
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
          "exclamation-triangle",
          class = "fa-beat",
          id = NS(id, "icone_gravidade_infracao")
        ),
        color = "indigo",
        fill = TRUE
      )
      
    })
    #Graficos----
    ##Gráfico de Barras Horizontal - Total de infrações por por sexo e tipo de Veículo----
    ###Título Dinâmico
    titulo_total_infracao_sexo_tipo_veiculo_graf_bar_h <- reactive({
      paste0(
        "Total de infrações por Sexo e Tipo de Veículo - ",
        texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_total_infracao_sexo_tipo_veiculo_graf_bar_h <- renderText({
      titulo_total_infracao_sexo_tipo_veiculo_graf_bar_h()
      
    })
    
    output$total_infracao_sexo_tipo_veiculo_graf_bar_h <-
      renderEcharts4r({
        masculino <- sexo_x_tipo_veiculo__pa_ri_muni %>% filter(
          localidade_infracao == input$localidade,
          categoria_sexo == "Masculino",
          valor > 0,
          ano == input$ano
        ) %>% arrange(valor)
        feminino <- sexo_x_tipo_veiculo__pa_ri_muni %>% filter(
          localidade_infracao == input$localidade,
          categoria_sexo == "Feminino",
          valor > 0,
          ano == input$ano
        ) %>% arrange(valor)
        
        masculino %>% 
        e_chart(x = categoria_tipo_veiculo) %>%
          e_bar(
            serie = valor,
            color = "#3C8DBD",
            name = "Masculino",
            legend = F,
            symbol = "roundRect",
            symbolSize = 6,
            legendHoverLink = T,
            itemStyle = list (barBorderRadius =  5)
          ) %>%
        
          e_data(feminino, categoria_tipo_veiculo) %>%
          e_bar(
            serie = valor,
            color = "pink",
            name = "Feminino",
            legend = F,
            symbol = "roundRect",
            symbolSize = 6,
            legendHoverLink = T,
            itemStyle = list (barBorderRadius =  5)
          ) %>% 
          
          e_flip_coords() %>%
          e_tooltip(
            trigger = "axis",
            axisPointer = list(type = "shadow"),
            formatter = htmlwidgets::JS("
    function(params) {
      var nome = params[0] ? params[0].name : '';
      var tooltip = '<b>' + nome + '</b><br/>';

      // 1) calcula o total dos valores
      var total = 0;
      params.forEach(function(p) {
        var raw = Array.isArray(p.value) ? p.value[0] :
                  (p.value && p.value.value !== undefined ? p.value.value : p.value);
        var n = (typeof raw === 'string')
          ? Number(raw.replace(/\\./g, '').replace(',', '.'))
          : Number(raw);
        if (isFinite(n)) total += n;
      });

      // 2) monta cada linha com valor formatado + percentual
      params.forEach(function(p) {
        var raw = Array.isArray(p.value) ? p.value[0] :
                  (p.value && p.value.value !== undefined ? p.value.value : p.value);
        var n = (typeof raw === 'string')
          ? Number(raw.replace(/\\./g, '').replace(',', '.'))
          : Number(raw);
        if (!isFinite(n)) n = 0;

        var valorFmt = n.toLocaleString('pt-BR', {
          minimumFractionDigits: 0,
          maximumFractionDigits: 0
        });

        var percFmt = total > 0 
          ? (n / total * 100).toFixed(1).replace('.', ',') + '%'
          : '0%';

        tooltip += '<span style=\"display:inline-block;margin-right:5px;border-radius:10px;width:10px;height:10px;background-color:' +
                   p.color + ';\"></span>' +
                   (p.seriesName || '') + ': ' + valorFmt + ' (' + percFmt + ')<br/>';
      });

      return tooltip;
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
              list(fontWeight = "bold", fontSize = 14)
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
          e_datazoom(
            y_index = 0,
            toolbox = F,
            fillerColor = "#E5F5F9",
            start = 73
          ) %>%
          e_grid(show = T, containLabel = T)
      })
    ##Gráfico de Barras Horizontal - Total de infrações por Sexo e Gravidade de Infração----
    ###Título Dinâmico
    titulo_infracao_sexo_gravidade_graf_bar_h <- reactive({
      paste0("Total de infrações por Sexo e Gravidade de Infração - ",
             texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_infracao_sexo_gravidade_graf_bar_h <- renderText({
      titulo_infracao_sexo_gravidade_graf_bar_h()
      
    })
    
    output$infracao_sexo_gravidade_graf_bar_h <-
      renderEcharts4r({
        masculino <- sexo_x_gravidade_pa_ri_muni %>% filter(
          localidade_infracao == input$localidade,
          categoria_sexo == "Masculino",
          valor > 0,
          ano == input$ano
        ) %>% arrange(valor)
        
        feminino <- sexo_x_gravidade_pa_ri_muni %>% filter(
          localidade_infracao == input$localidade,
          categoria_sexo == "Feminino",
          valor > 0,
          ano == input$ano
        ) %>% arrange(valor)
        
        masculino %>% 
          e_chart(x = categoria_gravidade) %>%
          e_bar(
            serie = valor,
            color = "#3C8DBD",
            name = "Masculino",
            legend = F,
            symbol = "roundRect",
            symbolSize = 6,
            legendHoverLink = T,
            itemStyle = list (barBorderRadius =  5)
          ) %>%
          
          e_data(feminino, categoria_gravidade) %>%
          e_bar(
            serie = valor,
            color = "pink",
            name = "Feminino",
            legend = F,
            symbol = "roundRect",
            symbolSize = 6,
            legendHoverLink = T,
            itemStyle = list (barBorderRadius =  5)
          ) %>% 
          
          e_flip_coords() %>%

          e_tooltip(
            trigger = "axis",
            axisPointer = list(type = "shadow"),
            formatter = htmlwidgets::JS("
    function(params) {
      var list = Array.isArray(params) ? params : [params];
      var nome = (list[0] && (list[0].axisValueLabel || list[0].name)) ? (list[0].axisValueLabel || list[0].name) : '';
      var tooltip = '<b>' + nome + '</b><br/>';

      // 1) calcula o total dos valores
      var total = 0;
      list.forEach(function(p) {
        var raw = Array.isArray(p.value) ? p.value[0] :
                  (p.value && p.value.value !== undefined ? p.value.value : p.value);
        var n = (typeof raw === 'string')
          ? Number(raw.replace(/\\u00A0/g,'').replace(/\\./g, '').replace(',', '.'))
          : Number(raw);
        if (isFinite(n)) total += n;
      });

      // 2) monta cada linha com valor formatado + percentual
      list.forEach(function(p) {
        var raw = Array.isArray(p.value) ? p.value[0] :
                  (p.value && p.value.value !== undefined ? p.value.value : p.value);
        var n = (typeof raw === 'string')
          ? Number(raw.replace(/\\u00A0/g,'').replace(/\\./g, '').replace(',', '.'))
          : Number(raw);
        if (!isFinite(n)) n = 0;

        var valorFmt = n.toLocaleString('pt-BR', {
          minimumFractionDigits: 0,
          maximumFractionDigits: 0
        });

        var percFmt = total > 0
          ? (n / total * 100).toFixed(1).replace('.', ',') + '%'
          : '0%';

        tooltip += '<span style=\"display:inline-block;margin-right:5px;border-radius:10px;width:10px;height:10px;background-color:' +
                   (p.color || '#888') + ';\"></span>' +
                   (p.seriesName || '') + ': ' + valorFmt + ' (' + percFmt + ')<br/>';
      });

      return tooltip;
    }
           ")
          ) %>% 
          e_x_axis(
            axisLabel = list(show = T, fontSize = 11),
            splitLine = list(show = T),
            splitLine = list(show = T),
            nameTextStyle =
              list(fontWeight = "bold", fontSize = 14)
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
          e_datazoom(
            y_index = 0,
            toolbox = F,
            fillerColor = "#E5F5F9",
            start = 49
          ) %>%
          e_grid(show = T, containLabel = T)
      })
    ##Gráfico de Barras Horizontal - Total de infrações por por sexo e Tipo de Infração----
    ###Título Dinâmico
    titulo_sexo_categoria_infracao_graf_bar_h <- reactive({
      paste0(
        "Total de infrações por Sexo e Tipo de Veículo - ",
        texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_sexo_categoria_infracao_graf_bar_h <- renderText({
      titulo_sexo_categoria_infracao_graf_bar_h()
      
    })
    
    output$infracao_sexo_categoria_infracao_graf_bar_h <-
      renderEcharts4r({
        masculino <- sexo_x_tipo_infracao_pa_ri_muni %>% filter(
          localidade_infracao == input$localidade,
          categoria_sexo == "Masculino",
          valor > 0,
          ano == input$ano
        ) %>% arrange(valor)
        feminino <- sexo_x_tipo_infracao_pa_ri_muni %>% filter(
          localidade_infracao == input$localidade,
          categoria_sexo == "Feminino",
          valor > 0,
          ano == input$ano
        ) %>% arrange(valor)
        masculino %>% 
          e_chart(x = categoria_tipo_infracao) %>%
          e_bar(
            serie = valor,
            color = "#3C8DBD",
            name = "Masculino",
            legend = F,
            symbol = "roundRect",
            symbolSize = 6,
            legendHoverLink = T,
            itemStyle = list (barBorderRadius =  5)
          ) %>%
          
          e_data(feminino, categoria_tipo_infracao) %>%
          e_bar(
            serie = valor,
            color = "pink",
            name = "Feminino",
            legend = F,
            symbol = "roundRect",
            symbolSize = 6,
            legendHoverLink = T,
            itemStyle = list (barBorderRadius =  5)
          ) %>% 
          
          e_flip_coords() %>%
          e_tooltip(
            trigger = "axis",
            axisPointer = list(type = "shadow"),
            formatter = htmlwidgets::JS("
    function(params) {
      var nome = params[0] ? params[0].name : '';
      var tooltip = '<b>' + nome + '</b><br/>';

      // 1) calcula o total dos valores
      var total = 0;
      params.forEach(function(p) {
        var raw = Array.isArray(p.value) ? p.value[0] :
                  (p.value && p.value.value !== undefined ? p.value.value : p.value);
        var n = (typeof raw === 'string')
          ? Number(raw.replace(/\\./g, '').replace(',', '.'))
          : Number(raw);
        if (isFinite(n)) total += n;
      });

      // 2) monta cada linha com valor formatado + percentual
      params.forEach(function(p) {
        var raw = Array.isArray(p.value) ? p.value[0] :
                  (p.value && p.value.value !== undefined ? p.value.value : p.value);
        var n = (typeof raw === 'string')
          ? Number(raw.replace(/\\./g, '').replace(',', '.'))
          : Number(raw);
        if (!isFinite(n)) n = 0;

        var valorFmt = n.toLocaleString('pt-BR', {
          minimumFractionDigits: 0,
          maximumFractionDigits: 0
        });

        var percFmt = total > 0 
          ? (n / total * 100).toFixed(1).replace('.', ',') + '%'
          : '0%';

        tooltip += '<span style=\"display:inline-block;margin-right:5px;border-radius:10px;width:10px;height:10px;background-color:' +
                   p.color + ';\"></span>' +
                   (p.seriesName || '') + ': ' + valorFmt + ' (' + percFmt + ')<br/>';
      });

      return tooltip;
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
              list(fontWeight = "bold", fontSize = 14)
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
          e_datazoom(
            y_index = 0,
            toolbox = F,
            fillerColor = "#E5F5F9",
            start = 83
          ) %>%
          e_grid(show = T, containLabel = T)
      })
    ##Gráfico de Setor - Total de infrações por Sexo----
    titulo_infracao_sexo_graf_setor <- reactive({
      paste0(
        "Total de Infrações por Sexo - ",
        texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_infracao_sexo_graf_setor <- renderText({
      titulo_infracao_sexo_graf_setor()
      
    })
    output$infracao_sexo_graf_setor <- renderEcharts4r({
      tipo_condutor_sexo_pa_ri_muni %>% 
        filter(localidade_infracao == input$localidade, ano == input$ano) %>% 
        e_charts(x = categoria) %>%
        e_pie(serie = valor, radius = c("30%", "70%")) %>%
        e_labels(
          position = "right",
          fontWeight = "bold",
          fontSize = 16
        ) %>%
        e_flip_coords() %>%
        # e_color(c("blue","green")) %>%
        e_tooltip(
          trigger = "item", 
          formatter = htmlwidgets::JS("
          function(params) {
            var valor = params.data.value.toLocaleString('pt-BR');
            var percentual = params.percent.toFixed(2).replace('.', ',');
            return '<b>' + params.name + '</b>' + ' : ' + valor + ' (' + percentual + '%)';
          }
        ")
        ) %>%
        e_legend(
          orient = "horizontal",
          bottom = "0%",
          left = "center",
          textStyle = list(
            fontSize = 16,
            fontWeight = "bold"
          )
        )
    })
    ##Gráfico de linha - Evolução do total de infrações por Sexo----
    titulo_infracao_graf_linha <- reactive({
      paste0(
        "Evolução do Total de Infrações por Sexo - ",
        texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_infracao_graf_linha <- renderText({
      titulo_infracao_graf_linha()
      
    })
    output$total_infracao_sexo_graf_linha <- renderEcharts4r({
        tipo_condutor_sexo_pa_ri_muni %>% filter(localidade_infracao == input$localidade) %>%
        pivot_wider(names_from = categoria, values_from = valor) %>%
        e_chart(x = ano) %>%
        e_line(
          serie = Masculino,
          # color = "#3C8DBD",
          name = "Masculino",
          legend = T,
          symbol = "roundRect",
          symbolSize = 6,
          legendHoverLink = T,
          itemStyle = list (barBorderRadius =  5)
        ) %>%
        e_line(
          serie = Feminino,
          # color = "#91cc75",
          name = "Feminino",
          legend = T,
          symbol = "roundRect",
          symbolSize = 6,
          legendHoverLink = T,
          itemStyle = list (barBorderRadius =  5)
        ) %>%
        e_line(
          serie = `Não Informado`,
          # color = "#91cc75",
          name = "Não Informado",
          legend = T,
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
          name = "População",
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
  })
}
# Play do Módulo
ui = dashboardPage(header = dashboardHeader(),
                   sidebar = dashboardSidebar(),
                   body = dashboardBody(fluidPage(mod_condutor_ui("mod_condutor"))))

server <- function(input, output) {
  mod_condutor_Server("mod_condutor")
}

shinyApp(ui, server)
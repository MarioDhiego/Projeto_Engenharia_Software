# Funções de módulo tipo de Veículo Infrator----
# Função de UI
mod_tipo_veiculo_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),
    #USado para parar a animação dos ícones a cada reatidade dos filtros
    div(
      class = "navbar_dash",
      #Infobox----
      fluidRow(
        ##Tipo de veículo com o maior número absoluto de infrações----
        bs4InfoBoxOutput(NS(id, "total_infracao_tipo_veículo_kpi"), width = 4),
        ##Percentual que esse tipo de veículo representa em relação ao total de infrações----
        bs4InfoBoxOutput(NS(id, "infracao_tipo_veiculo_percentual_kpi"), width = 4),
        ##Fluxo predominante do tipo mais autuado----
        bs4InfoBoxOutput(NS(id, "predomiancia_fluxo_tipo_veiculo_kpi"), width = 4)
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
        ##Gráfico de Barras Horizontal - Total de infrações por tipo de Veículo----
        box(
          title = textOutput(NS(id, "titulo_total_infracao_tipo_veiculo_grf_bar_h")),
          status = "primary",
          collapsed = F,
          headerBorder = T,
          width = 12,
          withSpinner(
            echarts4rOutput(NS(id, "total_infracao_tipo_veiculo_grf_bar_h"), height = "400px"),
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
        ##Gráfico de Barras Empilhadas Infrações por Tipo de veículos e fluxo.----
        box(
          title = textOutput(NS(id, "titulo_infracao_tipo_veiculo_fluxo_graf_bar_emp")),
          status = "primary",
          collapsed = F,
          headerBorder = T,
          width = 12,
          withSpinner(
            echarts4rOutput(NS(id, "gravidade_infracao"), height = "400px"),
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
        ##Tabela Tipo de Veículo infrator, Fluxo, quantidade e Percentual----
        box(
          title = textOutput(NS(id, "titulo_infracao_tipo_veiculo_fluxo_tabela")),
          status = "primary",
          collapsed = F,
          headerBorder = T,
          width = 12,
          withSpinner(
            reactableOutput(NS(id, "infracao_tipo_veiculo_fluxo_tabela")),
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
mod_tipo_veiculo_server <- function(id) {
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
    output$total_infracao_tipo_veículo_kpi <- renderbs4InfoBox({
      # Ícone animado temporário
      shinyjs::runjs(
        paste0(
          "
           setTimeout(function() {
           var el = document.getElementById('",
          NS(id, "icone_bloco_infracao"),
          "');
           if (el) el.classList.remove('fa-beat');
           }, 3000);"
        )
      )
      
      # Dados
      ano_local_tipo_veiculo_valor <- tipo_veiculo_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        arrange(desc(valor)) %>%
        slice(1)
      
      # Objetos para KPI Bloco
      categoria <- ano_local_tipo_veiculo_valor %>% pull(categoria)
      valor <- ano_local_tipo_veiculo_valor %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      # InfoBox
      bs4InfoBox(
        title = HTML(
          paste0(
            "<div style='position: relative;'>",
            "<b>Infrações por Tipo de Veículo</b><br>",
            "<span style='font-size: 1.2rem; font-weight: 600; color: #336;'>",
            categoria,
            "</span><br>",
            texto_nivel(),
            input$localidade,
            " - ",
            input$ano,
            "<i class='fas fa-circle-question' title='Exibe o tipo de veículo com o maior número absoluto de infrações registradas no recorte atual.' ",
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
          id = NS(id, "icone_bloco_infracao")
        ),
        color = "warning",
        fill = TRUE
      )
    })
    ##Percentual que esse tipo de veículo representa em relação ao total de infrações----
    output$infracao_tipo_veiculo_percentual_kpi   <- renderbs4InfoBox({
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
      
      # Filtra a base para o ano e localidade selecionados, ordena em ordem decrescente pelo valor
      # e pega o tipo de veículo com maior valor (maior número de infrações, por exemplo)
      ano_local_tipo_veiculo_percentual_valor <- tipo_veiculo_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        arrange(desc(valor)) %>%
        slice(1)
      
      # Extrai apenas o valor absoluto da linha com maior valor (para calcular o percentual)
      absoluto_valor <- ano_local_tipo_veiculo_percentual_valor %>% pull(valor)
      
      # Calcula o total de valores (soma das infrações) para o ano e localidade filtrados
      absoluto_valor_total <- tipo_veiculo_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        summarise(total = sum(valor, na.rm = TRUE)) %>%
        pull(total)
      
      # Substitui a coluna "valor" pela porcentagem que representa o valor absoluto em relação ao total
      # Arredonda o resultado com duas casas decimais
      ano_local_tipo_veiculo_percentual_valor <- ano_local_tipo_veiculo_percentual_valor %>%
        mutate(valor = round((
          absoluto_valor / absoluto_valor_total
        ) * 100, 2))
      
      
      
      
      # Objetos para KPI Bloco
      categoria <- ano_local_tipo_veiculo_percentual_valor %>% pull(categoria)
      valor <- ano_local_tipo_veiculo_percentual_valor %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      # InfoBox
      bs4InfoBox(
        title = HTML(
          paste0(
            "<div style='position: relative;'>",
            "<b>Percentual em relação oa Total de Infrações</b><br>",
            "<span style='font-size: 1.2rem; font-weight: 600;'>",
            categoria,
            "</span><br>",
            texto_nivel(),
            input$localidade,
            " - ",
            input$ano,
            "<i class='fas fa-circle-question' title='Gravidade de infrações mais frequente' ",
            "style='position: absolute; top: 0; right: 0; color: #007bff; cursor: help; font-size: 1rem;'></i>",
            "</div>"
          )
        ),
        value = HTML(
          paste0(
            "<span style='font-size: 2em;'>",
            formatC(
              valor,
              format = "f",
              digits = 2,
              big.mark = ".",
              decimal.mark = ","
            ),
            "%",
            "</span><span style='font-size: 1.5em'>",
            " ",
            label_ocorrencia,
            "</span>"
          )
        ),
        icon = icon(
          "exclamation-circle",
          class = "fa-beat",
          id = NS(id, "icone_gravidade_infracao")
        ),
        color = "fuchsia",
        fill = TRUE
      )
      
    })
    ##Fluxo predominante do tipo mais autuado----
    output$predomiancia_fluxo_tipo_veiculo_kpi   <- renderbs4InfoBox({
      # Ícone animado temporário
      shinyjs::runjs(
        paste0(
          "
           setTimeout(function() {
           var el = document.getElementById('",
          NS(id, "icone_autuacao_infracao"),
          "');
           if (el) el.classList.remove('fa-beat');
           }, 3000);"
        )
      )
      
      # Dados
      ano_local_fluxo_tipo_valor <- tipo_veiculo_fluxo_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        arrange(desc(valor)) %>%
        slice(1)
      
      # Objetos para KPI Bloco
      categoria_01 <- ano_local_fluxo_tipo_valor %>% pull(categoria_01)
      categoria_02 <- ano_local_fluxo_tipo_valor %>% pull(categoria_02)
      valor <- ano_local_fluxo_tipo_valor %>% pull(valor)
      label_ocorrencia <- ifelse(valor == 1, "ocorrência", "ocorrências")
      
      # InfoBox
      bs4InfoBox(
        title = HTML(
          paste0(
            "<div style='position: relative;'>",
            "<b>Fluxo Predominante do Veículo Mais Autuado</b><br>",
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
          "clipboard",
          class = "fa-beat",
          id = NS(id, "icone_autuacao_infracao")
        ),
        color = "indigo",
        fill = TRUE
      )
      
    })
    #Graficos----
    ##Gráfico de Barras Horizontal - Total de infrações por tipo de Veículo----
    ###Título Dinâmico
    titulo_total_infracao_tipo_veiculo_grf_bar_h <- reactive({
      paste0("Total de infrações por tipo de Veículo - ",
        texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_total_infracao_tipo_veiculo_grf_bar_h <- renderText({
      titulo_total_infracao_tipo_veiculo_grf_bar_h()
      
    })
    
    output$total_infracao_tipo_veiculo_grf_bar_h <-
      renderEcharts4r({
        tipo_veiculo_pa_ri_muni %>%
          filter(localidade_infracao == input$localidade,
                 valor > 0,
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
          e_flip_coords() %>%
          e_tooltip(
            trigger = "axis",
            axisPointer = list(type = 'shadow'),
            formatter = htmlwidgets::JS(
              "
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
  "
            )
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
            start = 49
          ) %>%
          e_grid(show = T, containLabel = T)
      })
    ##Gráfico de Barras Empilhadas Infrações por Tipo de  veículos fluxo----
    ###Título Dinâmico
    titulo_infracao_tipo_veiculo_fluxo_graf_bar_emp <- reactive({
      paste0("Infrações por Tipo de veículos e fluxo - ",
             texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_infracao_tipo_veiculo_fluxo_graf_bar_emp <- renderText({
      titulo_infracao_tipo_veiculo_fluxo_graf_bar_emp()
      
    })
    
    output$gravidade_infracao <-
      renderEcharts4r({
        if (input$localidade == "Pará") {
          tipo_veiculo_fluxo_pa_ri_muni %>%
            filter(localidade_infracao == input$localidade,
                   ano == input$ano,
                   valor > 0) %>%
            pivot_wider(
              names_from = categoria_02,
              values_from = valor,
              values_fill = 0
            ) %>%
            mutate(
              total = Entrada + Local + Saida,
              Entrada = round((Entrada / total) * 100, 1),
              Local   = round((Local / total) * 100, 1),
              Saida   = round((Saida / total) * 100, 1)
            ) %>%
            arrange(total) %>%
            e_chart(x = categoria_01) %>%
            e_bar(Entrada, stack = "total") %>%
            e_bar(Local, stack = "total") %>%
            e_bar(Saida, stack = "total") %>%
            e_flip_coords() %>%
            
            e_tooltip(
              trigger = "axis",
              axisPointer = list(type = 'shadow'),
              formatter = htmlwidgets::JS(
                "
            function(params) {
              var nome = params[0].name;
              var tooltip = '<b>' + nome + '</b><br/>';

            params.forEach(function(p) {
              var valor = Array.isArray(p.value) ? p.value[0] : p.value;
              var perc  = Number(valor).toFixed(1).replace('.', ',') + '%';

            tooltip += '<span style=\"display:inline-block;margin-right:5px;border-radius:10px;width:10px;height:10px;background-color:' +
                   p.color + ';\"></span>' +
                   p.seriesName + ': ' + perc + '<br/>';
            });

            return tooltip;
            }"
              )
            ) %>%
            e_grid(show = TRUE, containLabel = TRUE) %>%
            e_datazoom(
              y_index = 0,
              toolbox = FALSE,
              fillerColor = "#E5F5F9",
              start = 49
            )
        } else{
          tipo_veiculo_fluxo_pa_ri_muni %>%
            filter(localidade_infracao == input$localidade,
                   ano == input$ano,
                   valor > 0) %>%
            pivot_wider(
              names_from = categoria_02,
              values_from = valor,
              values_fill = 0
            ) %>%
            mutate(
              total = Entrada + Local,
              Entrada = round((Entrada / total) * 100, 1),
              Local   = round((Local / total) * 100, 1)
            ) %>%
            arrange(total) %>%
            e_chart(x = categoria_01) %>%
            e_bar(Entrada, stack = "total") %>%
            e_bar(Local, stack = "total") %>%
            e_flip_coords() %>%
            
            e_tooltip(
              trigger = "axis",
              axisPointer = list(type = 'shadow'),
              formatter = htmlwidgets::JS(
                "
            function(params) {
              var nome = params[0].name;
              var tooltip = '<b>' + nome + '</b><br/>';

            params.forEach(function(p) {
              var valor = Array.isArray(p.value) ? p.value[0] : p.value;
              var perc  = Number(valor).toFixed(1).replace('.', ',') + '%';

            tooltip += '<span style=\"display:inline-block;margin-right:5px;border-radius:10px;width:10px;height:10px;background-color:' +
                   p.color + ';\"></span>' +
                   p.seriesName + ': ' + perc + '<br/>';
            });

            return tooltip;
            }"
              )
            ) %>%
            e_grid(show = TRUE, containLabel = TRUE) %>%
            e_datazoom(
              y_index = 0,
              toolbox = FALSE,
              fillerColor = "#E5F5F9",
              start = 49
            )
        }
        
      })
    
    
    ##Tabela Tipo de Veículo infrator, Fluxo, quantidade e Percentual----
    ##Título Dinâmico
    titulo_infracao_tipo_veiculo_fluxo_tabela <- reactive({
      paste0("Infrações por Tipo de veículos e fluxo - ",
             texto_nivel()," ",input$localidade," - ",input$ano)})
    
    output$titulo_infracao_tipo_veiculo_fluxo_tabela <- renderText({
      titulo_infracao_tipo_veiculo_fluxo_tabela()
      
    })
    ##Tabela
    output$infracao_tipo_veiculo_fluxo_tabela <- renderReactable({
      tipo_veiculo_fluxo_pa_ri_muni %>%
        filter(ano == input$ano, localidade_infracao == input$localidade) %>%
        select(ano, categoria_01, categoria_02, valor) %>%
        group_by(ano, categoria_01) %>%
        mutate(
          percentual = valor / sum(valor, na.rm = TRUE) * 100
        ) %>%
        ungroup() %>% 
        reactable(
          defaultPageSize = 12,
          striped = FALSE,
          highlight = TRUE,
          bordered = TRUE,
          outlined = TRUE,
          resizable = TRUE,
          showSortable = TRUE,
          pagination = T,
          columns =  list(
            ano = colDef(name = "Ano"),
            categoria_01 = colDef(name = "Tipo de Veículo", sticky = "left"),
            categoria_02 = colDef(name = "Fluxo de Veículo"),
            valor = colDef(name = "Quantidade", format = colFormat(separators = T,locales = "pt-BR")),
            percentual = colDef(name = "Precentual", format = colFormat(digits = 2,locales = "pt-BR",suffix = "%"))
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
  })
}
# Play do Módulo
ui = dashboardPage(header = dashboardHeader(),
                   sidebar = dashboardSidebar(),
                   body = dashboardBody(fluidPage(mod_tipo_veiculo_ui("mod_tipo_veiculo"))))

server <- function(input, output) {
  mod_tipo_veiculo_Server("mod_tipo_veiculo")
}

shinyApp(ui, server)
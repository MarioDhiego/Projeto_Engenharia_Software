# Funções de módulo Tabelas para Download
# Função de UI
mod_tabela_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),  #USado para parar a animação dos ícones a cada reatidade dos filtros
  div(class = "navbar_dash",
      #Controle----
      ##Painel com filtros por localidade e ano----
      panel(
        fluidRow(
          column(6,
                 #Filtro de Ano: Dados sobre infrações por anos
                 selectInput(
                   inputId = ns("qual_base"),
                   label   = "Selecione a base de dados:",
                   choices = c("Base 1" = "b1",
                               "Base 2" = "b2")
                 )
            )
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
              DTOutput(NS(id, "tabela")),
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
mod_tabela_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    dados_selecionados <- reactive({
      switch(input$qual_base,
             "b1" = total_infracoes_pa_ri_muni,
             "b2" = fluxo_infracoes_pa_ri_muni
             )
    })
    ##Tabela----
    output$tabela <- renderDT({
      datatable(
        dados_selecionados(),
        extensions = "Buttons",
        filter = "top",
        class = "table table-striped table-hover table-bordered",  # Tema Bootstrap
        options = list(
          dom = "Bfrtip",                     # Botões em cima
          buttons = c("excel", "csv"),        # Apenas Excel e CSV
          pageLength = 5,
          language = list(
            decimal = ",",
            thousands = ".",
            search = "Buscar:",
            lengthMenu = "Mostrar _MENU_ registros por página",
            zeroRecords = "Nenhum registro encontrado",
            info = "Mostrando de _START_ até _END_ de _TOTAL_ registros",
            infoEmpty = "Mostrando 0 até 0 de 0 registros",
            infoFiltered = "(filtrado de _MAX_ registros no total)",
            infoPostFix = "",
            loadingRecords = "Carregando...",
            processing = "Processando...",
            paginate = list(
              first    = "Primeiro",
              last     = "Último",
              
              previous = "Anterior"
            ),
            aria = list(
              sortAscending  = ": ativar para ordenar a coluna em ordem crescente",
              sortDescending = ": ativar para ordenar a coluna em ordem decrescente"
            ),
            buttons = list(
              excel = "Exportar para Excel",
              csv   = "Exportar para CSV"
            )
          )
        )
      )
    })
  })
}
# Play do Módulo
ui = dashboardPage(
  header = dashboardHeader(),
  sidebar = dashboardSidebar(),
  body = dashboardBody(fluidPage(mod_tabela_ui("mod_tabela"))))

server <- function(input, output) {
  mod_tabela_Server("mod_tabela")
}

shinyApp(ui, server)
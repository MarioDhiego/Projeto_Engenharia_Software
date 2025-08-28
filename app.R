
#===============================================================================#
# Interface do usuário----------------------------------------------------------#
# Carregando--------------------------------------------------------------------#
source("global.R")
ui <- bs4DashPage(
  title = "Infrações de Trânsito",
  
  header = bs4DashNavbar(
    skin = "blue",
    status = "white",
    border = TRUE
  ),
  
  sidebar = bs4DashSidebar(
    skin = "light",
    status = "primary",
    title = "Menu",
    bs4SidebarMenu(
      bs4SidebarMenuItem("Visão Geral", tabName = "mod_geral", icon = icon("dashboard")),
      bs4SidebarMenuItem("Tipo de Infração", tabName = "mod_tipo_infracao", icon = icon("exclamation-triangle")),
      bs4SidebarMenuItem("Veículos", tabName = "mod_tipo_veiculo", icon = icon("car")),
      bs4SidebarMenuItem("Condutor", tabName = "mod_condutor", icon = icon("user")),
      bs4SidebarMenuItem("Horário e Dia", tabName = "mod_tempo", icon = icon("clock")),
      bs4SidebarMenuItem("Mapa", tabName = "mod_mapa", icon = icon("map")),
      bs4SidebarMenuItem("Tabela", tabName = "mod_tabela", icon = icon("table")),
      # --- Grupo de Ferramentas ----------------------------------------------------#
      tags$li(class = "nav-header", "FERRAMENTAS"),
      bs4SidebarMenuItem("Gerar Relatório PDF", tabName = "relatorio_pdf", icon = icon("file-pdf"))
    )
  ),
  
  body = bs4DashBody(

#==============================================================================# 
# SCRIPT PARA CORRIGIR O REDIMENSIONAMENTO
    tags$script(
      HTML(
        "
          // Este código 'escuta' por um clique em qualquer botão de maximizar
          $(document).on('click', '[data-card-widget=\"maximize\"]', function(){
            // Ele espera um curto período (350ms) para a animação da caixa terminar
            setTimeout(function() {
              // E então dispara um evento de 'resize' na janela.
              // Todos os gráficos (echarts4r, leaflet) escutam por este evento
              // e se redimensionam para caber no novo espaço.
              $(window).trigger('resize');
            }, 350);
          });
        "
      )
    ), 
#==============================================================================#  
# Código CSS para aumentar a Imagem
    tags$style(
      HTML(
        "
  /* Ajusta a altura de TODO o container da marca */
  .brand-link {
    height: 60px !important; /* Aumenta a área total do logo */
  }

  /* Ajusta a imagem DENTRO do container */
  .brand-image {
    height: 50px !important;      /* A altura da imagem */
    width: auto !important;       /* Largura automática para manter proporção */
    margin-top: 5px !important;   /* Ajusta a margem superior para melhor alinhamento */
  }
"
      )
    ),
#==============================================================================#    
    bs4TabItems(
      bs4TabItem(tabName = "mod_geral",         mod_geral_ui("mod_geral")),
      bs4TabItem(tabName = "mod_tipo_infracao", mod_tipo_infracao_ui("mod_tipo_infracao")),
      bs4TabItem(tabName = "mod_tipo_veiculo",  mod_tipo_veiculo_ui("mod_tipop_veiculo")),
      bs4TabItem(tabName = "mod_condutor",      mod_condutor_ui("mod_condutor")),
      bs4TabItem(tabName = "mod_tempo",         mod_tempo_ui("mod_tempo")),
      bs4TabItem(tabName = "mod_mapa",          mod_mapa_ui("mod_mapa")),
      bs4TabItem(tabName = "mod_tabela",        mod_tabela_ui("mod_tabela"))
    )
  ),
  controlbar = NULL,
  footer = bs4DashFooter(left = "DADOS ATUALIZADOS ATÉ MAIO DE 2025", 
                         right = "BELÉM-PA, 2025 v.2")
)

server <- function(input, output, session) {
  mod_geral_server("mod_geral")
  mod_tipo_infracao_server("mod_tipo_infracao")
  mod_tipo_veiculo_server("mod_tipop_veiculo")
  mod_condutor_server("mod_condutor")
  mod_tempo_server("mod_tempo")
  mod_mapa_server("mod_mapa")
  mod_tabela_server("mod_tabela")
}

shinyApp(ui, server)

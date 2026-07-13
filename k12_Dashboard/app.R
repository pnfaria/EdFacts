library(shiny)

# Permite criar temas, cards e layouts modernos no Shiny.
library(bslib)

# Fornece funções para filtrar, transformar e resumir dados.
library(dplyr)
# Lê arquivos CSV e também ajuda a interpretar números.
library(readr)

# Fornece funções para reorganizar dados.
library(tidyr)

# Padroniza os nomes das colunas.
library(janitor)

# Cria gráficos interativos.
library(plotly)

# Cria tabelas interativas.
library(DT)

# Formata números, percentuais e valores grandes.
library(scales)

library(stringr)


# =========================
# READ AND CLEAN DATA
# =========================

# Lê o arquivo EDFacts localizado dentro da pasta data.
edfacts <- read_csv(
  "data/EDFacts_2022_State_math.csv",
  show_col_types = FALSE
) |>
  
  # padroniza o nome das colunas
  #
  # Exemplo:
  # ProficientOrAbove_percent
  # vira:
  # proficient_or_above_percent
  clean_names() |>
  
  # Limpa e transforma as variáveis.
  mutate(
    
    # Converte os nomes dos estados para formato de título.
    # Exemplo: NORTH CAROLINA vira North Carolina.
    state = stringr::str_to_title(state),
    
    # Mantém o ano escolar como texto.
    school_year = as.character(school_year),
    
    # Mantém a série escolar como texto.
    age_grade = as.character(age_grade),
    
    # Mantém o nome do subgrupo como texto.
    subgroup = as.character(subgroup),
    
    # Converte o denominador (numero de estudantes) em variável numérica.
    denominator = as.numeric(denominator),
    
    # Retira o símbolo % e converte proficiência em número.
    #
    # Exemplo:
    # "27.20%" vira 27.20.
    proficiency = parse_number(
      na_if(proficient_or_above_percent, "S")
    ),
    
    participation = parse_number(
      na_if(participation_rate, "S"
            )
      )
    ) |>
  
  # Remove registros sem identificação de estado.
  filter(!is.na(state))

# ============================================================
# 4. TABELA DE ABREVIAÇÕES DOS ESTADOS
# ============================================================

# Cria uma tabela relacionando o nome completo do estado
# com sua abreviação postal, necessária para o mapa.
state_lookup <- tibble(
  state = c(state.name, "District Of Columbia"),
  state_abbr = c(state.abb, "DC")
)


# Adiciona as abreviações ao conjunto de dados.
edfacts <- edfacts |>
  left_join(
    state_lookup,
    by = "state"
  )


# ============================================================
# 5. FUNÇÃO PARA MÉDIA PONDERADA
# ============================================================

# Cria uma função que calcula uma média ponderada.
#
# Os percentuais estaduais são ponderados pelo número
# de estudantes representados no denominador.
weighted_average <- function(value, weight) {
  
  # Identifica observações que possuem valor e peso válidos.
  valid <- !is.na(value) &
    !is.na(weight) &
    weight > 0
  
  # Se não houver observações válidas, retorna NA.
  if (!any(valid)) {
    return(NA_real_)
  }
  
  # Calcula a média ponderada.
  weighted.mean(
    x = value[valid],
    w = weight[valid],
    na.rm = TRUE
  )
}


# ============================================================
# 6. LISTAS USADAS NOS FILTROS
# ============================================================

# Cria a lista de séries escolares disponíveis.
grade_choices <- sort(unique(edfacts$age_grade))

# Cria a lista de subgrupos disponíveis.
subgroup_choices <- sort(unique(edfacts$subgroup))

# Cria a lista de estados disponíveis.
state_choices <- sort(unique(edfacts$state))


# Define seleções iniciais preferenciais.
default_grade <- if (
  "All Grades" %in% grade_choices
) {
  "All Grades"
} else {
  grade_choices[1]
}


default_subgroup <- if (
  "All Students in SEA" %in% subgroup_choices
) {
  "All Students in SEA"
} else {
  subgroup_choices[1]
}


default_state <- if (
  "North Carolina" %in% state_choices
) {
  "North Carolina"
} else {
  state_choices[1]
}


# ============================================================
# 7. TEMA VISUAL
# ============================================================

# Cria um tema visual moderno baseado no Bootswatch Flatly.
dashboard_theme <- bs_theme(
  
  # Utiliza o Bootstrap 5.
  version = 5,
  
  # Define o tema visual principal.
  bootswatch = "flatly",
  
  # Define a cor principal do dashboard.
  primary = "#1E3A8A",
  
  # Define uma cor secundária.
  secondary = "#0EA5E9",
  
  # Define a cor usada para informações.
  info = "#0284C7",
  
  # Define a cor usada para resultados positivos.
  success = "#15803D",
  
  # Define a cor usada para alertas.
  warning = "#D97706",
  
  # Define a cor usada para resultados negativos.
  danger = "#B91C1C"
)


# ============================================================
# 8. INTERFACE DO DASHBOARD
# ============================================================

ui <- page_sidebar(
  
  # Aplica o tema visual criado anteriormente.
  theme = dashboard_theme,
  
  # Define o título mostrado no navegador.
  title = "K–12 Education Analytics Dashboard",
  
  # Define a barra lateral com os filtros.
  sidebar = sidebar(
    
    # Título da seção de filtros.
    h4("Dashboard Filters"),
    
    # Filtro para selecionar a série escolar.
    selectInput(
      inputId = "grade",
      label = "Grade",
      choices = grade_choices,
      selected = default_grade
    ),
    
    # Filtro para selecionar o subgrupo estudantil.
    selectInput(
      inputId = "subgroup",
      label = "Student Subgroup",
      choices = subgroup_choices,
      selected = default_subgroup
    ),
    
    # Filtro para selecionar um estado.
    selectInput(
      inputId = "state",
      label = "Selected State",
      choices = state_choices,
      selected = default_state
    ),
    
    # Permite selecionar dois ou mais estados para comparação.
    selectizeInput(
      inputId = "compare_states",
      label = "States to Compare",
      choices = state_choices,
      selected = c(
        default_state,
        if ("Texas" %in% state_choices) {
          "Texas"
        } else {
          state_choices[2]
        }
      ),
      multiple = TRUE,
      options = list(
        maxItems = 5
      )
    ),
    
    # Insere uma linha horizontal.
    hr(),
    
    # Botão para baixar os dados filtrados.
    downloadButton(
      outputId = "download_csv",
      label = "Download Filtered Data",
      class = "btn-primary"
    ),
    
    # Insere uma linha horizontal.
    hr(),
    
    # Exibe uma nota sobre a fonte dos dados.
    tags$small(
      "Source: EDFacts 2021–2022 Mathematics State Assessment Data."
    )
  ),
  
  # Cria as abas principais do dashboard.
  navset_card_tab(
    
    # ========================================================
    # ABA 1: OVERVIEW
    # ========================================================
    
    nav_panel(
      title = "Overview",
      
      # Cria uma linha de cards de indicadores.
      layout_columns(
        
        # Card com a proficiência média ponderada.
        value_box(
          title = "Average Proficiency",
          value = textOutput(
            outputId = "kpi_proficiency",
            inline = TRUE
          ),
          theme = "primary"
        ),
        
        # Card com a participação média ponderada.
        value_box(
          title = "Average Participation",
          value = textOutput(
            outputId = "kpi_participation",
            inline = TRUE
          ),
          theme = "info"
        ),
        
        # Card com o total de estudantes.
        value_box(
          title = "Students Represented",
          value = textOutput(
            outputId = "kpi_students",
            inline = TRUE
          ),
          theme = "success"
        ),
        
        # Card com o número de estados.
        value_box(
          title = "States Reporting",
          value = textOutput(
            outputId = "kpi_states",
            inline = TRUE
          ),
          theme = "warning"
        ),
        
        # Define quatro colunas na mesma linha.
        col_widths = c(3, 3, 3, 3)
      ),
      
      # Card com interpretação automática.
      card(
        height = "200px",
        card_header("Key Finding"),
        textOutput("dynamic_summary")
      ),
      
      # Organiza dois gráficos lado a lado.
      layout_columns(
        
        # Ranking dos estados.
        card(
          full_screen = TRUE,
          card_header("State Proficiency Ranking"),
          plotlyOutput(
            outputId = "ranking_plot",
            height = "650px"
          )
        ),
        
        # Distribuição da proficiência.
        card(
          full_screen = TRUE,
          card_header("Distribution Across States"),
          plotlyOutput(
            outputId = "distribution_plot",
            height = "650px"
          )
        ),
        
        # Define as larguras dos gráficos.
        col_widths = c(7, 5)
      )
    ),
    
    # ========================================================
    # ABA 2: ACHIEVEMENT
    # ========================================================
    
    nav_panel(
      title = "Achievement",
      
      layout_columns(
        
        # Gráfico comparando participação e proficiência.
        card(
          full_screen = TRUE,
          card_header(
            "Participation Rate versus Proficiency"
          ),
          plotlyOutput(
            outputId = "scatter_plot",
            height = "600px"
          )
        ),
        
        # Gráfico destacando o estado selecionado.
        card(
          full_screen = TRUE,
          card_header(
            "Selected State versus National Estimate"
          ),
          plotlyOutput(
            outputId = "state_national_plot",
            height = "600px"
          )
        ),
        
        col_widths = c(7, 5)
      )
    ),
    
    
    # ========================================================
    # ABA 3: EQUITY
    # ========================================================
    
    nav_panel(
      title = "Equity",
      
      card(
        full_screen = TRUE,
        card_header(
          "Proficiency by Student Subgroup"
        ),
        plotlyOutput(
          outputId = "equity_plot",
          height = "750px"
        )
      )
    ),
    
    
    # ========================================================
    # ABA 4: STATE COMPARISON
    # ========================================================
    
    nav_panel(
      title = "Compare States",
      
      card(
        full_screen = TRUE,
        card_header(
          "Comparison of Selected States"
        ),
        plotlyOutput(
          outputId = "comparison_plot",
          height = "650px"
        )
      )
    ),
    
    
    # ========================================================
    # ABA 5: MAP
    # ========================================================
    
    nav_panel(
      title = "US Map",
      
      card(
        full_screen = TRUE,
        card_header(
          "State Mathematics Proficiency Map"
        ),
        plotlyOutput(
          outputId = "us_map",
          height = "720px"
        )
      )
    ),
    
    
    # ========================================================
    # ABA 6: DATA EXPLORER
    # ========================================================
    
    nav_panel(
      title = "Data Explorer",
      
      card(
        full_screen = TRUE,
        card_header(
          "Filtered EDFacts Data"
        ),
        DTOutput("data_table")
      )
    ),
    
    
    # ========================================================
    # ABA 7: ABOUT
    # ========================================================
    
    nav_panel(
      title = "About",
      
      card(
        card_header(
          "About the Dashboard"
        ),
        
        h3(
          "K–12 Education Analytics Dashboard"
        ),
        
        p(
          "This dashboard analyzes state-level mathematics ",
          "assessment data from EDFacts for the 2021–2022 ",
          "school year."
        ),
        
        p(
          "Users can explore proficiency, participation, ",
          "student representation, achievement differences ",
          "among subgroups, and comparisons across states."
        ),
        
        h4("Important interpretation note"),
        
        p(
          "The national values displayed in this application ",
          "are weighted estimates calculated from the state ",
          "records available in the dataset. They are not ",
          "official national EDFacts estimates."
        )
      )
    )
  )
)


# ============================================================
# 9. SERVIDOR DO DASHBOARD
# ============================================================

server <- function(input, output, session) {
  
  
  # ==========================================================
  # 9.1 DADOS FILTRADOS PARA O OVERVIEW
  # ==========================================================
  
  # Filtra o conjunto de dados de acordo com a série
  # e o subgrupo selecionados.
  overview_data <- reactive({
    
    # Garante que os filtros estejam disponíveis.
    req(input$grade, input$subgroup)
    
    edfacts |>
      filter(
        age_grade == input$grade,
        subgroup == input$subgroup,
        !is.na(proficiency)
      ) |>
      
      # Mantém apenas uma observação por estado.
      group_by(
        state,
        state_abbr,
        school_year
      ) |>
      
      summarise(
        
        # Calcula a proficiência média por estado.
        proficiency = weighted_average(
          proficiency,
          denominator
        ),
        
        # Calcula a participação média por estado.
        participation = weighted_average(
          participation,
          denominator
        ),
        
        # Soma o número de estudantes.
        students = sum(
          denominator,
          na.rm = TRUE
        ),
        
        .groups = "drop"
      )
  })
  
  
  # ==========================================================
  # 9.2 ESTATÍSTICAS NACIONAIS CALCULADAS
  # ==========================================================
  
  # Calcula valores nacionais estimados a partir dos estados.
  national_metrics <- reactive({
    
    df <- overview_data()
    
    req(nrow(df) > 0)
    
    tibble(
      
      # Média ponderada nacional de proficiência.
      national_proficiency = weighted_average(
        df$proficiency,
        df$students
      ),
      
      # Média ponderada nacional de participação.
      national_participation = weighted_average(
        df$participation,
        df$students
      ),
      
      # Total de estudantes representados.
      national_students = sum(
        df$students,
        na.rm = TRUE
      ),
      
      # Número de estados com dados disponíveis.
      reporting_states = n_distinct(
        df$state
      )
    )
  })
  
  
  # ==========================================================
  # 9.3 KPI: PROFICIÊNCIA
  # ==========================================================
  
  output$kpi_proficiency <- renderText({
    
    metrics <- national_metrics()
    
    percent(
      metrics$national_proficiency / 100,
      accuracy = 0.1
    )
  })
  
  
  # ==========================================================
  # 9.4 KPI: PARTICIPAÇÃO
  # ==========================================================
  
  output$kpi_participation <- renderText({
    
    metrics <- national_metrics()
    
    percent(
      metrics$national_participation / 100,
      accuracy = 0.1
    )
  })
  
  
  # ==========================================================
  # 9.5 KPI: TOTAL DE ESTUDANTES
  # ==========================================================
  
  output$kpi_students <- renderText({
    
    metrics <- national_metrics()
    
    label_number(
      scale_cut = cut_short_scale()
    )(metrics$national_students)
  })
  
  
  # ==========================================================
  # 9.6 KPI: ESTADOS REPORTANDO
  # ==========================================================
  
  output$kpi_states <- renderText({
    
    national_metrics()$reporting_states
  })
  
  
  # ==========================================================
  # 9.7 INTERPRETAÇÃO AUTOMÁTICA
  # ==========================================================
  
  output$dynamic_summary <- renderText({
    
    # Verifica se existe um estado selecionado.
    req(input$state)
    
    # Obtém os dados estaduais.
    state_result <- overview_data() |>
      filter(state == input$state)
    
    # Obtém as métricas nacionais estimadas.
    national_result <- national_metrics()
    
    # Verifica se o estado possui dados.
    validate(
      need(
        nrow(state_result) > 0,
        "No data are available for the selected state."
      )
    )
    
    # Calcula a diferença do estado em relação ao nacional.
    difference <- state_result$proficiency -
      national_result$national_proficiency
    
    # Define a expressão textual da comparação.
    comparison_text <- case_when(
      difference > 0.05 ~ "above",
      difference < -0.05 ~ "below",
      TRUE ~ "approximately equal to"
    )
    
    # Cria o texto interpretativo.
    paste0(
      input$state,
      " reported a mathematics proficiency rate of ",
      round(state_result$proficiency, 1),
      "%. This was ",
      abs(round(difference, 1)),
      " percentage points ",
      comparison_text,
      " the weighted national estimate of ",
      round(
        national_result$national_proficiency,
        1
      ),
      "% for ",
      input$grade,
      " and the subgroup ",
      input$subgroup,
      "."
    )
  })
  
  
  # ==========================================================
  # 9.8 RANKING DOS ESTADOS
  # ==========================================================
  
  output$ranking_plot <- renderPlotly({
    
    df <- overview_data() |>
      arrange(proficiency)
    
    validate(
      need(
        nrow(df) > 0,
        "No data are available for this selection."
      )
    )
    
    plot_ly(
      data = df,
      x = ~proficiency,
      y = ~reorder(state, proficiency),
      type = "bar",
      orientation = "h",
      text = ~paste0(
        round(proficiency, 1),
        "%"
      ),
      textposition = "outside",
      hovertemplate = paste(
        "<b>%{y}</b>",
        "<br>Proficiency: %{x:.1f}%",
        "<extra></extra>"
      ),
      marker = list(
        color = "#2563EB"
      )
    ) |>
      
      layout(
        xaxis = list(
          title = "Proficient or Above (%)",
          rangemode = "tozero"
        ),
        yaxis = list(
          title = ""
        ),
        margin = list(
          l = 150,
          r = 40
        )
      )
  })
  
  
  # ==========================================================
  # 9.9 DISTRIBUIÇÃO DA PROFICIÊNCIA
  # ==========================================================
  
  output$distribution_plot <- renderPlotly({
    
    df <- overview_data()
    
    plot_ly(
      data = df,
      x = ~proficiency,
      type = "histogram",
      nbinsx = 12,
      marker = list(
        color = "#0EA5E9"
      ),
      hovertemplate = paste(
        "Proficiency range: %{x:.1f}%",
        "<br>Number of states: %{y}",
        "<extra></extra>"
      )
    ) |>
      
      layout(
        xaxis = list(
          title = "Proficient or Above (%)"
        ),
        yaxis = list(
          title = "Number of States"
        ),
        bargap = 0.08
      )
  })
  
  
  # ==========================================================
  # 9.10 PARTICIPAÇÃO VERSUS PROFICIÊNCIA
  # ==========================================================
  
  output$scatter_plot <- renderPlotly({
    
    df <- overview_data()
    
    plot_ly(
      data = df,
      x = ~participation,
      y = ~proficiency,
      text = ~state,
      size = ~students,
      sizes = c(8, 35),
      type = "scatter",
      mode = "markers",
      marker = list(
        color = "#0284C7",
        opacity = 0.75
      ),
      hovertemplate = paste(
        "<b>%{text}</b>",
        "<br>Participation: %{x:.1f}%",
        "<br>Proficiency: %{y:.1f}%",
        "<extra></extra>"
      )
    ) |>
      
      layout(
        xaxis = list(
          title = "Participation Rate (%)"
        ),
        yaxis = list(
          title = "Proficient or Above (%)"
        )
      )
  })
  
  
  # ==========================================================
  # 9.11 ESTADO VERSUS ESTIMATIVA NACIONAL
  # ==========================================================
  
  output$state_national_plot <- renderPlotly({
    
    req(input$state)
    
    state_result <- overview_data() |>
      filter(state == input$state)
    
    national_result <- national_metrics()
    
    validate(
      need(
        nrow(state_result) > 0,
        "No data are available for the selected state."
      )
    )
    
    comparison_df <- tibble(
      location = c(
        input$state,
        "Weighted National Estimate"
      ),
      proficiency = c(
        state_result$proficiency,
        national_result$national_proficiency
      )
    )
    
    plot_ly(
      data = comparison_df,
      x = ~location,
      y = ~proficiency,
      type = "bar",
      text = ~paste0(
        round(proficiency, 1),
        "%"
      ),
      textposition = "outside",
      marker = list(
        color = c(
          "#2563EB",
          "#DC2626"
        )
      ),
      hovertemplate = paste(
        "<b>%{x}</b>",
        "<br>Proficiency: %{y:.1f}%",
        "<extra></extra>"
      )
    ) |>
      
      layout(
        xaxis = list(
          title = ""
        ),
        yaxis = list(
          title = "Proficient or Above (%)",
          rangemode = "tozero"
        ),
        showlegend = FALSE
      )
  })
  
  
  # ==========================================================
  # 9.12 ANÁLISE DE EQUIDADE
  # ==========================================================
  
  output$equity_plot <- renderPlotly({
    
    req(input$state, input$grade)
    
    # Filtra todos os subgrupos do estado e série selecionados.
    equity_data <- edfacts |>
      filter(
        state == input$state,
        age_grade == input$grade,
        !is.na(proficiency)
      ) |>
      
      group_by(subgroup) |>
      
      summarise(
        proficiency = weighted_average(
          proficiency,
          denominator
        ),
        students = sum(
          denominator,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) |>
      
      arrange(proficiency)
    
    validate(
      need(
        nrow(equity_data) > 0,
        "No subgroup data are available."
      )
    )
    
    plot_ly(
      data = equity_data,
      x = ~proficiency,
      y = ~reorder(
        subgroup,
        proficiency
      ),
      type = "bar",
      orientation = "h",
      text = ~paste0(
        round(proficiency, 1),
        "%"
      ),
      textposition = "outside",
      marker = list(
        color = "#7C3AED"
      ),
      hovertemplate = paste(
        "<b>%{y}</b>",
        "<br>Proficiency: %{x:.1f}%",
        "<extra></extra>"
      )
    ) |>
      
      layout(
        title = paste(
          "Student Subgroups in",
          input$state
        ),
        xaxis = list(
          title = "Proficient or Above (%)",
          rangemode = "tozero"
        ),
        yaxis = list(
          title = ""
        ),
        margin = list(
          l = 260,
          r = 50
        )
      )
  })
  
  
  # ==========================================================
  # 9.13 COMPARAÇÃO ENTRE ESTADOS
  # ==========================================================
  
  output$comparison_plot <- renderPlotly({
    
    req(input$compare_states)
    
    validate(
      need(
        length(input$compare_states) >= 2,
        "Select at least two states."
      )
    )
    
    comparison_data <- overview_data() |>
      filter(
        state %in% input$compare_states
      ) |>
      
      select(
        state,
        proficiency,
        participation
      ) |>
      
      pivot_longer(
        cols = c(
          proficiency,
          participation
        ),
        names_to = "indicator",
        values_to = "value"
      ) |>
      
      mutate(
        indicator = recode(
          indicator,
          proficiency = "Proficiency",
          participation = "Participation"
        )
      )
    
    plot_ly(
      data = comparison_data,
      x = ~state,
      y = ~value,
      color = ~indicator,
      type = "bar",
      text = ~paste0(
        round(value, 1),
        "%"
      ),
      textposition = "outside",
      hovertemplate = paste(
        "<b>%{x}</b>",
        "<br>%{fullData.name}: %{y:.1f}%",
        "<extra></extra>"
      )
    ) |>
      
      layout(
        barmode = "group",
        xaxis = list(
          title = ""
        ),
        yaxis = list(
          title = "Percent",
          rangemode = "tozero"
        ),
        legend = list(
          orientation = "h",
          x = 0.25,
          y = 1.1
        )
      )
  })
  
  
  # ==========================================================
  # 9.14 MAPA DOS ESTADOS UNIDOS
  # ==========================================================
  
  output$us_map <- renderPlotly({
    
    map_data <- overview_data() |>
      filter(
        !is.na(state_abbr)
      )
    
    validate(
      need(
        nrow(map_data) > 0,
        "No geographic data are available."
      )
    )
    
    plot_geo(
      data = map_data,
      locationmode = "USA-states"
    ) |>
      
      add_trace(
        z = ~proficiency,
        locations = ~state_abbr,
        text = ~paste0(
          "<b>",
          state,
          "</b>",
          "<br>Proficiency: ",
          round(proficiency, 1),
          "%",
          "<br>Participation: ",
          round(participation, 1),
          "%",
          "<br>Students: ",
          comma(students)
        ),
        hoverinfo = "text",
        colorscale = "Blues",
        colorbar = list(
          title = "Proficiency %"
        ),
        marker = list(
          line = list(
            color = "white",
            width = 1
          )
        )
      ) |>
      
      layout(
        geo = list(
          scope = "usa",
          projection = list(
            type = "albers usa"
          ),
          showlakes = TRUE,
          lakecolor = "white"
        )
      )
  })
  
  
  # ==========================================================
  # 9.15 TABELA INTERATIVA
  # ==========================================================
  
  output$data_table <- renderDT({
    
    overview_data() |>
      
      mutate(
        
        # Formata os percentuais para exibição.
        proficiency = round(
          proficiency,
          1
        ),
        
        participation = round(
          participation,
          1
        )
      ) |>
      
      datatable(
        
        # Renomeia as colunas exibidas.
        colnames = c(
          "State",
          "Abbreviation",
          "School Year",
          "Proficiency (%)",
          "Participation (%)",
          "Students"
        ),
        
        # Adiciona filtros sobre cada coluna.
        filter = "top",
        
        # Configurações da tabela.
        options = list(
          pageLength = 15,
          scrollX = TRUE,
          autoWidth = TRUE
        ),
        
        # Remove os números das linhas.
        rownames = FALSE
      ) |>
      
      # Formata a coluna Students com separador de milhares.
      formatRound(
        columns = "students",
        digits = 0,
        mark = ","
      )
  })
  
  
  # ==========================================================
  # 9.16 DOWNLOAD DOS DADOS
  # ==========================================================
  
  output$download_csv <- downloadHandler(
    
    # Define dinamicamente o nome do arquivo.
    filename = function() {
      
      paste0(
        "edfacts_",
        janitor::make_clean_names(input$grade),
        "_",
        janitor::make_clean_names(input$subgroup),
        ".csv"
      )
    },
    
    # Escreve os dados filtrados no arquivo.
    content = function(file) {
      
      write_csv(
        overview_data(),
        file
      )
    }
  )
}


# ============================================================
# 10. EXECUÇÃO DO APLICATIVO
# ============================================================

# Inicia o dashboard usando a interface e o servidor.
shinyApp(
  ui = ui,
  server = server
)
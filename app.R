library(shiny)
library(shinydashboard)
library(ggVennDiagram)
library(ggiraph)
library(DT)
library(readxl)
library(dplyr)
library(ggplot2)
library(plotly)
library(RColorBrewer)
library(openxlsx)
library(reshape2)
library(eulerr)

# Overlap Data 
pheno_df  <- read.csv("Phenotypes.csv",    stringsAsFactors = FALSE, check.names = FALSE) %>%
  select(Gene, `Gene Name`, Phenotype, Zygosity, Sex, `Life stage`)
testis_df <- read.csv("Testis.csv",         stringsAsFactors = FALSE, check.names = FALSE) %>%
  select(Gene, `Gene Name`)
epi_df    <- read.csv("Epididymis.csv",     stringsAsFactors = FALSE, check.names = FALSE) %>%
  select(Gene, `Gene Name`, miRNA, `Target Score`)

#IPA Data
# — IPA inputs —
testis_ipa_df <- read.csv("Testis_IPA.csv", stringsAsFactors = FALSE, check.names = FALSE)
epi_ipa_df    <- read.csv("Epididymis_IPA.csv", stringsAsFactors = FALSE, check.names = FALSE)

# — Heatmap data — 
# — Heatmap data —  (semicolon‐delimited, comma as decimal)
# — Heatmap data — 

testis_pathways_df <- read.csv("Testis_Pathways.csv", stringsAsFactors = FALSE, check.names = FALSE) %>%
  select(
    Pathway    = Pathway,
    pval_log10 = `p-value (-log10)`,
    Genes      = Genes
  )

testis_functions_df <- read.csv("Testis_Functions.csv", stringsAsFactors = FALSE, check.names = FALSE) %>%
  select(
    Category   = Categories,
    Function   = Function,
    pval_log10 = `p-value (-log10)`,
    Genes      = Genes
  )

epi_pathways_df <- read.csv("Epididymis_Pathways.csv", stringsAsFactors = FALSE, check.names = FALSE) %>%
  select(
    Pathway    = Pathway,
    pval_log10 = `p-value (-log10)`,
    Genes      = Genes
  )

epi_functions_df <- read.csv("Epididymis_Functions.csv", stringsAsFactors = FALSE, check.names = FALSE) %>%
  select(
    Category   = Categories,
    Function   = Function,
    pval_log10 = `p-value (-log10)`,
    Genes      = Genes
  )

testis_pathways_df  <- testis_pathways_df  %>% 
  mutate(Genes = gsub(",\\s*", ";", Genes))

testis_functions_df <- testis_functions_df %>% 
  mutate(Genes = gsub(",\\s*", ";", Genes))

epi_pathways_df     <- epi_pathways_df     %>% 
  mutate(Genes = gsub(",\\s*", ";", Genes))

epi_functions_df    <- epi_functions_df    %>% 
  mutate(Genes = gsub(",\\s*", ";", Genes))

# Extract unique Gene vectors
genesA <- unique(testis_df$Gene)   # Testis
genesB <- unique(epi_df$Gene)      # Epididymis
genesC <- unique(pheno_df$Gene)    # Phenotype

# Build a Gene → GeneName lookup (first occurrence)
pheno_names  <- pheno_df  %>% select(Gene, GeneName = `Gene Name`) %>% distinct()
testis_names <- testis_df %>% select(Gene, GeneName = `Gene Name`) %>% distinct()
epi_names    <- epi_df    %>% select(Gene, GeneName = `Gene Name`) %>% distinct()

gene_info <- bind_rows(pheno_names, testis_names, epi_names) %>%
  distinct(Gene, .keep_all = TRUE)

##############################################
# UI
##############################################
ui <- navbarPage(
  title = "ShinySpermPlacenta", id = "tabs", position = "fixed-top", inverse = TRUE,
  header = tags$head(tags$style(HTML("
  .navbar { background-color: #831E22 !important; }
  .navbar .navbar-brand { color: white !important; }
  .navbar .navbar-nav > li > a { color: white; }
  body { padding-top: 70px; }
  .custom-button-style { width:100%; background:#831E22; color:white; border:2px solid #9A706D; border-radius:10px; padding:20px; text-align:center; }
  .custom-icon { font-size:3em; color:white; display:block; margin:auto; }
  .icon-heading { font-weight:bold; margin-top:10px; color:white; }
  .icon-description { font-size:14px; margin-top:5px; color:white; }
"))),
  
  ########################################
  # Homepage
  ########################################
  tabPanel("Homepage",
           fluidRow(
             column(12,
                    div(style = "text-align:center; margin-top: 100px;",
                        h2("Welcome to ShinySpermPlacenta"),
                        p("Explore the potential link between paternal epigenomes and phenotype and development."),
                        br(),
                    )
             )
           ),
           
           fluidRow(style="margin-bottom:30px;",
                  column(4,
                           actionButton("to_Overlap", class="custom-button-style",
                                        div(class="custom-icon-container",
                                            div(class="custom-icon", icon("layer-group")),
                                            strong("Overlap",class="icon-heading"),
                                            p("Sperm epigenome vs placenta phenotypes",class="icon-description")
                                        )
                           )
                    ),
                    
                  column(4,
                           actionButton("to_IPA", class="custom-button-style",
                                        div(class="custom-icon-container",
                                            div(class="custom-icon", icon("microscope")),
                                            strong("In-Silico Data",class="icon-heading"),
                                            p("Explore how sperm epigenome contributions shape pathway & function enrichments and their potential impact",class="icon-description")
                                        )
                           )
                    ),
                    
                  column(4,
                         actionButton("to_Team", class="custom-button-style",
                                      div(class="custom-icon-container",
                                          div(class="custom-icon", icon("info-circle")),
                                          strong("Meet the Team",class="icon-heading"),
                                          p("Get in Contact",class="icon-description")
                                      )
                         )
                  )
           ),
           fluidRow(
             column(12, align="center", style="margin-top:40px;",
                    p("Learn more about the core findings in this publication ",
                      a("[LINK]", href="#", target="_blank")
                    )
             )
           )
  ),
  
  ########################################
  # Overlap
  ########################################
  tabPanel("Sperm Epigenome - Placenta Phenotypes",
           sidebarLayout(
             sidebarPanel(
               width = 3,
               tags$div(
                 tags$strong("Instructions:"),
                 tags$ul(
                   tags$li("Click a region in the Venn to explore the gene overlaps between sperm epigenome changes and placenta phenotypes."),
                   tags$li("All data is downloadable as CSV or Excel"),
                   tags$li("See workflow below for data origin.")
                 ),
                 style = "margin-bottom: 15px;"
               ),
               tags$img(
                 src = "Workflow.png", width = "100%",
                 style = "margin-top: 20px; display: block;"
               )
             ),
    mainPanel(
      width = 9,
      girafeOutput("vennPlot", width = "700px", height = "700px"),
      hr(),
      div(
      style = "max-height: 300px; overflow-y: auto; overflow-x: auto;",
      DTOutput("geneTable", width = "100%")
    )
    )
  )
  ),

########################################
# In-Silico placeholder
########################################  
## — UI for In-Silico Data tab — ##
tabPanel("In-Silico Data",
  fluidRow(
    column(12,
           tags$div(
             style = "padding:10px; background: #f0f0f0; border-radius:4px; margin-bottom:15px;",
             strong("Instructions:"),
             tags$ul(
               tags$li("Use the tools below to search genes or select multiple types"),
               tags$li("The table and heatmaps will update automatically to your searches"),
               tags$li("When ready, click Download to get the annotated CSV"),
               tags$li("All heatmaps are downloadable as PNG, just hover over")
             )
           )
    ),
    # ── Testis ──
    column(6,
      fluidRow(
        column(4,
          textInput("testis_search", "Search by Gene Symbol:", ""),
          selectInput(
            "testis_type", "Filter by Type:",
            choices  = sort(unique(testis_ipa_df$Type)),
            multiple = TRUE
          )
        ),
        column(8, align="center",
          tags$img(
            src   = "Testis.png",
            width = "80%",
            style = "margin-bottom:10px; display:block; margin-left:auto; margin-right:auto;"
          )
        )
      ),
      DTOutput("testis_table"),
      downloadButton("download_testis", "Download Testis CSV"),
      fluidRow(
        column(7, plotlyOutput("testis_pathways_heatmap", height = "300px")),
        column(5, plotlyOutput("testis_functions_heatmap", height = "300px"))
      )
    ),

    # ── Epididymis ──
    column(6,
      fluidRow(
        column(4,
          textInput("epi_search", "Search by Gene Symbol:", ""),
          selectInput(
            "epi_type", "Filter by Type:",
            choices  = sort(unique(epi_ipa_df$Type)),
            multiple = TRUE
          )
        ),
        column(8, align="center",
          tags$img(
            src   = "Epididymis.png",
            width = "90%",
            style = "margin-bottom:10px; display:block; margin-left:auto; margin-right:auto;"
          )
        )
      ),
      DTOutput("epi_table"),
      downloadButton("download_epi", "Download Epididymis CSV"),
      fluidRow(
        column(7, plotlyOutput("epi_pathways_heatmap", height = "300px")),
        column(5, plotlyOutput("epi_functions_heatmap", height = "300px"))
      )
    )
  )
),

########################################
# Team
########################################
tabPanel("Team",
         # Section header
         fluidRow(
           column(12, align = "center",
                  h2("About the Team"),
                  p("Our team consists of experts in reproductive biology, epigenetics, and bioinformatics. Click below to get in touch or learn more about us.")
           )
         ),
         
         # Three team members side-by-side
         fluidRow(
           # Dr. David Skerrett-Byrne
           column(4, align = "center",
                  div(class = "team-member", style = "margin-bottom: 30px;",
                      img(src = "David.jpg", height = "300px", style = "border-radius:50%;"),
                      h4("Dr. David Skerrett-Byrne"),
                      p(em("NMHRC Research Fellow"), style = "margin:5px 0;"),
                      p("Institute of Experimental Genetics", style = "margin:2px 0;"),
                      p("Helmholtz Zentrum München",        style = "margin:2px 0;"),
                      p("Hunter Medical Research Institute",style = "margin:2px 0;"),
                      p("University of Newcastle (Australia)",style = "margin:2px 0;"),
                      div(
                        style = "margin-top:10px;",
                        a(icon("linkedin"), href = "https://www.linkedin.com/in/david-skerrett-byrne-17596737/",
                          target = "_blank", style = "margin-right:10px;"),
                        a(icon("envelope"), href = "mailto:David.Skerrett-Byrne@helmholtz-munich.de",
                          style = "margin-right:10px;"),
                        a(icon("globe"), href = "https://www.newcastle.edu.au/profile/david-skerrett-byrne",
                          target = "_blank")
                      )
                  )
           ),
           
           # Dr. Anne-Sophie Pepin
           column(4, align = "center",
                  div(class = "team-member", style = "margin-bottom: 30px;",
                      img(src = "Anne_Sophie.png", height = "300px", style = "border-radius:50%;"),
                      h4("Dr. Anne-Sophie Pepin"),
                      p(em("Marie Skłodowska-Curie Fellow"), style = "margin:5px 0;"),
                      p("Institute of Functional Epigenetics", style = "margin:2px 0;"),
                      p("Helmholtz Zentrum München",         style = "margin:2px 0;"),
                      div(
                        style = "margin-top:10px;",
                        a(icon("linkedin"), href = "https://www.linkedin.com/in/annesophiepepin/",
                          target = "_blank", style = "margin-right:10px;"),
                        a(icon("envelope"), href = "mailto:anne-sophie.pepin@helmholtz-munich.de",
                          style = "margin-right:10px;"),
                        a(icon("globe"), href = "https://www.helmholtz-munich.de/en/ife/research-groups/schneider-lab",
                          target = "_blank")
                      )
                  )
           ),
           
           # Dr. Raffaele Teperino
           column(4, align = "center",
                  div(class = "team-member", style = "margin-bottom: 30px;",
                      img(src = "Raf.jpg", height = "300px", style = "border-radius:50%;"),
                      h4("Dr. Raffaele Teperino"),
                      p(em("Principal Investigator, Environmental Epigenetics Group"), style = "margin:5px 0;"),
                      p("Institute of Experimental Genetics", style = "margin:2px 0;"),
                      p("Helmholtz Zentrum München",        style = "margin:2px 0;"),
                      div(
                        style = "margin-top:10px;",
                        a(icon("linkedin"), href = "https://www.linkedin.com/in/raffaele-teperino-2b093566/",
                          target = "_blank", style = "margin-right:10px;"),
                        a(icon("envelope"), href = "mailto:raffaele.teperino@helmholtz-munich.de",
                          style = "margin-right:10px;"),
                        a(icon("globe"), href = "https://www.helmholtz-munich.de/en/pi-3-35",
                          target = "_blank")
                      )
                  )
           )
           
         ),
         
         # Footer / references
         fluidRow(
           column(12, align = "center", style = "margin-top: 40px;",
                  h2("Referencing"),
                  p("If you use this application or its data in your work, please cite the following:"),
                  tags$ul(
                    tags$li(a("Skerrett-Byrne, D.A., et al. (2025) Dad’s Diet Shapes the Future: How Paternal Nutrition Impacts Placental Development and Childhood Metabolic Health", href = "#", target = "_blank")),
                  )
                  )
         )
)
)


##############################################
# Server
##############################################

server <- function(input, output, session) {
  
  annotate_gene <- function(gene, hm_df, name_col) {
    hits <- hm_df[[name_col]][
      sapply(hm_df$Genes, function(gstr) gene %in% strsplit(gstr, ";")[[1]])
    ]
    if (length(hits) == 0) return(NA_character_)
    paste(unique(hits), collapse = ";")
  }
  
  ##########################
  # Navigation (Homepage) 
  ##########################
  observeEvent(input$to_Overlap, updateTabsetPanel(session,"tabs","Sperm Epigenome - Placenta Phenotypes"))
  observeEvent(input$to_IPA,     updateTabsetPanel(session,"tabs","In-Silico Data"))
  observeEvent(input$to_Team, updateTabsetPanel(session,"tabs","Team"))
  
  
  ##################################
  # Overlap Tab: Venn & Gene Table #
  ##################################
  
  membershipDF <- reactive({
    allG <- unique(c(genesA, genesB, genesC))
    df <- data.frame(
      Gene        = allG,
      Testis      = allG %in% genesA,
      Epididymis  = allG %in% genesB,
      Phenotype   = allG %in% genesC,
      stringsAsFactors = FALSE
    )
    left_join(df, gene_info, by = "Gene")
  })
  
  # Render interactive Venn
  output$vennPlot <- renderGirafe({
    req(membershipDF())
    
    xlist     <- list(
      Testis     = genesA,
      Epididymis = genesB,
      Phenotype  = genesC
    )
    venn_obj   <- ggVennDiagram::Venn(xlist)
    vd         <- ggVennDiagram::process_data(venn_obj)
    regionEdge <- ggVennDiagram::venn_regionedge(vd) %>%
      filter(name != "")         # drop the blank region
    regionLabs <- ggVennDiagram::venn_regionlabel(vd) %>%
      filter(name != "")
    setLabs    <- ggVennDiagram::venn_setlabel(vd)
    
    p <- ggplot() +
      geom_polygon_interactive(
        data = regionEdge,
        aes(
          x        = X,
          y        = Y,
          group    = id,
          fill     = name,
          data_id  = name
        ),
        color = "black",
        size  = 1.2
      ) +
      scale_fill_manual(
        values = c(
          "Testis"     = "#ABABAB",
          "Epididymis" = "#ABABAB",
          "Phenotype"  = "#34978F"
        ),
        guide = FALSE
      ) +
      geom_text(
        data = setLabs,
        aes(x = X, y = Y, label = name),
        color = "black",
        size  = 6,
        fontface = "bold"
      ) +
      geom_text(
        data = regionLabs,
        aes(x = X, y = Y, label = count),
        size = 5
      ) +
      coord_fixed() +
      theme_void(base_size = 14) +
      theme(
        plot.margin     = margin(20, 20, 20, 20),
        legend.position = "none"
      )
    
    girafe(
      ggobj     = p,
      width_svg  = 7,
      height_svg = 7,
      options   = list(
        opts_hover(css = "fill: rgba(52,151,143,0.4); cursor: pointer;"),
        opts_selection(
          type = "single", 
          only_shiny = FALSE,
          css = "fill: rgba(250,190,0,0.4); stroke: #CD9C02; cursor: pointer;"
        )
      )
    )
  })
  
  # Reactive filtered & enriched table
  filteredDF <- reactive({
    sel_str <- input$vennPlot_selected
    req(!is.null(sel_str) && nzchar(sel_str))
    
    raw_sel    <- strsplit(sel_str, "/", fixed = TRUE)[[1]]
    valid_sets <- c("Testis","Epididymis","Phenotype")
    sel        <- intersect(raw_sel, valid_sets)
    other      <- setdiff(valid_sets, sel)
    
    dfmem <- membershipDF() %>% as.data.frame()
    
    # build logical index
    keep <- rep(TRUE, nrow(dfmem))
    if (length(sel) > 0) {
      keep <- keep & Reduce(`&`, lapply(sel, function(x) dfmem[[x]]))
    }
    if (length(other) > 0) {
      keep <- keep & !Reduce(`|`, lapply(other, function(x) dfmem[[x]]))
    }
    
    out <- dfmem[keep, c("Gene","GeneName")]
    
    # add Testis contribution
    if ("Testis" %in% sel) {
      out$Testis <- "✓"
    }
    # add miRNA for Epididymis
    if ("Epididymis" %in% sel) {
      m <- epi_df %>%
        filter(Gene %in% out$Gene) %>%
        group_by(Gene) %>%
        summarize(miRNA = paste(unique(miRNA), collapse = "; "), .groups="drop")
      out <- merge(out, m, by="Gene", all.x=TRUE)
    }
    # add Phenotype
    if ("Phenotype" %in% sel) {
      p <- pheno_df %>%
        filter(Gene %in% out$Gene) %>%
        group_by(Gene) %>%
        summarize(Phenotype = paste(unique(Phenotype), collapse = "; "), .groups="drop")
      out <- merge(out, p, by="Gene", all.x=TRUE)
    }
    
    out
  })
  
  # Render DT + downloadable
  output$geneTable <- renderDT(
    {
      datatable(
        filteredDF(),
        rownames   = FALSE,
        extensions = 'Buttons',
        options    = list(
          dom = 'Bfrtip',
          buttons = list(
            list(
              extend        = 'copy',
              text          = 'Copy all',
              exportOptions = list(modifier = list(page = 'all'))
            ),
            list(
              extend        = 'csv',
              text          = 'CSV all',
              exportOptions = list(modifier = list(page = 'all'))
            ),
            list(
              extend        = 'excel',
              text          = 'Excel all',
              exportOptions = list(modifier = list(page = 'all'))
            )
          ),
          pageLength = 5
        )
      )
    },
    server = FALSE  # ← render full filteredDF() client-side so Buttons can see all rows
  )
  
  
  output$downloadData <- downloadHandler(
    filename = function() {
      paste0("venn_export_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(filteredDF(), file, row.names = FALSE)
    }
  )

  ########################################
  # In-Silico Data Tab
  ########################################
  
  # reactive filtered tables based on search + type
  filtered_testis <- reactive({
    df <- testis_ipa_df
    if (nzchar(input$testis_search)) {
      df <- df[grepl(input$testis_search, df$Gene, ignore.case = TRUE), ]
    }
    if (length(input$testis_type) > 0) {
      df <- df[df$Type %in% input$testis_type, ]
      }
    df
  })
  filtered_epi <- reactive({
    df <- epi_ipa_df
    if (nzchar(input$epi_search)) {
      df <- df[grepl(input$epi_search, df$Gene, ignore.case = TRUE), ]
    }
    if (length(input$epi_type) > 0) {
      df <- df[df$Type %in% input$epi_type, ]
      }
    df
  })
  
  # render the DTs (pageLength = 5, centered)
  output$testis_table <- renderDT({
  datatable(
    filtered_testis(),
    options = list(
      pageLength = 3,
      columnDefs = list(list(className = 'dt-center', targets = "_all"))
    )
  )
})

output$epi_table <- renderDT({
  datatable(
    filtered_epi(),
    options = list(
      pageLength = 3,
      columnDefs = list(list(className = 'dt-center', targets = "_all"))
    )
  )
})

# Download handler for Testis (annotated with Pathways & Functions)
  output$download_testis <- downloadHandler(
    filename = function() paste0("Testis_IPA_annotated_", Sys.Date(), ".csv"),
    content = function(file) {
      df_out <- filtered_testis() %>%
        rowwise() %>%
        mutate(
          Pathways  = annotate_gene(Gene, testis_pathways_df,  "Pathway"),
          Functions = annotate_gene(Gene, testis_functions_df, "Function")
        ) %>%
        ungroup()
      write.csv(df_out, file, row.names = FALSE)
    }
  )

  # Download handler for Epididymis (annotated with Pathways & Functions)
  output$download_epi <- downloadHandler(
    filename = function() paste0("Epididymis_IPA_annotated_", Sys.Date(), ".csv"),
    content = function(file) {
      df_out <- filtered_epi() %>%
        rowwise() %>%
        mutate(
          Pathways  = annotate_gene(Gene, epi_pathways_df,  "Pathway"),
          Functions = annotate_gene(Gene, epi_functions_df, "Function")
        ) %>%
        ungroup()
      write.csv(df_out, file, row.names = FALSE)
    }
  )
  
  # helper: subset by semicolon-split Genes
  subset_heatmap <- function(hm_df, gene_vec) {
    want <- toupper(gene_vec)
    keep <- sapply(hm_df$Genes, function(gstr) {
      genes_in_row <- toupper(strsplit(gstr, ";")[[1]])
      any(genes_in_row %in% want)
    })
    hm_df[keep, , drop = FALSE]
  }
  
  # common theme tweaks for all four heatmaps
  base_theme <- theme_minimal() +
    theme(
      axis.text.x  = element_blank(),
      axis.ticks.x = element_blank(),
      axis.title   = element_blank(),
      plot.title   = element_text(hjust = 0.5)
    )
  
  # Testis Pathways (top 10, no ties)
  output$testis_pathways_heatmap <- renderPlotly({
    df <- subset_heatmap(testis_pathways_df, filtered_testis()$Gene) %>%
      slice_max(pval_log10, n = 10, with_ties = FALSE)
      max_val <- max(df$pval_log10, na.rm = TRUE)
    
    gg <- ggplot(df, aes(x=1, y=reorder(Pathway, pval_log10), fill=pval_log10)) +
      geom_tile(color="white") +
      scale_fill_gradient(low="#ccebc5", high="#00441b", limits = c(1.3, max_val), breaks = c(1.3, max_val), labels = function(x) sprintf("%.1f", x)) +
      labs(title="Testis Pathways") +
      base_theme
    
    ggplotly(gg, tooltip = c("y","fill","Genes"))
  })
  
  # Testis Functions
  output$testis_functions_heatmap <- renderPlotly({
    df <- subset_heatmap(testis_functions_df, filtered_testis()$Gene) %>%
      slice_max(pval_log10, n = 10, with_ties = FALSE)
      max_val <- max(df$pval_log10, na.rm = TRUE)
    
    gg <- ggplot(df, aes(x=1, y=reorder(Function, pval_log10), fill=pval_log10)) +
      geom_tile(color="white") +
      scale_fill_gradient(low="#fee0d2", high="#de2d26", limits = c(1.3, max_val), breaks = c(1.3, max_val), labels = function(x) sprintf("%.1f", x)) +
      labs(title="Testis Functions") +
      base_theme
    
    ggplotly(gg, tooltip = c("y","fill","Genes"))
  })
  
  # Epididymis Pathways
  output$epi_pathways_heatmap <- renderPlotly({
    df <- subset_heatmap(epi_pathways_df, filtered_epi()$Gene) %>%
      slice_max(pval_log10, n = 10, with_ties = FALSE)
      max_val <- max(df$pval_log10, na.rm = TRUE)
    
    gg <- ggplot(df, aes(x=1, y=reorder(Pathway, pval_log10), fill=pval_log10)) +
      geom_tile(color="white") +
      scale_fill_gradient(low="#ccebc5", high="#00441b", limits = c(1.3, max_val), breaks = c(1.3, max_val), labels = function(x) sprintf("%.1f", x)) +
      labs(title="Epididymis Pathways") +
      base_theme
    
    ggplotly(gg, tooltip = c("y","fill","Genes"))
  })
  
  # Epididymis Functions
  output$epi_functions_heatmap <- renderPlotly({
    df <- subset_heatmap(epi_functions_df, filtered_epi()$Gene) %>%
      slice_max(pval_log10, n = 10, with_ties = FALSE)
      max_val <- max(df$pval_log10, na.rm = TRUE)
    
    gg <- ggplot(df, aes(x=1, y=reorder(Function, pval_log10), fill=pval_log10)) +
      geom_tile(color="white") +
      scale_fill_gradient(low="#fee0d2", high="#de2d26", limits = c(1.3, max_val), breaks = c(1.3, max_val), labels = function(x) sprintf("%.1f", x)) +
      labs(title="Epididymis Functions") +
      base_theme
    
    ggplotly(gg, tooltip = c("y","fill","Genes"))
  })
  }

#Launch the app
shinyApp(ui, server)

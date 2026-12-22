
mod_mfa_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Multiple Factor Analysis (MFA)"),
    hr(),
    p("The number of dimensions to retain for the MFA (ncp) is dynamically selected based on what the data can support, but capped at 30. All retained dimensions are used in the PERMANOVA analysis."),
    p("If you use this module, please cite: Grismer, L. L. (2025). Introducing multiple factor analysis (MFA) as a diagnostic taxonomic tool complementing principal component analysis (PCA). ZooKeys, 1248, 93–109."),
    br(),
    tabsetPanel(id = ns("mfa_main_tabs"), 
                tabPanel("MFA Analysis & Results", 
                         br(),
                         hr(),
                         h4("MFA Configuration: Create and Assign Traits to Groups"),
                         p("Create custom groups (e.g., meristic, morphometric, bodyshape, color, etc) and assign traits to them. Each group must only contain one type of data (e.g., numerical or categorical. Do not mix numerical and categorical data in a single group). You can create multiple numerical or categorical groups as long as each group contains only a single type of data. Unselected traits will be excluded from the MFA."),
                         p(strong("Note 1:"), "If allometric correction was performed on morphometric data, it will automatically be used in the MFA. Otherwise, all traits will come from raw combined data."),
                         p(strong("Note 2:"), "At least 2 groups must be created."),
                         uiOutput(ns("variable_group_selection")),
                         br(),
                         actionButton(ns("perform_mfa"), "Perform MFA", icon = icon("play"), class = "btn-primary"),
                         br(),
                         textOutput(ns("mfa_status_message")), 
                         br(),
                         hr(),
                         h4("MFA Results Tables"),
                         tabsetPanel(
                           tabPanel("Eigenvalues",
                                    DTOutput(ns("mfa_eigen_table"))
                           ),
                           tabPanel("Group Contributions",
                                    DTOutput(ns("mfa_group_contrib_table"))
                           ),
                           tabPanel("Quantitative Variable Contributions",
                                    DTOutput(ns("mfa_quanti_contrib_table"))
                           ),
                           
                           tabPanel("Individuals Coordinates",
                                    DTOutput(ns("mfa_ind_coord_table"))
                           )
                         ),
                         br(),
                         downloadButton(ns("download_all_mfa_results"), "Download All MFA Tables"),
                         hr()
                ), 
                
                tabPanel("PERMANOVA and Dispersion Analysis on MFA Scores", 
                         br(),
                         h4("PERMANOVA and Dispersion Analysis on MFA Scores"),
                         p("PERMANOVA (Permutational Multivariate Analysis of Variance) tests whether groups differ",
                           "significantly in", strong("centroid position"), "in multivariate trait space — i.e. whether groups",
                           "occupy different regions on average. A significant result (p < 0.05) indicates that at least one",
                           "pair of groups differs, and the R² value quantifies the proportion of total multivariate variance",
                           "explained by group membership (effect size)."),
                         p("However, PERMANOVA is sensitive to heterogeneity in", strong("dispersion"),
                           "(within-group spread). If groups differ in how variable they are — rather than in where their",
                           "centroids lie — PERMANOVA may still return a significant result, making interpretation ambiguous.",
                           "For this reason, a", strong("dispersion analysis (betadisper)"), "is run alongside PERMANOVA as an",
                           "assumption check. Homogeneous dispersion (betadisper p > 0.05) supports a clean centroid-based",
                           "interpretation of a significant PERMANOVA; heterogeneous dispersion (p < 0.05) warrants caution."),
                         p("The tabs below present: (1) the overall PERMANOVA result, (2) pairwise PERMANOVA comparisons between groups,",
                           "(3) dispersion analysis (betadisper), (4) pairwise dispersion comparisons (Tukey HSD on distances-to-centroid),",
                           "(5) pairwise centroid distances as a magnitude measure, (6) a consolidated pairwise summary joining PERMANOVA and",
                           "BetaDisper results, and (7) a joint interpretation guide.",
                           "All analyses operate on the MFA individual coordinates (scores)."),
                         
                         fluidRow(
                           column(6, numericInput(ns("permanova_permutations_mfa"), "Number of Permutations:", value = 10000, min = 100, step = 100))
                           # column(6, selectInput(ns("permanova_distance_method_mfa"), "Distance Method:",
                           #                       choices = c("euclidean", "manhattan", "bray", "jaccard", "altGower"),
                           #                       selected = "euclidean"))
                         ),
                         actionButton(ns("run_permanova_mfa"), "Run PERMANOVA and Dispersion Analysis on MFA Scores", icon = icon("play"), class = "btn-primary"),
                         br(), br(),
                         
                         tabsetPanel(
                           tabPanel("Main PERMANOVA",
                                    br(),
                                    verbatimTextOutput(ns("permanova_main_results_mfa"))
                           ),
                           tabPanel("Pairwise PERMANOVA",
                                    br(),
                                    p(em("Tests whether group ", strong("centroids"), " differ significantly in MFA space,",
                                         " i.e. whether groups occupy different locations. This is distinct from the pairwise dispersion",
                                         " comparisons below, which test whether groups differ in their", strong("spread"),
                                         " around those centroids.")),
                                    p("Pairwise PERMANOVA p-values are adjusted using the Bonferroni correction."),
                                    DTOutput(ns("permanova_pairwise_results_mfa"))
                           ),
                           tabPanel("BetaDisper",
                                    br(),
                                    p("Tests the homogeneity of multivariate dispersions (spread around group centroids) using ",
                                      code("vegan::betadisper()"), ". A significant result indicates groups differ in within-group spread,",
                                      " which is an important assumption of PERMANOVA."),
                                    verbatimTextOutput(ns("betadisper_results_mfa"))
                           ),
                           tabPanel("Pairwise Dispersion",
                                    br(),
                                    p(em(strong("Note:"), "This Tukey HSD tests for significant differences in within-group",
                                         strong("dispersion"), "(spread around each group centroid) between pairs of groups.",
                                         "It is", strong("not"), "a post-hoc test for group mean differences.")),
                                    DTOutput(ns("betadisper_tukey_results_mfa"))
                           ),
                           tabPanel("Centroid Distances",
                                    br(),
                                    p("Euclidean distances between arithmetic group centroids calculated across the full MFA score space used for PERMANOVA. These multivariate distances may differ from centroid distances shown in the MFA visualization, which are calculated only from the two displayed dimensions."),
                                    DTOutput(ns("centroid_dist_results_mfa"))
                           ),
                           tabPanel("Consolidated Summary",
                                    br(),
                                    p("Joint view of pairwise PERMANOVA and dispersion results for every taxon pair, sorted by R2 (descending).",
                                      " A non-significant BetaDisper p (adj.) confirms that significant PERMANOVA results reflect centroid",
                                      " differences rather than dispersion heterogeneity."),
                                    DTOutput(ns("consolidated_pairwise_mfa"))
                           )
                         ),
                         br(),
                         downloadButton(ns("download_all_permanova_mfa"), "Download All PERMANOVA Tables"),
                         hr(),
                         
                         h5("Interpreting Results Together:"),
                         
                         p("PERMANOVA significance alone is not sufficient to conclude divergence. The three analyses above",
                           "should be interpreted jointly. The table below summarises how combinations of results bear on",
                           "evidence for morphological divergence between groups."),
                         tags$p(
                           style = "font-size: 0.9em;",
                           strong("Betadisper convention (note the counterintuitive direction):"), br(),
                           "— ", strong("Homogeneous"), "(p > 0.05): groups have similar within-group spread — assumption of PERMANOVA met.", br(),
                           "— ", strong("Heterogeneous"), "(p < 0.05): groups differ significantly in within-group spread — assumption violated.", br(),
                           "Unlike most tests in this module where significance is the target, a ", em("non-significant"),
                           " betadisper result is the desirable outcome for clean PERMANOVA interpretation."
                         ),
                         tags$table(
                           class = "table table-bordered table-condensed",
                           style = "font-size: 0.9em; margin-top: 10px;",
                           tags$thead(
                             tags$tr(
                               tags$th("PERMANOVA"), tags$th("Betadisper"), tags$th("Centroid distance"), tags$th("Interpretation")
                             )
                           ),
                           tags$tbody(
                             tags$tr(
                               tags$td("Significant"), tags$td("Non-significant (Homogeneous)"), tags$td("Large"),
                               tags$td("Clean divergence — groups differ in location, not spread. Strongest evidence for divergence.")
                             ),
                             tags$tr(
                               tags$td("Significant"), tags$td("Significant (Heterogeneous)"), tags$td("Large"),
                               tags$td("Divergence likely real but complicated by unequal spread — interpret with caution.")
                             ),
                             tags$tr(
                               tags$td("Significant"), tags$td("Significant (Heterogeneous)"), tags$td("Small"),
                               tags$td("Significance may be driven by dispersion differences, not centroid displacement — weak evidence for divergence.")
                             ),
                             tags$tr(
                               tags$td("Non-significant"), tags$td("Non-significant (Homogeneous)"), tags$td("Small"),
                               tags$td("Groups are not distinguishable in multivariate trait space — no support for divergence.")
                             ),
                             tags$tr(
                               tags$td("Non-significant"), tags$td("Significant (Heterogeneous)"), tags$td("Small"),
                               tags$td("Groups overlap in centroid space but differ in variability — possibly one group is more morphologically variable than the other.")
                             )
                           )
                         ),
                         br(),
                         hr()
                ),
                
    ) 
  )
}

mod_mfa_server <- function(id, raw_combined_data_r, allometry_adjusted_data_r, specimen_ids_r = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    mfa_specimen_ids_r <- reactiveVal(NULL)
    mfa_results_r <- reactiveVal(NULL) 
    mfa_data_for_analysis_r <- reactiveVal(NULL)
    mfa_status_message_r <- reactiveVal("Make sure at least 2 groups are created.")
    
    # Stores user-defined custom trait groupings
    custom_trait_groups <- reactiveValues(groups = list())
    
    # Reactive values for PERMANOVA results
    permanova_main_mfa_results_r <- reactiveVal(NULL)
    permanova_pairwise_mfa_results_r <- reactiveVal(NULL)
    betadisper_mfa_results_r <- reactiveVal(NULL)
    centroid_dist_mfa_r <- reactiveVal(NULL)
    
    # Reactive values for BEDDA
    mfa_hypothesis_data       <- reactiveVal(NULL)   # hypothesis testing
    mfa_bedda_results         <- reactiveVal(NULL)   # hypothesis testing results
    mfa_bedda_dim_info        <- reactiveVal(NULL)   # dim snapshot from last run
    mfa_bedda_unsup_results   <- reactiveVal(NULL)   # unsupervised clustering results
    mfa_bedda_sup_results     <- reactiveVal(NULL)   # supervised clustering results
    mfa_bedda_boruta_results  <- reactiveVal(NULL)   # Boruta diagnostic characters
    
    # UI to display the MFA status message
    output$mfa_status_message <- renderText({
      mfa_status_message_r()
    })
    
    # Reactive for the ultimate data used for trait display and MFA
    data_for_mfa_source_r <- reactive({
      data_to_use <- NULL
      if (!is.null(allometry_adjusted_data_r()) && nrow(allometry_adjusted_data_r()) > 0) {
        data_to_use <- allometry_adjusted_data_r()
      } else if (!is.null(raw_combined_data_r()) && !is.null(raw_combined_data_r()$data) && nrow(raw_combined_data_r()$data) > 0) {
        data_to_use <- raw_combined_data_r()$data
      } else {
      }
      return(data_to_use)
    })
    
    # Reactive for the group/species column name (first column)
    group_col_name_r <- reactive({
      df <- data_for_mfa_source_r()
      req(df)
      col_name <- names(df)[1]
      col_name
    })
    
    # UI to display the identified group variable
    output$group_variable_display <- renderUI({
      req(group_col_name_r())
      p(strong("Species/Group Identifier Column:"), tags$code(group_col_name_r()))
    })
    
    # UI to inform the user about the data source (raw or allometry-adjusted)
    output$data_source_status <- renderUI({
      NULL  # Remove all messaging about data source
    })
    
    
    # Reactive for all potential traits (excluding the group column)
    all_numeric_and_factor_traits_r <- reactive({
      df <- data_for_mfa_source_r()
      req(df, ncol(df) > 1) # Ensure df exists and has more than just the group column
      
      group_col <- group_col_name_r()
      if (is.null(group_col)) return(character(0))
      
      traits <- names(df)[!names(df) %in% group_col]
      
      # Filter to only include numeric or factor/character columns
      valid_traits <- traits[sapply(df[traits], function(x) is.numeric(x) || is.factor(x) || is.character(x))]
      return(valid_traits)
    })
    
    trait_group_df_r <- reactive({
      map_dfr(names(custom_trait_groups$groups), function(group_name) {
        tibble(Variable = custom_trait_groups$groups[[group_name]], Type = group_name)
      })
    })
    
    # Dynamic UI for variable group inputs 
    output$variable_group_selection <- renderUI({
      all_traits <- all_numeric_and_factor_traits_r()
      if (length(all_traits) == 0) {
        return(p("No valid traits found in the dataset for MFA. Please ensure your data is loaded and contains numeric or categorical columns besides the species identifier."))
      }
      
      tagList(
        h5(strong("Create groups and assign traits to them:")),
        textInput(ns("new_group_name"), "Group Name:", placeholder = "e.g., ShapeTraits"),
        uiOutput(ns("trait_selector_ui")),
        actionButton(ns("add_group"), "Add to Group", class = "btn-success mt-2"),
        actionButton(ns("reset_groups"), "Reset All Groups", class = "btn-danger mt-2"),
        hr(),
        h5("Current Groups and Assigned Traits:"),
        uiOutput(ns("current_group_display"))
      )
    })
    
    output$trait_selector_ui <- renderUI({
      all_traits <- all_numeric_and_factor_traits_r()
      already_assigned <- unlist(custom_trait_groups$groups)
      available_traits <- setdiff(all_traits, already_assigned)
      
      if (length(available_traits) == 0) {
        return(p("All traits have been assigned to groups."))
      }
      
      checkboxGroupInput(ns("new_group_traits"), "Select Traits for This Group:",
                         choices = available_traits,
                         inline = TRUE)
    })
    
    observeEvent(input$add_group, {
      req(input$new_group_name, input$new_group_traits)
      group_name <- input$new_group_name
      traits <- input$new_group_traits
      
      # Prevent trait overlap across groups
      existing_traits <- unlist(custom_trait_groups$groups)
      if (any(traits %in% existing_traits)) {
        showNotification("Some traits already assigned to another group. Please resolve overlap first.", type = "error")
        return()
      }
      
      custom_trait_groups$groups[[group_name]] <- traits
    })
    
    observeEvent(input$reset_groups, {
      custom_trait_groups$groups <- list()
    })
    
    output$current_group_display <- renderUI({
      if (length(custom_trait_groups$groups) == 0) {
        return(p("No groups defined yet."))
      }
      
      tagList(
        lapply(names(custom_trait_groups$groups), function(group_name) {
          traits <- custom_trait_groups$groups[[group_name]]
          div(strong(group_name), ": ", paste(traits, collapse = ", "))
        })
      )
    })
    
    observeEvent(input$perform_mfa, {
      
      # Reset status message
      mfa_status_message_r("Performing MFA...")
      mfa_results_r(NULL) # Clear previous results
      mfa_specimen_ids_r(NULL)
      permanova_main_mfa_results_r(NULL) # Clear PERMANOVA results
      permanova_pairwise_mfa_results_r(NULL) # Clear PERMANOVA results
      
      df <- data_for_mfa_source_r()
      if (is.null(df)) {
        mfa_status_message_r("Error: No data available for MFA. Please upload data first.")
        return()
      }
      
      group_col <- group_col_name_r()
      if (is.null(group_col)) {
        mfa_status_message_r("Error: Group/Species column not identified.")
        return()
      }
      
      # Get selected traits from UI inputs
      group_map <- custom_trait_groups$groups
      all_active_traits <- unlist(group_map)
      
      group_map <- custom_trait_groups$groups
      all_active_traits <- unlist(group_map)
      
      print(custom_trait_groups$groups)
      
      
      missing_traits <- setdiff(all_active_traits, names(df))
      if (length(missing_traits) > 0) {
        mfa_status_message_r(paste0("Internal Error: The following traits were selected but not found in the dataset: ", paste(missing_traits, collapse = ", ")))
        return()
      }
      
      
      if (length(all_active_traits) == 0) {
        mfa_status_message_r("Warning: Please define at least one group with traits for MFA.")
        return()
      }
      
      if (length(unique(all_active_traits)) != length(all_active_traits)) {
        mfa_status_message_r("Error: A trait appears in more than one group. Please ensure each trait is assigned to only one group.")
        return()
      }
      
      ## DEBUG check
      missing_traits <- setdiff(all_active_traits, names(df))
      if (length(missing_traits) > 0) {
        mfa_status_message_r(paste0("Internal Error: The following traits were selected but not found in the dataset: ", paste(missing_traits, collapse = ", ")))
        return()
      }
      
      # Subset to selected columns + group/species column
      cols_to_select <- unique(c(group_col, all_active_traits))
      missing_traits <- setdiff(cols_to_select, names(df))
      if (length(missing_traits) > 0) {
        mfa_status_message_r(paste0("Internal Error: The following traits were selected but not found in the dataset: ", paste(missing_traits, collapse = ", ")))
        return()
      }
      
      data_for_mfa <- df[, cols_to_select, drop = FALSE]
      
      # Data Type Coercion and Validation
      # Ensure the species column is a factor for MFA
      if (!is.factor(data_for_mfa[[group_col]])) {
        data_for_mfa[[group_col]] <- as.factor(data_for_mfa[[group_col]])
      }
      if (nlevels(data_for_mfa[[group_col]]) < 2) {
        mfa_status_message_r(paste0("Error: The Species/Group column '", group_col, "' has fewer than two unique levels. MFA requires at least two groups."))
        return()
      }
      
      # Unified trait coercion based on user-defined groups
      for (group_name in names(group_map)) {
        trait_list <- group_map[[group_name]]
        
        # Determine if group is numeric
        is_numeric_group <- all(sapply(df[trait_list], is.numeric))
        
        for (col in trait_list) {
          if (!col %in% names(data_for_mfa)) {
            mfa_status_message_r(paste0("Internal Error: Trait '", col, "' not found in data_for_mfa."))
            return()
          }
          
          if (is_numeric_group) {
            if (!is.numeric(data_for_mfa[[col]])) {
              temp_col <- suppressWarnings(as.numeric(data_for_mfa[[col]]))
              
              if (length(temp_col) != nrow(data_for_mfa) || any(is.na(temp_col) & !is.na(data_for_mfa[[col]]))) {
                mfa_status_message_r(paste0("Error: Trait '", col, "' in group '", group_name,
                                            "' could not be safely coerced to numeric. Please clean your data."))
                return()
              }
              
              data_for_mfa[[col]] <- temp_col
            }
          } else {
            if (!is.factor(data_for_mfa[[col]])) {
              data_for_mfa[[col]] <- as.factor(data_for_mfa[[col]])
            }
            if (nlevels(data_for_mfa[[col]]) < 2) {
              mfa_status_message_r(paste0("Warning: Trait '", col, "' in group '", group_name,
                                          "' has fewer than two unique levels. It may not contribute meaningfully to MFA."))
            }
          }
        }
      }
      
      # Check for missing values AFTER all type conversions
      if (any(is.na(data_for_mfa))) {
        mfa_status_message_r("Error: Missing values detected in selected traits after type conversion. MFA requires complete cases. Please clean your data first (e.g., using 'Impute Missing Data' module).")
        return()
      }
      
      # Initialize MFA parameters
      group_lengths <- c(1, sapply(group_map, length))  # first is species
      group_names   <- c(group_col, names(group_map))
      group_types   <- c("n", sapply(group_map, function(traits) {
        if (all(sapply(df[traits], is.numeric))) {
          return("s")  # quantitative
        } else {
          return("n")  # nominal
        }
      }))
      
      # Final validation for MFA input
      if (sum(group_lengths) != ncol(data_for_mfa)) {
        mfa_status_message_r(paste0("Internal error: Mismatch between selected variables and group configuration for MFA. Sum of group lengths (", sum(group_lengths), ") does not match number of columns in data (", ncol(data_for_mfa), "). Please report this issue."))
        return()
      }
      # If only species is selected as a group, and no other active traits
      if (length(group_lengths) == 1 && group_lengths[1] == 1 && group_names[1] == group_col) {
        mfa_status_message_r("Warning: Only the species/group column was detected. Please select additional active traits for MFA.")
        return()
      }
      
      message("MFA is about to be performed...") 
      
      ## ncp selection
      # Active trait columns (exclude the supplementary species/group column)
      active_cols <- setdiff(names(data_for_mfa), group_col)
      
      # Effective dimensionality contributed by active variables:
      # - numeric variables contribute 1 df each
      # - factors contribute (levels - 1) df each (MCA-style)
      p_quanti <- sum(sapply(data_for_mfa[active_cols], is.numeric))
      p_quali  <- sum(sapply(data_for_mfa[active_cols], function(x) {
        if (is.factor(x)) max(0, nlevels(x) - 1) else 0
      }))
      
      # Rank is limited by both the variables' effective df and sample size (n - 1)
      n         <- nrow(data_for_mfa)
      rank_max  <- max(1, min(n - 1, p_quanti + p_quali))
      
      # Practical ceiling to keep objects/UI snappy; tweak if you like
      ncp_cap     <- 30
      ncp_to_use  <- min(rank_max, ncp_cap)
      message(sprintf("MFA: using ncp = %d (rank_max = %d, cap = %d)", ncp_to_use, rank_max, ncp_cap))
      ## --- end ncp selection ---
      
      # Perform MFA
      mfa_res <- tryCatch({
        FactoMineR::MFA(
          base = data_for_mfa,
          group = group_lengths,
          type = group_types,
          name.group = group_names,
          num.group.sup = 1, # Designate the first group (species) as supplementary
          ncp = ncp_to_use,
          graph = FALSE
        )
      }, error = function(e) {
        mfa_status_message_r(paste("MFA failed:", e$message))
        message("MFA failed with error:", e$message) 
        mfa_results_r(NULL)
        return(NULL)
      })
      
      ids <- if (!is.null(specimen_ids_r)) specimen_ids_r() else NULL
      if (is.null(ids) || length(ids) != nrow(data_for_mfa))
        ids <- as.character(seq_len(nrow(data_for_mfa)))
      mfa_specimen_ids_r(as.character(ids))
      mfa_data_for_analysis_r(data_for_mfa)
      mfa_results_r(mfa_res) 
      
      if (!is.null(mfa_res)) {
        mfa_status_message_r("MFA performed successfully! See results below.")
        message("MFA performed successfully!") 
      }
    })
    
    # MFA Results Outputs
    
    output$mfa_results_output <- renderUI({
      mfa_res <- mfa_results_r()
      if (is.null(mfa_res)) {
        return(p("MFA results will appear here after analysis. Ensure you have configured traits and clicked 'Perform MFA'."))
      }
      
      tagList(
        tabsetPanel(
          tabPanel("Eigenvalues",
                   DTOutput(ns("mfa_eigen_table"))
          ),
          tabPanel("Group Contributions",
                   DTOutput(ns("mfa_group_contrib_table"))
          ),
          tabPanel("Quantitative Variable Contributions",
                   DTOutput(ns("mfa_quanti_contrib_table"))
          ),
          
          tabPanel("Individuals Coordinates",
                   DTOutput(ns("mfa_ind_coord_table"))
          )
        ),
        br(),
        downloadButton(ns("download_all_mfa_results"), "Download All MFA Tables"),
        hr()
      )
    })
    
    # Individual result tables
    output$mfa_eigen_table <- renderDT({
      req(mfa_results_r())
      eig_df <- as.data.frame(mfa_results_r()$eig)
      colnames(eig_df) <- c("Eigenvalue", "Percentage of variance", "Cumulative percentage of variance")
      datatable(round(eig_df, 3), options = list(dom = 't', scrollX = TRUE))
    })
    
    output$mfa_group_contrib_table <- renderDT({
      req(mfa_results_r(), mfa_results_r()$group$contrib)
      contrib_df <- as.data.frame(mfa_results_r()$group$contrib)
      datatable(round(contrib_df, 3), options = list(dom = 'tip', scrollX = TRUE))
    })
    
    # Separate Quantitative Variable Contributions table
    output$mfa_quanti_contrib_table <- renderDT({
      req(mfa_results_r())
      mfa_res <- mfa_results_r()
      if (!is.null(mfa_res$quanti.var) && !is.null(mfa_res$quanti.var$contrib)) {
        quanti_df <- as.data.frame(mfa_res$quanti.var$contrib)
        datatable(round(quanti_df, 3), options = list(dom = 'tip', scrollX = TRUE))
      } else {
        datatable(data.frame(Message = "No quantitative variables selected or contributions available."), options = list(dom = 't'))
      }
    })
    
    output$mfa_ind_coord_table <- renderDT({
      req(mfa_results_r(), mfa_results_r()$ind$coord)
      ind_coord_df <- as.data.frame(mfa_results_r()$ind$coord)
      datatable(round(ind_coord_df, 3), options = list(dom = 'tip', scrollX = TRUE))
    })
    
    # Download All MFA Results
    output$download_all_mfa_results <- downloadHandler(
      filename = function() paste0("mfa_results_", Sys.Date(), ".zip"),
      content = function(file) {
        req(mfa_results_r())
        mfa_res <- mfa_results_r()
        
        owd <- setwd(tempdir()); on.exit(setwd(owd))
        files_to_zip <- c()
        
        # helper: safely suffix colnames if object exists and has columns
        suffix_df <- function(x, suffix) {
          if (is.null(x)) return(NULL)
          df <- as.data.frame(x)
          if (NCOL(df) == 0) return(NULL)
          names(df) <- paste0(names(df), suffix)
          df
        }
        
        # 1) Eigenvalues
        if (!is.null(mfa_res$eig) && NCOL(mfa_res$eig) > 0) {
          eig_df <- as.data.frame(mfa_res$eig)
          colnames(eig_df) <- c("Eigenvalue","Percentage of variance","Cumulative percentage of variance")
          write.csv(eig_df, "mfa_eigenvalues.csv", row.names = TRUE)
          files_to_zip <- c(files_to_zip, "mfa_eigenvalues.csv")
        }
        
        # 2) Individuals Coordinates
        if (!is.null(mfa_res$ind$coord) && NCOL(mfa_res$ind$coord) > 0) {
          write.csv(as.data.frame(mfa_res$ind$coord), "mfa_individuals_coordinates.csv", row.names = TRUE)
          files_to_zip <- c(files_to_zip, "mfa_individuals_coordinates.csv")
        }
        
        # 3) Quantitative Variables Summary (Coord, Cos2, Contrib)
        if (!is.null(mfa_res$quanti.var)) {
          parts <- list(
            suffix_df(mfa_res$quanti.var$coord,  "_coord"),
            suffix_df(mfa_res$quanti.var$cos2,   "_cos2"),
            suffix_df(mfa_res$quanti.var$contrib,"_contrib")
          )
          parts <- Filter(Negate(is.null), parts)
          if (length(parts) > 0) {
            quanti_var_df <- dplyr::bind_cols(parts)
            write.csv(quanti_var_df, "mfa_quantitative_variables_summary.csv", row.names = TRUE)
            files_to_zip <- c(files_to_zip, "mfa_quantitative_variables_summary.csv")
          }
        }
        
        # 4) Qualitative Variables Summary (Coord, Cos2, Contrib, V-test)
        if (!is.null(mfa_res$quali.var)) {
          parts_q <- list(
            suffix_df(mfa_res$quali.var$coord,  "_coord"),
            suffix_df(mfa_res$quali.var$cos2,   "_cos2"),
            suffix_df(mfa_res$quali.var$contrib,"_contrib"),
            suffix_df(mfa_res$quali.var$v.test, "_vtest")
          )
          parts_q <- Filter(Negate(is.null), parts_q)
          if (length(parts_q) > 0) {
            quali_var_df <- dplyr::bind_cols(parts_q)
            write.csv(quali_var_df, "mfa_qualitative_variables_summary.csv", row.names = TRUE)
            files_to_zip <- c(files_to_zip, "mfa_qualitative_variables_summary.csv")
          }
        }
        
        # 5) Group Summary (Coord, Cos2, Contrib)
        if (!is.null(mfa_res$group)) {
          parts_g <- list(
            suffix_df(mfa_res$group$coord, "_coord"),
            suffix_df(mfa_res$group$cos2,  "_cos2"),
            suffix_df(mfa_res$group$contrib,"_contrib")
          )
          parts_g <- Filter(Negate(is.null), parts_g)
          if (length(parts_g) > 0) {
            group_df <- dplyr::bind_cols(parts_g)
            write.csv(group_df, "mfa_group_summary.csv", row.names = TRUE)
            files_to_zip <- c(files_to_zip, "mfa_group_summary.csv")
          }
        }
        
        if (length(files_to_zip) > 0) {
          zip(file, files_to_zip, flags = "-j")
        } else {
          # create an info file so the download isn't empty
          writeLines("No MFA result tables were available to export for this run.", con = file)
        }
      }
    )
    
    
    # PERMANOVA on MFA Scores Logic
    observeEvent(input$run_permanova_mfa, {
      if (is.null(mfa_results_r())) {
        showNotification(
          "Please run MFA first before performing PERMANOVA.",
          type = "error", duration = 6
        )
        return()
      }
      
      shinybusy::show_modal_spinner(
        spin = "fading-circle",
        text = "PERMANOVA is running — this may take several minutes..."
      )
      on.exit(shinybusy::remove_modal_spinner())
      
      mfa_res <- mfa_results_r()
      group_col <- group_col_name_r()
      data_for_mfa <- mfa_data_for_analysis_r() # Use the stored data that went into MFA
      
      if (is.null(mfa_res$ind$coord)) {
        showNotification("MFA individuals coordinates not available. Please run MFA first.", type = "error")
        betadisper_mfa_results_r(NULL)
        centroid_dist_mfa_r(NULL)
        return()
      }
      
      # Extract MFA scores (individual coordinates)
      mfa_scores <- as.data.frame(mfa_res$ind$coord)
      
      # Ensure the group column from the original data aligns with the MFA scores
      # The rows of mfa_scores correspond to the rows of data_for_mfa
      if (is.null(data_for_mfa) || !(group_col %in% names(data_for_mfa))) {
        showNotification("Original data or group column not found for PERMANOVA. This is an internal error.", type = "error")
        betadisper_mfa_results_r(NULL)
        centroid_dist_mfa_r(NULL)
        return()
      }
      
      # Extract the group factor from the original data used for MFA
      group_factor <- data_for_mfa[[group_col]]
      
      if (!is.factor(group_factor)) {
        group_factor <- as.factor(group_factor)
      }
      
      if (nlevels(group_factor) < 2) {
        showNotification("PERMANOVA requires at least two groups in the species/group column.", type = "error")
        betadisper_mfa_results_r(NULL)
        centroid_dist_mfa_r(NULL)
        return()
      }
      
      permutations <- input$permanova_permutations_mfa
      distance_method <- "euclidean"
      
      # Main PERMANOVA (adonis2)
      main_permanova_res <- tryCatch({
        adonis2(mfa_scores ~ group_factor, data = data.frame(group_factor = group_factor),
                permutations = permutations, method = distance_method)
      }, error = function(e) {
        showNotification(paste("Error running main PERMANOVA:", e$message), type = "error")
        return(NULL)
      })
      
      permanova_main_mfa_results_r(main_permanova_res)
      
      # Pairwise PERMANOVA — runs unconditionally for all group combinations
      pairwise_permanova_res <- tryCatch({
        group_levels <- levels(group_factor)
        combinations <- combn(group_levels, 2, simplify = FALSE)
        pairwise_results_list <- lapply(combinations, function(pair) {
          sub_data_indices <- which(group_factor %in% pair)
          sub_mfa_scores <- mfa_scores[sub_data_indices, , drop = FALSE]
          sub_group_factor <- factor(group_factor[sub_data_indices])
          
          if (nlevels(sub_group_factor) < 2 || nrow(sub_mfa_scores) < 2) return(NULL)
          
          pairwise_mod <- adonis2(sub_mfa_scores ~ sub_group_factor,
                                  data = data.frame(sub_group_factor = sub_group_factor),
                                  permutations = permutations, method = distance_method)
          data.frame(
            Comparison = paste(pair[1], pair[2], sep = "-"),
            R2         = round(pairwise_mod$R2[1], 4),
            F.value    = round(pairwise_mod$F[1], 4),
            p.value    = pairwise_mod$`Pr(>F)`[1]
          )
        })
        pairwise_results_list <- Filter(Negate(is.null), pairwise_results_list)
        if (length(pairwise_results_list) > 0) {
          res <- do.call(rbind, pairwise_results_list)
          res$p.adjusted <- stats::p.adjust(res$p.value, method = "bonferroni",
                                           n = length(combinations))
          res
        } else NULL
      }, error = function(e) {
        showNotification(paste("Error running pairwise PERMANOVA:", e$message), type = "error")
        return(NULL)
      })
      permanova_pairwise_mfa_results_r(pairwise_permanova_res)
      
      # Betadisper — runs unconditionally as an assumption check for PERMANOVA
      betadisper_capture <- tryCatch({
        dist_mat <- vegan::vegdist(mfa_scores, method = distance_method)
        bd <- vegan::betadisper(dist_mat, group_factor)
        bd_permutest <- vegan::permutest(bd, permutations = permutations, pairwise = TRUE)
        bd_tukey <- if (nlevels(group_factor) > 2) TukeyHSD(bd) else NULL
        list(betadisper = bd, permutest = bd_permutest, tukey = bd_tukey)
      }, error = function(e) {
        showNotification(paste("Warning: betadisper could not be computed:", e$message), type = "warning")
        NULL
      })
      betadisper_mfa_results_r(betadisper_capture)
      
      # Centroid distances — pairwise Euclidean distances between arithmetic
      # group centroids across the full MFA score space used for PERMANOVA
      tryCatch({
        centroid_df <- as.data.frame(mfa_scores)
        centroid_df$Group <- group_factor
        
        centroids <- centroid_df %>%
          dplyr::group_by(Group) %>%
          dplyr::summarise(
            dplyr::across(where(is.numeric), mean),
            .groups = "drop"
          )
        
        centroid_matrix <- as.matrix(
          centroids[, setdiff(names(centroids), "Group"), drop = FALSE]
        )
        rownames(centroid_matrix) <- as.character(centroids$Group)
        
        centroid_dist_mat <- as.matrix(
          stats::dist(centroid_matrix, method = "euclidean")
        )
        centroid_dist_mat <- round(centroid_dist_mat, 4)
        
        centroid_dist_df <- as.data.frame(centroid_dist_mat)
        centroid_dist_df <- cbind(
          Group = rownames(centroid_dist_df),
          centroid_dist_df
        )
        rownames(centroid_dist_df) <- NULL
        
        centroid_dist_mfa_r(centroid_dist_df)
      }, error = function(e) {
        showNotification(
          paste("Warning: could not compute centroid distances:", e$message),
          type = "warning"
        )
        centroid_dist_mfa_r(NULL)
      })
      
      showNotification("PERMANOVA analysis complete. Results are displayed below.", type = "default", duration = 10)
    })
    
    output$permanova_main_results_mfa <- renderPrint({
      req(permanova_main_mfa_results_r())
      permanova_main_mfa_results_r()
    })
    
    output$permanova_pairwise_results_mfa <- renderDT({
      req(permanova_pairwise_mfa_results_r())
      datatable(permanova_pairwise_mfa_results_r(), options = list(pageLength = 10, scrollX = TRUE)) %>%
        DT::formatRound(columns = c("p.value", "p.adjusted"), digits = 4)
    })
    
    output$download_permanova_main_mfa <- downloadHandler(
      filename = function() paste0("permanova_main_mfa_results_", Sys.Date(), ".txt"),
      content = function(file) {
        perm_main <- permanova_main_mfa_results_r()
        if (is.null(perm_main)) { writeLines("No results available.", file); return() }
        capture.output(perm_main, file = file)
      }
    )
    
    output$download_permanova_pairwise_mfa <- downloadHandler(
      filename = function() paste0("permanova_pairwise_mfa_results_", Sys.Date(), ".csv"),
      content = function(file) {
        df <- permanova_pairwise_mfa_results_r()
        if (is.null(df)) { write.csv(data.frame(Message = "No data available."), file, row.names = FALSE); return() }
        write.csv(df, file, row.names = FALSE)
      }
    )
    
    # Betadisper results
    output$betadisper_results_mfa <- renderPrint({
      res <- betadisper_mfa_results_r()
      if (is.null(res)) {
        cat("Dispersion analysis not yet run or could not be computed.\n")
        return()
      }
      bd <- res$betadisper
      pt <- res$permutest
      cat("=== Multivariate Homogeneity of Group Dispersions (betadisper) ===\n\n")
      cat("Average distance to group centroid (within-group spread):\n")
      print(round(bd$group.distances, 4))
      cat("\n--- Permutation test (permutest) ---\n")
      cat("(Pairwise comparisons are shown in the Pairwise Dispersion tab)\n\n")
      print(pt$tab)
    })
    
    output$betadisper_tukey_results_mfa <- renderDT({
      res <- betadisper_mfa_results_r()
      if (is.null(res) || is.null(res$tukey)) {
        return(datatable(
          data.frame(Message = "Pairwise dispersion comparisons are only shown for more than 2 groups."),
          options = list(dom = 't', paging = FALSE, searching = FALSE)
        ))
      }
      tukey_df <- as.data.frame(res$tukey$group) %>%
        tibble::rownames_to_column("Comparison") %>%
        dplyr::rename(diff = diff, lower = lwr, upper = upr, p_adj = `p adj`) %>%
        dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 4)))
      datatable(tukey_df, options = list(dom = 't', paging = FALSE, searching = FALSE))
    })
    
    output$centroid_dist_results_mfa <- renderDT({
      df <- centroid_dist_mfa_r()
      if (is.null(df)) {
        return(datatable(
          data.frame(Message = "Centroid distances not available."),
          options = list(dom = 't', paging = FALSE, searching = FALSE)
        ))
      }
      datatable(df, options = list(dom = 't', paging = FALSE, searching = FALSE), rownames = FALSE)
    })
    
    # ---- Consolidated pairwise summary (PERMANOVA x BetaDisper) ----
    
    consolidated_pairwise_mfa_r <- reactive({
      perm_df <- permanova_pairwise_mfa_results_r()
      bd_res  <- betadisper_mfa_results_r()
      if (is.null(perm_df) || is.null(bd_res)) return(NULL)
      
      sig_stars <- function(p) dplyr::case_when(
        is.na(p) ~ NA_character_, p < 0.001 ~ "***", p < 0.01 ~ "**", p < 0.05 ~ "*", TRUE ~ "ns"
      )
      norm_key <- function(s) paste(sort(strsplit(s, "-", fixed = TRUE)[[1]]), collapse = "-")
      
      if (!is.null(bd_res$tukey)) {
        tukey_df <- as.data.frame(bd_res$tukey$group) %>%
          tibble::rownames_to_column("Comparison") %>%
          dplyr::rename(BD_diff = diff, BD_lower = lwr, BD_upper = upr, BD_p_adj = `p adj`)
        perm_df$key  <- sapply(perm_df$Comparison,  norm_key)
        tukey_df$key <- sapply(tukey_df$Comparison, norm_key)
        merged <- dplyr::inner_join(perm_df, tukey_df, by = "key", suffix = c("", "_bd"))
        if (nrow(merged) == 0) return(NULL)
        merged %>%
          dplyr::mutate(PERMANOVA_sig = sig_stars(p.adjusted), BD_sig = sig_stars(BD_p_adj)) %>%
          dplyr::select(Comparison, F.value, R2, p.value, p.adjusted, PERMANOVA_sig,
                        BD_p_adj, BD_sig) %>%
          dplyr::rename(`F` = F.value, `PERMANOVA p` = p.value, `PERMANOVA p.adj` = p.adjusted, `PERMANOVA sig.` = PERMANOVA_sig,
                        `Betadisper p (adj.)` = BD_p_adj, `Betadisper sig.` = BD_sig) %>%
          dplyr::arrange(dplyr::desc(R2)) %>%
          dplyr::mutate(dplyr::across(c(`F`, R2), ~ round(.x, 4)))
      } else {
        gd <- bd_res$betadisper$group.distances
        bd_diff <- as.numeric(gd[2] - gd[1])
        bd_p    <- bd_res$permutest$tab$`Pr(>F)`[1]
        perm_df %>%
          dplyr::mutate(PERMANOVA_sig = sig_stars(p.adjusted),
                        BD_diff = bd_diff, BD_lower = NA_real_, BD_upper = NA_real_,
                        BD_p_adj = bd_p, BD_sig = sig_stars(bd_p)) %>%
          dplyr::select(Comparison, F.value, R2, p.value, p.adjusted, PERMANOVA_sig,
                        BD_p_adj, BD_sig) %>%
          dplyr::rename(`F` = F.value, `PERMANOVA p` = p.value, `PERMANOVA p.adj` = p.adjusted, `PERMANOVA sig.` = PERMANOVA_sig,
                        `Betadisper p (adj.)` = BD_p_adj, `Betadisper sig.` = BD_sig) %>%
          dplyr::mutate(dplyr::across(c(`F`, R2), ~ round(.x, 4)))
      }
    })
    
    output$consolidated_pairwise_mfa <- renderDT({
      df <- consolidated_pairwise_mfa_r()
      if (is.null(df) || nrow(df) == 0) {
        return(datatable(
          data.frame(Message = "Consolidated table unavailable. Run both PERMANOVA and BetaDisper first."),
          options = list(dom = 't', paging = FALSE, searching = FALSE)
        ))
      }
      datatable(df, rownames = FALSE, options = list(dom = 'tip', pageLength = 25, scrollX = TRUE)) %>%
        DT::formatRound(columns = c("PERMANOVA p", "PERMANOVA p.adj", "Betadisper p (adj.)"), digits = 4)
    })
    
    output$download_all_permanova_mfa <- downloadHandler(
      filename = function() paste0("permanova_results_mfa_", Sys.Date(), ".zip"),
      content = function(file) {
        tmpdir <- tempdir()
        files  <- c()
        
        perm_main <- permanova_main_mfa_results_r()
        if (!is.null(perm_main)) {
          f <- file.path(tmpdir, paste0("permanova_main_mfa_", Sys.Date(), ".txt"))
          capture.output(perm_main, file = f)
          files <- c(files, f)
        }
        
        perm_pair <- permanova_pairwise_mfa_results_r()
        if (!is.null(perm_pair)) {
          f <- file.path(tmpdir, paste0("permanova_pairwise_mfa_", Sys.Date(), ".csv"))
          write.csv(perm_pair, f, row.names = FALSE)
          files <- c(files, f)
        }
        
        bd <- betadisper_mfa_results_r()
        if (!is.null(bd)) {
          f <- file.path(tmpdir, paste0("betadisper_mfa_", Sys.Date(), ".txt"))
          sink(f)
          cat("=== Multivariate Homogeneity of Group Dispersions (betadisper) ===\n\n")
          cat("Average distance to group centroid:\n")
          print(round(bd$betadisper$group.distances, 4))
          cat("\n--- Permutation test ---\n")
          print(bd$permutest$tab)
          if (!is.null(bd$tukey)) {
            cat("\n--- Pairwise Tukey HSD on dispersions ---\n")
            print(bd$tukey)
          }
          sink()
          files <- c(files, f)
          
          if (!is.null(bd$tukey)) {
            f <- file.path(tmpdir, paste0("betadisper_pairwise_mfa_", Sys.Date(), ".csv"))
            tukey_df <- as.data.frame(bd$tukey$group) %>%
              tibble::rownames_to_column("Comparison") %>%
              dplyr::rename(diff = diff, lower = lwr, upper = upr, p_adj = `p adj`)
            write.csv(tukey_df, f, row.names = FALSE)
            files <- c(files, f)
          }
        }
        
        df_cent <- centroid_dist_mfa_r()
        if (!is.null(df_cent)) {
          f <- file.path(tmpdir, paste0("centroid_distances_mfa_", Sys.Date(), ".csv"))
          write.csv(df_cent, f, row.names = FALSE)
          files <- c(files, f)
        }
        
        df_cons <- consolidated_pairwise_mfa_r()
        if (!is.null(df_cons)) {
          f <- file.path(tmpdir, paste0("consolidated_pairwise_mfa_", Sys.Date(), ".csv"))
          write.csv(df_cons, f, row.names = FALSE)
          files <- c(files, f)
        }
        
        zip(file, files, flags = "-j")
      }
    )
    
    ## ============================================================================
    
    return(list(
      mfa_results_r             = mfa_results_r,
      mfa_specimen_ids_r        = mfa_specimen_ids_r,
      trait_group_df_r          = trait_group_df_r,
      mfa_hypothesis_data_r     = mfa_hypothesis_data,
      mfa_data_for_analysis_r   = mfa_data_for_analysis_r
    ))
  })
}

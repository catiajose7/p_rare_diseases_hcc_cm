# Load the packages
library(readxl)
library(ggplot2)
library(dplyr)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(ggrepel)
library(stringr)
library(tools)
library(tidyr)
library(ggVennDiagram)
library(janitor)
library(UpSetR)

# Load world map only once
world <- ne_countries(scale = "medium", returnclass = "sf")

# 1. Set the base working directory
print("########## 1. Set work directory ##########")
base_dir <- "/home/catia/projects/p_rare_diseases_hcc_cm/"
setwd(base_dir)
print(paste("Working Directory:", getwd()))

# 2. Set paths
print("########## 2. Set my_path in working directory ##########")
rawdata_path <- paste0(base_dir, "rawdata/percentage_of_articles/")
rawdata_clinical_management_path <- paste0(rawdata_path, "clinical_management")
rawdata_health_care_coordination_path <- paste0(rawdata_path, "health_care_coordination")

# Create output folder for figures
figures_path <- paste0(base_dir, "figures/percentage_of_articles/")
dir.create(figures_path, recursive = TRUE, showWarnings = FALSE)

list_rawdata_paths <- list(
  clinical_management = rawdata_clinical_management_path,
  health_care_coordination = rawdata_health_care_coordination_path
)

# 3. Read files & plot
all_data <- list()

for (category in names(list_rawdata_paths)) {
  
  my_rawdata_path <- list_rawdata_paths[[category]]
  print(paste("Reading from:", my_rawdata_path))
  
  files_pathern <- list.files(path = my_rawdata_path, pattern = "^percentage_of_articles_by_.*\\.xlsx$", full.names = TRUE)
  
  data_list <- lapply(files_pathern, read_excel)
  names(data_list) <- tools::file_path_sans_ext(basename(files_pathern))
  all_data[[category]] <- data_list
  
  
  
  # 4. Generate and save plots
  for (file_name in names(data_list)) {
    
    df <- data_list[[file_name]]
    
    # Basic check to skip empty or non-standard files
    if (!("percentage_of_articles" %in% colnames(df)) || nrow(df) == 0) next
    
    # Arrange for plotting
    df <- df %>%
      arrange(percentage_of_articles) %>%
      mutate(label = factor(df[[1]], levels = df[[1]]))  # Use the first column dynamically
    
    y_labs <- gsub("_", " ", file_name)
    y_labs <- gsub (" hcc a",  "(%)\nhealth care coordination", y_labs)
    y_labs <- gsub (" hcc c",  "(%)\nhealth care coordination", y_labs)
    y_labs <- gsub (" cm",  "(%)\nclinical management", y_labs)
    y_labs <- gsub ("percentage", "Percentage", y_labs)
    
    # Sort data descending
    df <- df[order(-df$percentage_of_articles), ]
    df$label <- factor(df[[1]], levels = df[[1]])  # Maintain top-to-bottom order
    
    # Plot
    p <- ggplot(df, aes(x = label, y = percentage_of_articles)) +
      geom_bar(stat = "identity", fill = "grey") +
      geom_text(
        aes(label = paste0(round(percentage_of_articles, 1), "%")),
        position = position_stack(vjust = 0.5),
        size = 3,
        color = "black"
      ) +
      coord_flip() +
      labs(
        x = "",
        y = y_labs
      ) +
      theme_minimal() +
      theme(
        axis.text.y = element_text(size = 10, color = "black"),
        axis.text.x = element_text(size = 10, color = "black"),
        plot.title = element_text(face = "bold", size = 14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.ticks = element_line()
      )
    
    
   
    
    
    
      # Save plot
      output_file <- paste0(figures_path, file_name, "_barplot.png")
      
      # # Count how many bars you're plotting (usually = number of rows)
      # n_bars <- nrow(df)
      # 
      # # Set a height per bar (tweak as needed, 0.5 to 0.6 works well)
      # bar_height <- 0.4
      # 
      # # Set minimum and maximum height limits (optional)
      # plot_height <- max(4, min(n_bars * bar_height, 12))
      # 
      # # Save plot with dynamically set height
      # ggsave(output_file, plot = p, width = 10, height = plot_height)
      
      ggsave(output_file, plot = p, width = 10, height = 6)
      print(paste("Saved:", output_file))
    }


    
    
  new_files_pathern <- list.files(path = my_rawdata_path, pattern = "^percentage_of_articles_by_geographic_distribution_.*\\.xlsx$", full.names = TRUE)
  
  newdata_list <- lapply(new_files_pathern, read_excel)
  names(newdata_list) <- tools::file_path_sans_ext(basename(new_files_pathern))
  all_data[[category]] <- newdata_list
  
  # 4. Generate and save plots
  for (new_file_name in names(newdata_list)) {
    
    df <- newdata_list[[new_file_name]]
    
    # Basic check to skip empty or non-standard files
    if (!("percentage_of_articles" %in% colnames(df)) || nrow(df) == 0) next
  
      # Fix country names for shapefile compatibility
      df$country_of_corresponding_author <- recode(df$country_of_corresponding_author,
                                                   "USA" = "United States of America",
                                                   "UK" = "United Kingdom",
                                                   "Russia" = "Russian Federation",
                                                   "Taiwan" = "Taiwan"
      )
      
      # Merge with world map
      map_data <- left_join(world, df, by = c("name" = "country_of_corresponding_author"))
      
      # Reproject map for better label placement (Robinson projection)
      map_data_projected <- st_transform(map_data, crs = "+proj=robin")
      
      # --- Create label text ---
      map_data_projected$label_text <- ifelse(
        !is.na(map_data_projected$percentage_of_articles),
        paste0(map_data_projected$name, " (", round(map_data_projected$percentage_of_articles, 0), "%)"),
        NA
      )
      
      # --- Compute centroids for label positions ---
      centroids <- st_point_on_surface(map_data_projected)
      
      
      # --- Extract coordinates for plotting ---
      centroids_coords <- st_coordinates(centroids)
      centroids_df <- cbind(map_data_projected, centroids_coords)
      
      
      
      legend_string <- gsub("_", " ", new_file_name)
      legend_string <- gsub (" hcc a",  "(%)", legend_string)
      legend_string <- gsub (" hcc c",  "(%)", legend_string)
      legend_string <- gsub (" cm",  "(%)", legend_string)
      legend_string <- gsub ("percentage", "Percentage", legend_string)
      
      
      title_string <- gsub(".*hcc_a", "Health care coordination", new_file_name)
      title_string <- gsub(".*hcc_c", "Health care coordination", title_string)
      title_string <- gsub(".*cm",    "Clinical management", title_string)
      
      
      # --- Plot with repelled text ---
      p <- ggplot(map_data_projected) +
        geom_sf(aes(fill = percentage_of_articles), color = "white") +
        geom_text_repel(
          data = centroids_df,
          aes(X, Y, label = label_text),
          size = 3,
          color = "black",
          min.segment.length = 0,  # ensures line always shown
          segment.color = "black",
          segment.size = 0.2,
          box.padding = 0.3,
          point.padding = 0.2,
          max.overlaps = Inf
        ) +
        scale_fill_gradient(name = legend_string, low = "#ffcccc", high = "#990000", na.value = "grey") +
        labs(title = title_string) +
        theme_minimal() +
        theme(
          plot.title = element_text(size = 8, face = "bold", color = "black"),
          legend.title = element_text(size = 10, color = "black"),
          legend.text = element_text(size = 9, color = "black"),
          legend.position = "bottom",
          legend.box = "horizontal"
          ) +
        guides(fill = guide_colorbar(title.position = "top", title.hjust = 0.5))
      
      
      
      output_map_file <- paste0(figures_path, new_file_name, "_map.png")
      
      # Save the plot
      ggsave(filename = output_map_file, plot = p, width = 10, height = 6, dpi = 300)
      print(paste("Map saved to:", output_map_file))
      
  }
  
  new1_files_pathern <- list.files(path = my_rawdata_path, pattern = "^mentioned_not_mentioned_category_percentage_of_articles_.*\\.xlsx$", full.names = TRUE)
  
  # 2. Proceed only if matching files exist
  if (length(new1_files_pathern) > 0) {
  
  
  new1data_list <- lapply(new1_files_pathern, read_excel)
  names(new1data_list) <- tools::file_path_sans_ext(basename(new1_files_pathern))
  all_data[[category]] <- new1data_list
  
  # 4. Generate and save plots
  for (new1_file_name in names(new1data_list)) {
    
    
    y_labs <- new1_file_name
    y_labs <- gsub("mentioned_not_mentioned_category_percentage_of_articles", "Percentage of articles", y_labs)
    y_labs <- gsub ("_hcc_a",  " (%)\nhealth care coordination", y_labs)
    y_labs <- gsub ("_cm",  " (%)\nclinical management", y_labs)
    
    
    df <- new1data_list[[new1_file_name]]
    
    # Basic check to skip empty or non-standard files
    if (!("percentage_of_articles" %in% colnames(df)) || nrow(df) == 0) next
    
    df <- as.data.frame(df)
    
    # Horizontal stacked bar chart with no grid lines and ticks enabled
    stacked_barchart <- ggplot(df, aes(x = topic, y = percentage_of_articles, fill = condition)) +
      geom_bar(stat = "identity", position = "stack") +
      geom_text(aes(label = paste0(round(percentage_of_articles, 1), "%")),  
                position = position_stack(vjust = 0.5), 
                size = 3, color = "black") +
      scale_fill_manual(values = c("Mentioned" = "lightcoral", "Not mentioned" = "grey")) + 
      coord_flip() +
      theme_minimal() +
      labs(x = "Topic", y = y_labs, fill = "Condition") +
      theme(
        axis.text.y = element_text(size = 10, color = "black"),
        axis.text.x = element_text(size = 10, color = "black"),
        axis.ticks = element_line(color = "black"),   # ensures ticks are visible
        panel.grid.major = element_blank(),           # removes major grid lines
        panel.grid.minor = element_blank()            # removes minor grid lines
      )
    
    #print(stacked_barchart)
    
    # Save plot
    output_file <- paste0(figures_path, new1_file_name, "_stacked_barchart.png")
    
    # # Count how many bars you're plotting (usually = number of rows)
    # n_bars <- nrow(df)/2
    # 
    # # Set a height per bar (tweak as needed, 0.5 to 0.6 works well)
    # bar_height <- 0.4
    # 
    # # Set minimum and maximum height limits (optional)
    # plot_height <- max(4, min(n_bars * bar_height, 12))
    
    # Save plot with dynamically set height
    #ggsave(output_file, plot = stacked_barchart, width = 10, height = plot_height)
    ggsave(output_file, plot = stacked_barchart, width = 10, height = 4)
    
   }
    
  
  new2_files_pathern <- list.files(path = my_rawdata_path, pattern = "^venndiagram_population_studied_category_.*\\.xlsx$", full.names = TRUE)

    # 2. Proceed only if matching files exist
    if (length(new2_files_pathern) > 0) {


      new2data_list <- lapply(new2_files_pathern, read_excel)
      names(new2data_list) <- tools::file_path_sans_ext(basename(new2_files_pathern))
      all_data[[category]] <- new2data_list

      # 4. Generate and save plots
      for (new2_file_name in names(new2data_list)) {
        
        plot_title <- new2_file_name
        plot_title <- gsub("_hcc_a", "\nhealth care cooredination", plot_title)
        plot_title <- gsub("_cm", "\nclinical management", plot_title)
        plot_title <- gsub("venndiagram_population_studied_category","Number of articles by study population category", plot_title)
        

        df <- new2data_list[[new2_file_name]]
        
        # Rename HCPs column
        colnames(df) <- gsub("HCPs", "Health care professionals", colnames(df))

        # Basic check to skip empty or non-standard files
        if (!("percentage_of_articles" %in% colnames(df)) || nrow(df) == 0) next

        df <- as.data.frame(df)

        ##################Teste

        # ---- Build expanded dataset ----
        df_items <- df %>%
          mutate(number_of_articles = ifelse(is.na(number_of_articles), 0L, as.integer(number_of_articles))) %>%
          tidyr::uncount(number_of_articles)

        # Safety checks
        stopifnot(nrow(df_items) > 0)
        stopifnot(all(df_items$Patients   %in% c(0,1)))
        stopifnot(all(df_items$Caregivers %in% c(0,1)))
        stopifnot(all(df_items$"Health care professionals" %in% c(0,1)))
        stopifnot(all(df_items$Others     %in% c(0,1)))

        # Give each (expanded) article a unique ID
        df_items <- df_items %>% mutate(.id = row_number())

        # ---- Build sets ----
        sets <- list(
          Patients   = df_items$.id[df_items$Patients   == 1],
          Caregivers = df_items$.id[df_items$Caregivers == 1],
          "Health care professionals" = df_items$.id[df_items$"Health care professionals" == 1],
          Others     = df_items$.id[df_items$Others     == 1]
        )

        
        # ---- Exclusive intersection counts ----
        set_names <- names(sets)
        all_combos <- unlist(lapply(1:length(set_names), function(k) {
          combn(set_names, k, simplify = FALSE)
        }), recursive = FALSE)
        
        combo_counts <- purrr::map_dfr(all_combos, function(combo) {
          # intersection for this combo
          ids <- Reduce(intersect, sets[combo])
          
          # subtract any intersections with larger combos that include this one
          larger_combos <- all_combos[sapply(all_combos, function(x) length(x) > length(combo) && all(combo %in% x))]
          if (length(larger_combos) > 0) {
            for (lc in larger_combos) {
              ids <- setdiff(ids, Reduce(intersect, sets[lc]))
            }
          }
          
          tibble(region = paste(combo, collapse = "&"), count = length(ids))
        })
        
        
        combo_matrix <- combo_counts
        for (nm in set_names) {
          combo_matrix[[nm]] <- as.integer(grepl(nm, combo_matrix$region, fixed = TRUE))
        }
        combo_matrix$percentage <- round(100 * combo_matrix$count / nrow(df_items), 1)
        

        
        ##################################### Count VennDiagram ####################################
        
        df_items <- combo_matrix %>%
          mutate(count = ifelse(is.na(count), 0L, as.integer(count))) %>%
          tidyr::uncount(count)
        
        # Safety checks
        stopifnot(nrow(df_items) > 0)
        stopifnot(all(df_items$Patients   %in% c(0,1)))
        stopifnot(all(df_items$Caregivers %in% c(0,1)))
        stopifnot(all(df_items$"Health care professionals" %in% c(0,1)))
        stopifnot(all(df_items$Others     %in% c(0,1)))

        # Give each (expanded) article a unique ID
        df_items <- df_items %>% mutate(.id = row_number())

        # Map of column names to readable labels
        group_labels <- c(
          Patients   = "Patients",
          Caregivers = "Caregivers",
          "Health care professionals" = "Health care professionals",
          Others     = "Others"
        )
        
        # Dynamically build 'sets' by including only groups with at least one '1'
        sets <- purrr::imap(group_labels, function(label, colname) {
          ids <- df_items$.id[df_items[[colname]] == 1]
          if (length(ids) > 0) return(ids) else NULL
        }) %>% purrr::compact()
        
        ## 3) Plot with ggVennDiagram (non-proportional, but shows all regions)
        p <- ggVennDiagram(
          sets,
          label = "count",             # show region counts
          label_alpha = 0              # solid label background
        ) +
          scale_fill_gradient(low = "white", high = "red") +
          theme(legend.position = "none") +
          labs(title = plot_title) +
          theme(plot.title = element_text(hjust = 0.5))

        print(p)

        ## 4) Save to file
        # Make sure the folder exists:
        dir.create(figures_path, recursive = TRUE, showWarnings = FALSE)
        output_file <- file.path(figures_path, paste0(new2_file_name, "_count.png"))
        ggsave(output_file, plot = p, width = 8, height = 8, dpi = 300)
        
        dev.off()

        
        ##################################### Percentage VennDiagram ####################################
        
        plot_title_percentage <- new2_file_name
        plot_title_percentage <- gsub("_hcc_a", "\nhealth care cooredination", plot_title_percentage)
        plot_title_percentage <- gsub("_cm", "\nclinical management", plot_title_percentage)
        plot_title_percentage <- gsub("venndiagram_population_studied_category","Percentage of articles by study population category", plot_title_percentage)
        
        ## 1) Expand by weight so each article is one row
        df_items <- combo_matrix %>%
          mutate(percentage = ifelse(is.na(percentage), 0L, as.integer(percentage))) %>%
          tidyr::uncount(percentage)
        
        # Safety checks
        stopifnot(nrow(df_items) > 0)
        stopifnot(all(df_items$Patients   %in% c(0,1)))
        stopifnot(all(df_items$Caregivers %in% c(0,1)))
        stopifnot(all(df_items$"Health care professionals" %in% c(0,1)))
        stopifnot(all(df_items$Others     %in% c(0,1)))
        
        # Give each (expanded) article a unique ID
        df_items <- df_items %>% mutate(.id = row_number())
        
        # Map of column names to readable labels
        group_labels <- c(
          Patients   = "Patients",
          Caregivers = "Caregivers",
          "Health care professionals" = "Health care professionals",
          Others     = "Others"
        )
        
        # Dynamically build 'sets' by including only groups with at least one '1'
        sets <- purrr::imap(group_labels, function(label, colname) {
          ids <- df_items$.id[df_items[[colname]] == 1]
          if (length(ids) > 0) return(ids) else NULL
        }) %>% purrr::compact()
        
        
        ## 3) Plot with ggVennDiagram (non-proportional, but shows all regions)
        p <- ggVennDiagram(
          sets,
          label = "count",             # show region counts
          label_alpha = 0              # solid label background
        ) +
          scale_fill_gradient(low = "white", high = "red") +
          theme(legend.position = "none") +
          labs(title = plot_title_percentage) +
          theme(plot.title = element_text(hjust = 0.5))
        
        print(p)
        
        ## 4) Save to file
        # Make sure the folder exists:
        dir.create(figures_path, recursive = TRUE, showWarnings = FALSE)
        output_file <- file.path(figures_path, paste0(new2_file_name, "_percentage.png"))
        ggsave(output_file, plot = p, width = 8, height = 8, dpi = 300)
        
        dev.off()
        
      }
 ######################################################################################################################     
      
      new3_files_pathern <- list.files(path = my_rawdata_path, pattern = "^matrix_tools_used_hcc_c.xlsx$", full.names = TRUE)
      
      
      # 2. Proceed only if matching files exist
      if (length(new3_files_pathern) > 0) {
        
        
        new3data_list <- lapply(new3_files_pathern, read_excel)
        names(new3data_list) <- tools::file_path_sans_ext(basename(new3_files_pathern))
        all_data[[category]] <- new3data_list
        
        # 4. Generate and save plots
        for (new3_file_name in names(new3data_list)) {
          
          df <- new3data_list[[new3_file_name]]
          

          
          # --- start from your tibble `df` ---
          
          # 1) Clean names (spaces/punctuation -> snake_case)
          df_clean <- df %>% janitor::clean_names()
          
          # After cleaning you should have columns like:
          # study_id, title, questionnaires_pro_instruments, e_survey_platforms, interviews_focus_groups,
          # digital_databases_clinical_data_systems, administrative_registry_tools,
          # clinical_diagnostic_tools, bibliometric_citation_analysis_tools, transcription_tools
          
          # 2) Choose the set/category columns (exclude id/title)
          cat_cols <- setdiff(names(df_clean), c("study_id","title"))
          
          # 3) Ensure strict 0/1 (in case anything isn't numeric)
          to_binary <- function(x) {
            if (is.numeric(x)) return(as.integer(x > 0))
            if (is.logical(x)) return(as.integer(x))
            x_chr <- trimws(as.character(x))
            as.integer(!(is.na(x_chr) | x_chr == "" | x_chr == "0"))
          }
          df_bin <- df_clean %>% mutate(across(all_of(cat_cols), to_binary))
          
          # 4) (Optional) Rename sets to short labels for prettier plot
          short_names <- c(
            questionnaires_pro_instruments = "Questionnaires/ PRO instruments",
            e_survey_platforms = "e-survey platforms",
            interviews = "Interviews",
            focus_goups = "Focus groups",
            chart_review = "Chart review",
            registry = "Registry", 
            claims = "Claims",
            clinical_diagnostic_tools = "Clinical/ Diagnostic tools",
            bibliometric_citation_analysis_tools = "Bibliometric tools",
            transcription_tools	= "Transcription tools",
            care_pathway_mapping_tools = "Care pathway mapping tools"
          )
          # keep only those that exist in your df
          short_names <- short_names[names(short_names) %in% cat_cols]
          
          # create a vector of pretty names per column
          pretty_cols <- unname(ifelse(cat_cols %in% names(short_names),
                                       short_names[cat_cols], cat_cols))
          
          # 5) Build "A&B&..." combination string per row, then count
          combo <- apply(df_bin[cat_cols], 1, function(x) {
            used <- pretty_cols[which(x == 1)]
            paste(used, collapse = "&")
          })
          tab <- as.data.frame(table(combo), stringsAsFactors = FALSE)
          tab <- tab[tab$combo != "", ]  # drop rows with zero tools
          
          # 6) Create the named vector for fromExpression()
          input <- setNames(as.integer(tab$Freq), tab$combo)
          
          output_new3_file_name <-gsub("matrix", "upset_plot", new3_file_name)
          output_file <- file.path(figures_path, paste0(output_new3_file_name, ".png"))
          
          
          # Save UpSet plot in PNG format
          png(output_file, width = 1400, height = 900, res = 150)
          
          # 7) Plot
          print(
            upset(
              fromExpression(input),
              nintersects   = 40,
              nsets         = length(cat_cols),
              order.by      = "freq",
              decreasing    = TRUE,
              mb.ratio      = c(0.6, 0.4),
              number.angles = 0,
              text.scale    = 1.1,
              point.size    = 2.8,
              line.size     = 1,
              mainbar.y.label = "Number of articles by tools category combinations",    # top barplot label
              sets.x.label    = "Number of articles by tool category\nhealth care coordination",  # set size axis label
              sets.bar.color  = "grey"   # <-- left barplot color
              
            )
          )
          
          dev.off()
          
          }
        }
 
      # -------------------------
      # NEW4: Study type stacked bars (desc order, largest on top, legend Quant→Mixed→Qual)
      # -------------------------
      new4_files_pathern <- list.files(
        path = my_rawdata_path,
        pattern = "^category_subcategory_percentage_of_articles_by_study_type_.*\\.xlsx$",
        full.names = TRUE
      )

      if (length(new4_files_pathern) > 0) {

        new4data_list <- lapply(new4_files_pathern, read_excel)
        names(new4data_list) <- tools::file_path_sans_ext(basename(new4_files_pathern))
        all_data[[category]] <- new4data_list

        for (new4_file_name in names(new4data_list)) {

          y_labs <- new4_file_name
          y_labs <- gsub("category_subcategory_percentage_of_articles_by_study_type", "Percentage of articles by study type", y_labs)
          y_labs <- gsub ("_hcc_a",  " (%)\nhealth care coordination", y_labs)
          y_labs <- gsub ("_cm",  " (%)\nclinical management", y_labs)



          df <- new4data_list[[new4_file_name]] |> as.data.frame()

          # Skip if column missing or empty
          req <- c("percentage_of_articles","Subcategories","Categories","color")
          if (!all(req %in% names(df)) || nrow(df) == 0) next

          # Clean strings
          df <- df |>
            dplyr::mutate(
              Categories    = stringr::str_squish(as.character(Categories)),
              Subcategories = stringr::str_squish(as.character(Subcategories)),
              color         = gsub('"', "", stringr::str_squish(as.character(color)))
            )

          # Order the 3 main bars
          df$Categories <- factor(df$Categories, levels = c("Quantitative","Mixed","Qualitative"))

          # ---- STACK order: subcategories by descending value (largest first) ----
          levels_by_value <- df |>
            dplyr::arrange(dplyr::desc(percentage_of_articles)) |>
            dplyr::pull(Subcategories) |>
            unique()
          df$Subcategories <- factor(df$Subcategories, levels = levels_by_value)

          # Named color vector from file (aligned to factor levels)
          pal_df <- df |>
            dplyr::distinct(Subcategories, color) |>
            dplyr::arrange(factor(Subcategories, levels = levels_by_value))
          fill_vals <- setNames(pal_df$color, pal_df$Subcategories)

          # Text color: white on dark fills, black otherwise
          label_col <- function(hex) {
            h <- gsub("#","", hex)
            if (nchar(h) == 6) {
              r <- strtoi(substr(h,1,2),16L)/255
              g <- strtoi(substr(h,3,4),16L)/255
              b <- strtoi(substr(h,5,6),16L)/255
              lum <- 0.2126*r + 0.7152*g + 0.0722*b
              if (lum < 0.5) "white" else "black"
            } else {
              if (tolower(hex) %in% c("black","grey","gray","grey50","gray60")) "white" else "black"
            }
          }
          text_cols <- setNames(vapply(fill_vals, label_col, character(1)), names(fill_vals))

          # ---- LEGEND order: Quantitative first, then Mixed, then Qualitative; each by descending value ----
          order_within <- function(cat) {
            df |>
              dplyr::filter(Categories == cat) |>
              dplyr::arrange(dplyr::desc(percentage_of_articles)) |>
              dplyr::pull(Subcategories) |>
              unique() |>
              as.character()
          }
          legend_breaks <- c(
            order_within("Quantitative"),
            order_within("Mixed"),
            order_within("Qualitative")
          )
          legend_breaks <- legend_breaks[!is.na(legend_breaks) & legend_breaks != ""]

          # ---- Plot: reverse stack so first level (largest) appears on TOP ----
          stacked_barchart <-
            ggplot(df, aes(x = Categories, y = percentage_of_articles, fill = Subcategories)) +
            geom_bar(stat = "identity", position = position_stack(reverse = TRUE)) +
            geom_text(
              aes(label = paste0(round(percentage_of_articles, 1), "%"),
                  color = Subcategories),
              position = position_stack(vjust = 0.5, reverse = TRUE),
              size = 3
            ) +
            scale_fill_manual(
              values = fill_vals,
              breaks = legend_breaks,                        # legend grouped: Quant → Mixed → Qual
              guide  = guide_legend(title = "Subcategories")
            ) +
            scale_color_manual(values = text_cols, guide = "none") +
            coord_flip() +
            theme_minimal() +
            labs(x = "Categories", y = y_labs) +
            theme(
              axis.text.y = element_text(size = 10, color = "black"),
              axis.text.x = element_text(size = 10, color = "black"),
              axis.ticks   = element_line(color = "black"),
              panel.grid.major = element_blank(),
              panel.grid.minor = element_blank()
            )

          # Save
          output_file <- file.path(figures_path, paste0(new4_file_name, "_stacked_barchart.png"))
          ggsave(output_file, plot = stacked_barchart, width = 15, height = 4, dpi = 300)
        }
      }
    }
  } 
}



stack_subject_table <- function(){
  stacked_folder <- file.path("data", "out", "stacked_tables")
  subject_folder <- file.path("data", "out", "subject")

  file_list <- list.files(
    path = subject_folder,
    pattern = "\\.csv$",
    full.names = TRUE
  )
  
  df <- map_dfr(file_list, \(f) {
    temp <- read_csv(f, show_col_types = F, name_repair = "minimal") |>
      mutate(
        subject_id = as.character(subject_id)
      )
    
    if (!"dbgap_subject_id" %in% names(temp)){
      temp <- temp %>% mutate(dbgap_subject_id = "")
    }
    else {
      temp <- temp %>% mutate(dbgap_subject_id = as.character(dbgap_subject_id))
    }
    temp
  }
  )
  
  df %>%
    write.csv(
      file.path(
        stacked_folder,
        "subject.csv"
        ),
      row.names=F
      )
  
  return(df)
}

download_subject_table <- function(df.invt){
  
  subject_folder <- file.path("data", "out", "subject")
  
  if (!dir.exists(subject_folder)) {
    dir.create(subject_folder, recursive = TRUE)
  }
  
  list_subjects <-  df.invt %>%
    select(workspace_namespace, workspace_name) %>%
    unique()
  
  for (i in 1:nrow(list_subjects)) {
    
    ws_n <- list_subjects$workspace_name[i]
    ws_ns <- list_subjects$workspace_namespace[i]
    
    # Only copy over table if DBGAP is in the workspace name
    if (grepl("DBGAP", ws_n)){
      temp <- avtable("subject", namespace=ws_ns, name=ws_n) %>% 
        mutate(
          workspace_namespace = ws_ns,
          workspace_name = ws_n
        )
      
      
      write.csv(
        temp,
        file.path(
          subject_folder,
          paste0(
            ws_ns,
            "_",
            ws_n,
            ".csv"
          )
        ),
        row.names=F
      )
    }
  }
}

download_domain <- function(domain_str){

  df.domain.invnt <- avtable("phenotype_inventory") %>% 
    filter(grepl(domain_str, domain))
  
  list.files <- Map(
    list,
    df.domain.invnt$phenotype_inventory_id,
    df.domain.invnt$file_path
  )
  
  download_folder <- file.path(
    "data",
    "in",
    domain_str
  )
  
  stacked_folder <- file.path(
    "data",
    "out",
    "stacked_tables"
  )
  
  if (!dir.exists(download_folder)) {
    dir.create(download_folder, recursive = TRUE)
  }
  
  if (!dir.exists(stacked_folder)) {
    dir.create(stacked_folder, recursive = TRUE)
  }
  
  for (file.domain in list.files){
    print(file.domain[1])
    
    if (
      (
        (
          # note: there are two files for diabates and ARIC HMB-IRB
          # So we will hardcode skipping over the file that is the older version of the file
          file.domain[[1]] != "PRIMED_ARIC_DBGAP_PHS000280_V8_P2_HMB-IRB_622995f7ae494060" &
          domain_str == "diabetes_diabetes") | 
        (
          domain_str != "diabetes_diabetes"
          )
        ) &
      # Only copy over files with DBGAP in the name
      grepl("DBGAP", file.domain[[1]])
      ){
      AnVILGCP::avcopy(
        file.domain[[2]],
        file.path(download_folder, paste0(file.domain[[1]], ".tsv"))
      )
    }
    
  }
  
  files <- list.files(
    download_folder,
    pattern = "\\.tsv$",
    full.names = TRUE
  )
  
  df.total <- files %>%
    set_names(basename(files)) %>%
    purrr::map_dfr(
      ~ read_tsv(
        .x,
        col_types = cols(
          subject_id = col_character(),
          visit = col_character(),
          .default = col_guess()
        )
      ),
      .id = "study_id"
    )
  
  df.total %>% 
    write.csv(
      file.path(
        stacked_folder,
        paste0(domain_str, ".csv")
      ),
      row.names=F
    )
  
  return(df.total)
  
}

display_float_plots <- function(vars.float, df){
  if(length(vars.float) != 0){
    for (col in vars.float){
      p <- df %>% 
        filter(!is.na(.data[[col]])) %>%
        ggplot(aes(y=.data[[col]], x=study_id, group=study_id, fill=study_nickname)) +
        geom_violin() +
        labs(title=col) +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none"
        )
      
      print(p)
    }
  } else {
    print("There are no float variables for this domain.")
  }
}

display_enumeration_plots <- function(vars.enumeration, df){
  if (length(vars.enumeration) != 0){
    for (col in vars.enumeration){

      df.temp <- df %>% 
        filter(!is.na(.data[[col]]))

      p <- df.temp %>% 
        mutate(
          "{col}" := factor(.data[[col]])
        ) %>%
        ggplot(aes(x = study_id, fill = .data[[col]])) +
        geom_bar(position = "fill") +
        scale_y_continuous(labels = scales::percent) +
        labs(
          x = "Data Source",
          y = "Proportion",
          fill = col,
          title=col
        ) +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "top",
          legend.justification = "center"
        )
      
      tab <- df.temp %>% 
        select(study_id, all_of(col)) %>%
        group_by(study_id, across(all_of(col))) %>% 
        count() %>% 
        pivot_wider(
          id_cols=study_id,
          names_from=all_of(col),
          values_from=n
          )
      
      tab.summary <- tab %>%
        bind_rows(
          tab %>%
            ungroup() %>%
            summarize(
              study_id = "Total",
              across(where(is.numeric), \(x) sum(x, na.rm = TRUE))
            )
        )
      
      tab <-  tab.summary %>%
        knitr::kable(
          caption=paste0("Counts of values for ", col),
          format.args = list(big.mark = ",", scientific = FALSE)
        )
      
      return(list("tab"=tab, "p"=p, "display_string"=F))
    }
  } else{
    return(list("tab"="There are no enumeration variables for this domain.", "p"="", "display_string"=T))
  }
  
}

display_missingness <- function(vars.enumeration, vars.float, df){
  if (length(c(vars.enumeration, vars.float)) != 0){
    
    df.temp <- df %>% 
      pivot_longer(
        cols = all_of(c(vars.total)),
        names_to = "column",
        values_to = "value",
        values_transform=as.character
      ) %>%
      mutate(
        value_missing = is.na(value)
      )
    
    p <- df.temp %>% 
      ggplot(aes(x = study_id, fill = value_missing)) +
      geom_bar(position = "fill") +
      scale_y_continuous(labels = scales::percent) +
      labs(
        x = "Data Source",
        y = "Proportion",
        fill = "Missing=true",
        title="Missingness by column"
      ) +
      facet_wrap(~column) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1)
      )
    print(p)
    } else{
    print("There are no enumeration or float variables for this domain.")
  }
}



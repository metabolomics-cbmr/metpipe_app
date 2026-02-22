### Usage
#Output includes a list and a excel file named "sample_list.xlsx"
# 
# example <- generate_sample_list( "test/POLAR_Aalborg_sample_list_240515.xlsx",
#                                   sample.initial = c("sol", "BL", "NIST", "CP", "PO"),
#                                   sample.cycle = c("sol", "BL", "CP", "PO"),
#                                   sample.final = c("sol", "BL", "NIST", "CP", "PO"),
#                                   cycle.size = 200,
#                                   rand.method = "block", # "none" "complete" "block"
#                                   plate.x = as.character(1:9),
#                                   plate.y = c('A', 'B', 'C', 'D', 'E', 'F'),
#                                   plate.nr = 6,
#                                   one.vial = c("sol"),
#                                   plate.separate = c("PO"),
#                                   nr.subj.per.block = 1,
#                                   sample.position.fixed = FALSE
# )
# # Test
# template = "SIM_sample_list_240515.xlsx"
# template = "test/POLAR_Aalborg_sample_list_240515.xlsx"
# sample.initial = c()
# sample.cycle = c()
# sample.final = c()
# cycle.size = 8
# rand.method = "block" # "none" "complete" "block
# plate.x = as.character(1:9)
# plate.y = c('A', 'B', 'C', 'D', 'E', 'F')
# plate.nr = 6
# one.vial = c("sol")
# plate.separate = c("PO")
# nr.subj.per.block = 3
# sample.position.fixed = FALSE
# number.side = FALSE
# number.reverse = FALSE
# within_subject_factor = "SIM_visit"
#' @title generate_sample_list
#'
#' @description Provides an overview table for the time and scope conditions of
#'     a data set
#'
#' @param dat A data set object
#' @param id Scope (e.g., country codes or individual IDs)
#' @param time Time (e.g., time periods are given by years, months, ...)
#'
#' @return A data frame object that contains a summary of a sample that
#'     can later be converted to a TeX output using \code{overview_print}
#' @examples
#' @export
#' @import tidyverse

generate_sample_rand_list <-
  function( template,
            sample.initial = c("sol", "BL", "NIST", "CP", "PO"),  # if null, ""
            sample.cycle = c("sol", "BL", "CP", "PO"),  # if null, ""
            sample.final = c("sol", "BL", "NIST", "CP", "PO"), # if null, ""
            cycle.size = 8,
            rand.method = "none",  # "none" "complete" "block"
            plate.x = as.character(1:9),
            plate.y = c('A', 'B', 'C', 'D', 'E', 'F'),
            plate.nr = 6,
            one.vial = c("sol"),  # if null, NULL
            plate.separate = NULL,  # if null, NULL or ""
            nr.subj.per.block = 0,
            adjust.thres = 0.5, # blocks contains more than such as 50 % of the groups wouldn't get more imbalanced samples
            sample.position.fixed = FALSE,
            number.reverse = FALSE,
            number.side = FALSE,
            project = "MP",
            method = "MS",
            date = NULL,
            qc_nr = NULL
){
  
  if (is.null(date)) date <- as.character(format(Sys.Date(), "%d%m%Y"))

  if (!is.data.frame(template)){

    input.list <- openxlsx::read.xlsx(template, sheet = 1)

  } else {

    input.list <- template

  }

  group.var <- names(input.list)
  if (sum(grepl("withinS_", group.var)) > 0){
    within_subject_factor <- group.var[grepl("withinS_", group.var)]
  } else {
    within_subject_factor <- NULL    
  }
  
  group.var <- group.var[!group.var %in% c("Name", "Project", "Method", "Date", "Position")]

  if ( length(group.var) == 0 ){
      input.list$Group_psudo <- NA
      group.var <- "Group_pseudo"
  }

  if (!is.null(sample.initial) & !is.list(sample.initial)){
    block.initial <- data.frame( Name = sample.initial,
                                 Project = NA,
                                 Method = NA,
                                 Date = NA)
  } else {
    block.initial <- data.frame( Name = NA,
                                 Project = NA,
                                 Method = NA,
                                 Date = NA)
  }

  if (!is.null(sample.cycle) & !is.list(sample.cycle)){
    block.cycle <- data.frame( Name = sample.cycle,
                               Project = NA,
                               Method = NA,
                               Date = NA)
  } else {
    block.cycle <- data.frame( Name = NA,
                                 Project = NA,
                                 Method = NA,
                                 Date = NA)
  }
  
  if (!is.null(sample.final) & !is.list(sample.final)){
    block.final <- data.frame( Name = sample.final,
                             Project = NA,
                             Method = NA,
                             Date = NA)
  } else {
    block.final <- data.frame( Name = NA,
                                 Project = NA,
                                 Method = NA,
                                 Date = NA)
  }

  input.list <-
    input.list %>%
    mutate(Project = project,
           Method = method,
           Date = date) %>% 
    as.data.frame()
  
  rand.list <- input.list[, !names(input.list) %in% c("Project", "Method", "Date")]
  info.list <- input.list[, c("Project", "Method", "Date")]

  if (rand.method == "none") {

    rand.result <- rand.list
    rand.subject.blocks <- data.frame()

  } else if (rand.method == "complete") {

    set.seed(1)

    rand <- block_random( S = rand.list, #[, "Name", drop = FALSE]
                          group.var = NULL)

    rand.result <- rand$result
    rand.subject.blocks <- rand$subject.blocks

  } else if (rand.method == "block") {

    set.seed(1)
    rand.result <- rand.list

    if (is.null(within_subject_factor)){
      rand <-
        block_random( S = rand.list,
                      group.var = group.var,
                      nr.subj.per.block = nr.subj.per.block,
                      adjust.thres = adjust.thres)
    } else {
      rand <-
        block_random_subject( S = rand.list,
                              group.var = group.var,
                              nr.subj.per.block = nr.subj.per.block,
                              adjust.thres = adjust.thres,
                              within_subject_factor = within_subject_factor)
    }

    rand.result <- rand$result
    rand.subject.blocks <- rand$subject.blocks

  }

  raw.list <- cbind(Name = rand.result$Name, info.list)
  cycle.n <- floor( nrow(raw.list) / cycle.size )

  new.list <- block.initial
  for (i in 1:(cycle.n + 1) ) {

    if (i <= cycle.n) {

      list.i <- raw.list[ c( (cycle.size*(i-1) + 1): (cycle.size*i) ),  ]
      new.list <- rbind(new.list, list.i, block.cycle)

    } else {

      list.i <- raw.list[ c( (cycle.size*(i-1) + 1): nrow(raw.list) ),  ]
      new.list <- rbind(new.list, list.i, block.final)

    }
  }

  if (!is.null(qc_nr)){
    
    qc_list <- strsplit(qc_nr, ";")[[1]]
    qc_names <- 
      sapply(qc_list, function(x){
        element <- strsplit(x, ",")[[1]]
        rep(trimws(element[1]), element[2])}) %>% 
      unlist()
    
    qc_types <- 
      sapply(strsplit(qc_nr, ";")[[1]], function(x)strsplit(x, ",")[[1]][1])
    
    new.list <-
      new.list %>%
        left_join(rand.result, by = "Name") %>%
        filter(Name != "") %>% 
        add_row(Name = qc_names) %>% 
        mutate(qc_type = if_else(Name %in% qc_names, Name, "Sample"))
        # group_by(Name) %>% 
        # mutate(n = n(),
        #        Name = if_else(n > 1,
        #                       paste0(Name, row_number()),
        #                       Name)) %>% 
        # ungroup()
      
    
  } else {
    new.list <-
      new.list %>%
      left_join(rand.result, by = "Name") %>%
      filter(Name != "") %>% 
      mutate(qc_type = "Sample")
  
  }

  
  sample.list <-
    new.list %>%
    fill(Project, Method, Date, .direction = "downup") %>%
    mutate(Run_N = if_else( qc_type == "Sample",
                            formatC(row_number(), width=3, flag="0"),
                            "000"
                            )) %>%
    group_by(Name) %>%
    mutate(count = as.numeric(row_number())) %>%
    ungroup() %>%
    add_plate_position( x = plate.x,
                        y = plate.y,
                        one.vial = one.vial,
                        plate.separate = plate.separate,
                        sample.position.fixed = sample.position.fixed) %>%
    rowwise() %>%
    mutate( bio_rep = case_when( Name %in% one.vial ~ 1,
                                 TRUE               ~ count ),
            tech_rep = case_when( Name %in% one.vial ~ count,
                                  TRUE                       ~ 1 ),
    Vial = paste0("P", (plate - 1) %% plate.nr + 1, "-", y, "-", x),
    Method_pos = paste0(Method, "p"),
    Method_neg = paste0(Method, "n"))

  sample.list.pos <-
    sample.list %>%
    mutate(Sample_name = paste(Project, Method_pos, Date, Run_N, Name, bio_rep, tech_rep,
                               sep = "_")) %>%
    select(Name, Sample_name, Vial)

  sample.list.neg <-
    sample.list %>%
    mutate(Sample_name = paste(Project, Method_neg, Date, Run_N, Name, bio_rep, tech_rep,
                               sep = "_")) %>%
    select(Name, Sample_name, Vial)

  plate.n <- length(unique(sample.list$plate))

  tbls <- data.frame()
  for (i in 1:plate.n) {

    if (number.side){
      plate.i.sample <-
        sample.list[sample.list$plate == i, c("Name", "x", "y")] %>%
        unique() %>%
        spread(y, Name) %>%
        arrange(as.numeric(x))

      plate.i <-
      data.frame(x = plate.x) %>%
      left_join(plate.i.sample, by = "x", suffix = c("", ""))

      plate.nr.i <- (i - 1) %% plate.nr + 1
      col_names <- data.frame(t(c( paste0("TP", i, " / P", plate.nr.i), plate.y )))
      colnames(col_names) <- c("x", plate.y)

    } else {

      plate.i.sample <-
        sample.list[sample.list$plate == i, c("Name", "x", "y")] %>%
        unique() %>%
        spread(x, Name) %>%
        rename(x = y)

      # Sort numbers
      plate.i.colnames <- colnames(plate.i.sample)[-1]
      cols.n <- sort(as.numeric(plate.i.colnames))
      ind <- match(cols.n, as.numeric(plate.i.colnames))
      plate.i.colnames <- plate.i.colnames[ind]
      plate.i.sample <-
        plate.i.sample %>%
        select(x, all_of(plate.i.colnames))


      plate.i <-
        data.frame(x = plate.y) %>%
        left_join(plate.i.sample, by = "x", suffix = c("", ""))

      plate.nr.i <- (i - 1) %% plate.nr + 1
      col_names <- data.frame(t(c( paste0("TP", i, " / P", plate.nr.i), plate.x )))
      colnames(col_names) <- c("x", plate.x)
    }

    if (number.reverse){
      plate.i <-
        plate.i %>%
          arrange(desc(row_number()))
    }

    tbls <- bind_rows(tbls, plate.i) %>%
      plyr::rbind.fill(col_names) %>%
      rbind("") %>%
      replace(is.na(.), "")

  }

  rand.check <-
    sample.list[, c("Name", "qc_type"), drop = FALSE] %>%
      left_join(rand.result, by = "Name")

  result <- list(sample.list.pos = sample.list.pos,
                 sample.list.neg = sample.list.neg,
                 rack.position = tbls,
                 rand.check = rand.check,
                 rand.subject.blocks = rand.subject.blocks
                )

  # xlsx::write.xlsx( sample.list.pos,
  #                   file = "Sample_list.xlsx",
  #                   sheetName = "Sample_list_POS")
  #
  # xlsx::write.xlsx( sample.list.neg,
  #                   file = "Sample_list.xlsx",
  #                   sheetName = "Sample_list_NEG",
  #                   append = TRUE)
  #
  # xlsx::write.xlsx( as.data.frame(tbls),
  #                   file = "Sample_list.xlsx",
  #                   sheetName = "Rack_position",
  #                   col.names = FALSE,
  #                   row.names = FALSE,
  #                   append = TRUE)

  return(result)
}

#' @title block_random
#'
#' @description Provides an overview table for the time and scope conditions of
#'     a data set
#'
#' @param dat A data set object
#' @param id Scope (e.g., country codes or individual IDs)
#' @param time Time (e.g., time periods are given by years, months, ...)
#'
#' @return A data frame object that contains a summary of a sample that
#'     can later be converted to a TeX output using \code{overview_print}
#' @examples
#'
block_random <- function( S,
                          group.var = NULL,
                          nr.subj.per.block = 0,
                          adjust.thres = 0.5){

  raw <- S

  # Create blocks of subjects
  if ("Subject" %in% group.var){

    grp.var <- group.var[group.var != "Subject"]

    if (length(grp.var) > 1){
      raw <-
        raw %>%
        mutate( grp = apply(raw[, grp.var], 1, paste, collapse = "_")
        )
    } else if (length(grp.var) == 1){
      raw <-
        raw %>%
        mutate( grp = get(grp.var) )
    } else {
      raw <-
        raw %>%
        mutate( grp = "None" )      
    }

    # Split into groups
    subject.grps <-
      lapply( unique(raw[, "grp"]),
              function(x){ grp.subj <- unique(raw[raw[, "grp"] == x, "Subject"]);
                           grp.subj[sample(length(grp.subj))]}
      )

    # Create blocks of subjects
    n <- max(lengths(subject.grps))
    m <- length(subject.grps)

    if (nr.subj.per.block == 0){

      nr.subj.per.block <- m

    } else {

      rem <- nr.subj.per.block %% m == 0

      if (rem == FALSE) {

        text <- paste0("Number of the subject per unit should be the multiple of ", m)
        stop(text)

      }
    }

    subject.blocks <-
      base::Reduce(rbind, lapply(1:n,
                                 function(i){base::Reduce(rbind, lapply(1:m,
                                                                        function(j){
                                                                          if (i <= length(subject.grps[[j]]))
                                                                            subject.grps[[j]][i]
                                                                          else{
                                                                            z <- subject.grps[[j]][1]
                                                                            z[1] <- NA
                                                                            z[1]
                                                                          }
                                                                        }))}))

    suppressWarnings(length(subject.blocks) <- prod(dim(matrix( subject.blocks,
                                               ncol = nr.subj.per.block))) )

    subject.blocks <- matrix( subject.blocks,
                              ncol = nr.subj.per.block,
                              byrow = TRUE)

    # Adjust for unbalanced design

    # block.length <- apply(subject.blocks, 1, function(x){ length(x[!is.na(x)]) })
    # 
    # block.long <- subject.blocks[block.length > nr.subj.per.block*adjust.thres, ]
    # block.long.n <- nrow(block.long)
    # 
    # block.short <- subject.blocks[block.length <= nr.subj.per.block*adjust.thres, , drop = FALSE]
    # block.short.length <- block.length[block.length <= nr.subj.per.block*adjust.thres]
    # 
    # block.short <- block.short[sort(block.short.length, index.return = TRUE)$ix, , drop = FALSE]
    # 
    # block.short.grouped <-
    #   lapply(split(block.short, (seq_along(1:nrow(block.short)) - 1) %% block.long.n + 1),
    #          function(x){ data.frame(matrix(x, nrow = 1)) } )
    # 
    # block.short.combined <-
    #   data.table::rbindlist(block.short.grouped, fill = TRUE)
    # 
    # nrow.diff <- block.long.n - nrow(block.short.combined)
    # if (nrow.diff > 0){
    #   fill.lines <- data.frame(matrix(nrow = nrow.diff, ncol = ncol(block.short.combined)))
    #   block.short.combined <- rbind(block.short.combined, fill.lines)
    # }
    # 
    # subject.blocks <- cbind(block.long, block.short.combined)

  } else{

    raw$Subject <- rep("S0", nrow(raw))

    subject.blocks <- matrix(rep("S0", nrow(raw)), nrow = 1)

  }


  # Randomize within each block

  rand.result <- data.frame()
  for (i in 1: nrow(subject.blocks)){

    rand.i <- raw[raw$Subject %in% subject.blocks[i, ], ]

    grp.var <- group.var[group.var != "Subject"]

    if (length(grp.var) > 1){
      rand.i <-
        rand.i %>%
        mutate( grp = apply(rand.i[, grp.var], 1, paste, collapse = "_")
        )
    } else if (length(grp.var) == 1){
      rand.i <-
        rand.i %>%
        mutate( grp = grp.var )
    } else {
      rand.i <-
        rand.i %>%
        mutate( grp = "None" )
    }

    # Split into groups
    rand.grps <-
      lapply( unique(rand.i[, "grp"]),
              function(x){ grp.subj <- unique(rand.i[rand.i[, "grp"] == x, ]);
              grp.subj[sample(nrow(grp.subj)), ]}
      )

    # Randomization
    n <- max( sapply(rand.grps,nrow) )
    m <- length(rand.grps)

    rand.blocks <-
      base::Reduce(rbind, lapply(1:n,
                                 function(i){base::Reduce(rbind, lapply(1:m,
                                                                        function(j){
                                                                          if (i <= nrow(rand.grps[[j]]))
                                                                            rand.grps[[j]][i, ]
                                                                          else{
                                                                            z <- rand.grps[[j]][1, ]
                                                                            z[1, ] <- NA
                                                                            z[1, ]
                                                                          }
                                                                        }))[sample(m), ]}))




    rand.result <- rbind(rand.result, rand.blocks)

  }

  result <- list()
  result$result <-
    rand.result %>%
      filter(!is.na(Name))

  result$subject.blocks <- subject.blocks

  return(result)
}

#' @title block_random_subject
#'
#' @description Provides an overview table for the time and scope conditions of
#'     a data set
#'
#' @param dat A data set object
#' @param id Scope (e.g., country codes or individual IDs)
#' @param time Time (e.g., time periods are given by years, months, ...)
#'
#' @return A data frame object that contains a summary of a sample that
#'     can later be converted to a TeX output using \code{overview_print}
#' @examples
#'
block_random_subject <- function( S,
                          group.var = NULL,
                          nr.subj.per.block = 0,
                          adjust.thres = 0.5,
                          within_subject_factor = NULL){
  
  raw <- S
  
  # Create blocks of subjects
  if ("Subject" %in% group.var){
    
    grp.var <- group.var[!group.var %in% c("Subject", within_subject_factor)]
    
    if (length(grp.var) > 1){
      raw <-
        raw %>%
        mutate( grp = apply(raw[, grp.var], 1, paste, collapse = "_")
        )
    } else if (length(grp.var) == 1){
      raw <-
        raw %>%
        mutate( grp = get(grp.var) )
    } else {
      raw <-
        raw %>%
        mutate( grp = "None" )      
    }
    
    # Split into groups
    subject.grps <-
      lapply( unique(raw[, "grp"]),
              function(x){ grp.subj <- unique(raw[raw[, "grp"] == x, "Subject"]);
              grp.subj[sample(length(grp.subj))]}
      )
    
    # Create blocks of subjects
    n <- max(lengths(subject.grps))
    m <- length(subject.grps)
    
    if (nr.subj.per.block == 0){
      
      nr.subj.per.block <- m
      
    } else {
      
      rem <- nr.subj.per.block %% m == 0
      
      if (rem == FALSE) {
        
        text <- paste0("Number of the subject per unit should be the multiple of ", m)
        stop(text)
        
      }
    }
    
    subject.blocks <-
      base::Reduce(rbind, lapply(1:n,
                                 function(i){base::Reduce(rbind, lapply(1:m,
                                                                        function(j){
                                                                          if (i <= length(subject.grps[[j]]))
                                                                            subject.grps[[j]][i]
                                                                          else{
                                                                            z <- subject.grps[[j]][1]
                                                                            z[1] <- NA
                                                                            z[1]
                                                                          }
                                                                        }))}))
    
    suppressWarnings(length(subject.blocks) <- prod(dim(matrix( subject.blocks,
                                                                ncol = nr.subj.per.block))) )
    
    subject.blocks <- matrix( subject.blocks,
                              ncol = nr.subj.per.block,
                              byrow = TRUE)
    
    # Adjust for unbalanced design
    
    # block.length <- apply(subject.blocks, 1, function(x){ length(x[!is.na(x)]) })
    # 
    # block.long <- subject.blocks[block.length > nr.subj.per.block*adjust.thres, , drop = FALSE]
    # block.long.n <- nrow(block.long)
    # 
    # block.short <- subject.blocks[block.length <= nr.subj.per.block*adjust.thres, , drop = FALSE]
    # block.short.length <- block.length[block.length <= nr.subj.per.block*adjust.thres]
    # 
    # block.short <- block.short[sort(block.short.length, index.return = TRUE)$ix, , drop = FALSE]
    # 
    # block.short.grouped <-
    #   lapply(split(block.short, (seq_along(1:nrow(block.short)) - 1) %% block.long.n + 1),
    #          function(x){ data.frame(matrix(x, nrow = 1)) } )
    # 
    # block.short.combined <-
    #   data.table::rbindlist(block.short.grouped, fill = TRUE)
    # 
    # nrow.diff <- block.long.n - nrow(block.short.combined)
    # if (nrow.diff > 0){
    #   fill.lines <- data.frame(matrix(nrow = nrow.diff, ncol = ncol(block.short.combined)))
    #   block.short.combined <- rbind(block.short.combined, fill.lines)
    # }
    # 
    # subject.blocks <- cbind(block.long, block.short.combined)
    
  } else{
    
    raw$Subject <- rep("S0", nrow(raw))
    
    subject.blocks <- matrix(rep("S0", nrow(raw)), nrow = 1)
    
  }
  
  
  # Randomize within each block
  
  rand.result <- data.frame()
  for (i in 1: nrow(subject.blocks)){
    
    rand.i <- raw[raw$Subject %in% subject.blocks[i, ], ]
    
    grp.var <- group.var[group.var != "Subject"]
    
    if (length(grp.var) > 1){
      rand.i <-
        rand.i %>%
        mutate( grp = apply(rand.i[, grp.var], 1, paste, collapse = "_")
        )
    } else if (length(grp.var) == 1){
      rand.i <-
        rand.i %>%
        mutate( grp = get(grp.var) )
    } else {
      rand.i <-
        rand.i %>%
        mutate( grp = "None" )
    }
    
    # Split into groups
    rand.grps <-
      lapply( unique(rand.i[, "grp"]),
              function(x){ grp.subj <- unique(rand.i[rand.i[, "grp"] == x, ]);
              grp.subj[sample(nrow(grp.subj)), ]}
      )
    
    # Randomization
    n <- max( sapply(rand.grps,nrow) )
    m <- length(rand.grps)
    
    rand.blocks <-
      base::Reduce(rbind, lapply(1:n,
                                 function(i){base::Reduce(rbind, lapply(1:m,
                                                                        function(j){
                                                                          if (i <= nrow(rand.grps[[j]]))
                                                                            rand.grps[[j]][i, ]
                                                                          else{
                                                                            z <- rand.grps[[j]][1, ]
                                                                            z[1, ] <- NA
                                                                            z[1, ]
                                                                          }
                                                                        }))[sample(m), ]}))
    
    
    
    
    rand.result <- rbind(rand.result, rand.blocks)
    
  }
  
  result <- list()
  result$result <-
    rand.result %>%
    filter(!is.na(Name))
  
  result$subject.blocks <- subject.blocks
  
  return(result)
}


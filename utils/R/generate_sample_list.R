#' @title generate_sample_list
#'
#' @description Randomize samples (complete or block-balanced), inject QC blocks, and assign plate positions (letters on rows, numbers on columns).
#'
#' @param template Path to .xlsx template or data.frame containing Name, Project, Method, Date and optional covariates for blocking.
#' @param block.vars Character vector of column names to balance in block randomization (ignored if missing in the data).
#' @param rand.method Either "none", "complete" or "block".
#' @param subject.var Optional column name used to group samples into subject-level blocks before block randomization.
#' @param subjects.per.block Optional integer; when set, subjects are chunked into blocks of this size, samples are randomized within each block, then blocks are shuffled.
#' @param sample.initial QC/sample names to place at the beginning (once).
#' @param sample.cycle QC/sample names inserted every `cycle.size` samples.
#' @param sample.final QC/sample names appended at the end (once).
#' @param cycle.size Number of samples between cycle insertions.
#' @param plate.x Plate column identifiers (default numeric as characters).
#' @param plate.y Plate row identifiers (letters on the side only).
#' @param one.vial Character vector of sample names that should appear only once (drop any additional occurrences before placement).
#' @param plate.separate Character vector of sample names that must be placed on their own plates (after other samples are placed).
#' @param sample.name.parts Character vector specifying which elements to include (any of Project, Method, Date, Run_N, Name, BioRep, TechRep) in order provided.
#' @param sample.name.pad Logical; if TRUE, Run_N is zero-padded.
#' @param sample.name.parts Character vector specifying which elements to include (any of Project, Method, Date, Run_N, Name, BioRep, TechRep) in order provided. Default keeps all.
#' @param sample.name.pad Logical; if TRUE, Run_N is zero-padded. Default TRUE.
#' @param project.override Optional character to override Project column for all rows.
#' @param method.override Optional character to override Method column for all rows.
#' @param date.override Optional character to override Date column for all rows.
#' @param seed Optional seed for reproducibility.
#'
#' @return List with POS/NEG sample lists, rack layout table, and randomization check table.
#' @export
#' @import tidyverse

generate_sample_list <- function(
    template,
    block.vars = character(0),
    rand.method = c("none", "complete", "block"),
    subject.var = NULL,
    subjects.per.block = NULL,
    sample.initial = c("sol", "BL", "NIST", "CP", "PO"),
    sample.cycle = c("sol", "BL", "CP", "PO"),
    sample.final = c("sol", "BL", "NIST", "CP", "PO"),
    cycle.size = 8,
    plate.x = as.character(1:9),
    plate.y = c("A", "B", "C", "D", "E", "F"),
    one.vial = character(0),
    plate.separate = character(0),
    sample.name.parts = c("Project", "Method", "Date", "Run_N", "Name", "BioRep", "TechRep"),
    sample.name.pad = TRUE,
    project.override = NULL,
    method.override = NULL,
    date.override = NULL,
    seed = NULL
) {
  rand.method <- match.arg(rand.method)
  if (!is.null(seed)) set.seed(seed)
  
  input.list <- if (!is.data.frame(template)) openxlsx::read.xlsx(template, sheet = 1) else template
  
  # Name is always required in the template
  if (!"Name" %in% names(input.list)) {
    stop("Missing required column in template: Name")
  }
  
  # Allow Project/Method/Date to be supplied via overrides when absent in template
  if (!"Project" %in% names(input.list)) input.list$Project <- NA_character_
  if (!"Method" %in% names(input.list))  input.list$Method  <- NA_character_
  if (!"Date" %in% names(input.list))    input.list$Date    <- NA_character_
  
  if (!is.null(project.override) && nzchar(project.override)) input.list$Project <- project.override
  if (!is.null(method.override) && nzchar(method.override))   input.list$Method  <- method.override
  if (!is.null(date.override) && nzchar(date.override))       input.list$Date    <- date.override
  
  missing_cols <- c()
  if (all(is.na(input.list$Project))) missing_cols <- c(missing_cols, "Project")
  if (all(is.na(input.list$Method)))  missing_cols <- c(missing_cols, "Method")
  if (all(is.na(input.list$Date)))    missing_cols <- c(missing_cols, "Date")
  if (length(missing_cols) > 0) {
    stop(paste0("Missing required columns in template: ", paste(missing_cols, collapse = ", ")))
  }
  
  randomize_complete <- function(df) {
    df[sample(nrow(df)), , drop = FALSE]
  }
  
  randomize_block <- function(df, covars) {
    if (length(covars) == 0 || any(!covars %in% names(df))) return(randomize_complete(df))
    
    strata <- split(df, df[, covars, drop = FALSE], drop = TRUE)
    strata <- lapply(strata, function(x) x[sample(nrow(x)), , drop = FALSE])
    
    out <- vector("list", sum(vapply(strata, nrow, integer(1))))
    idx <- 1
    keep <- vapply(strata, nrow, integer(1)) > 0
    while (any(keep)) {
      for (s in names(strata)[keep]) {
        out[[idx]] <- strata[[s]][1, , drop = FALSE]
        strata[[s]] <- strata[[s]][-1, , drop = FALSE]
        idx <- idx + 1
      }
      keep <- vapply(strata, nrow, integer(1)) > 0
    }
    bind_rows(out)
  }
  
  randomize_subject_blocks <- function(df, covars, subject.var, subjects.per.block) {
    if (is.null(subject.var) || !subject.var %in% names(df) || all(is.na(df[[subject.var]]))) {
      return(randomize_block(df, covars))
    }
    
    covars_no_subject <- setdiff(covars, subject.var)
    subjects <- unique(df[[subject.var]])
    subjects <- subjects[!is.na(subjects)]
    if (length(subjects) == 0) return(randomize_block(df, covars_no_subject))
    
    subjects <- sample(subjects)
    
    if (is.null(subjects.per.block) || subjects.per.block <= 0) {
      subject_blocks <- list(subjects)
    } else {
      subject_blocks <- split(subjects, ceiling(seq_along(subjects) / subjects.per.block))
    }
    
    block_order <- sample(seq_along(subject_blocks))
    
    randomized_blocks <- lapply(block_order, function(i) {
      subj_in_block <- subject_blocks[[i]]
      block_df <- df[df[[subject.var]] %in% subj_in_block, , drop = FALSE]
      
      # Shuffle within subjects, then interleave subjects within the block to mix them
      strata <- lapply(subj_in_block, function(sid) {
        sub_df <- block_df[block_df[[subject.var]] == sid, , drop = FALSE]
        randomize_block(sub_df, covars_no_subject)
      })
      names(strata) <- subj_in_block
      
      out <- vector("list", sum(vapply(strata, nrow, integer(1))))
      idx <- 1
      keep <- vapply(strata, nrow, integer(1)) > 0
      while (any(keep)) {
        for (sid in sample(names(strata))) {
          if (nrow(strata[[sid]]) > 0) {
            out[[idx]] <- strata[[sid]][1, , drop = FALSE]
            strata[[sid]] <- strata[[sid]][-1, , drop = FALSE]
            idx <- idx + 1
          }
        }
        keep <- vapply(strata, nrow, integer(1)) > 0
      }
      bind_rows(out)
    })
    
    bind_rows(randomized_blocks)
  }
  
  randomized <- switch(
    rand.method,
    none = input.list,
    complete = randomize_complete(input.list),
    block = randomize_subject_blocks(input.list, block.vars, subject.var, subjects.per.block)
  )
  
  make_block <- function(names_vec) {
    if (is.null(names_vec) || length(names_vec) == 0) return(NULL)
    tibble(
      Name = names_vec,
      Project = randomized$Project[1],
      Method = randomized$Method[1],
      Date = randomized$Date[1]
    )
  }
  
  block_initial <- make_block(sample.initial)
  block_cycle <- make_block(sample.cycle)
  block_final <- make_block(sample.final)
  
  base_runs <- randomized
  base_runs$grp <- seq_len(nrow(base_runs))
  
  segments <- split(base_runs, ceiling(seq_along(base_runs$grp) / cycle.size))
  assembled <- list()
  for (i in seq_along(segments)) {
    assembled[[length(assembled) + 1]] <- segments[[i]]
    if (i < length(segments) && !is.null(block_cycle)) assembled[[length(assembled) + 1]] <- block_cycle
  }
  
  ordered_df <- bind_rows(block_initial, bind_rows(assembled), block_final) %>%
    filter(!is.na(Name) & Name != "") %>%
    mutate(Run_N = formatC(row_number(), width = 3, flag = "0"))
  
  positioned <- ordered_df %>%
    add_plate_position(x = plate.x, y = plate.y, one.vial = one.vial, plate.separate = plate.separate) %>%
    group_by(Name) %>%
    mutate(count = row_number(),
           bio_rep = if_else(Name %in% one.vial, 1L, count),
           tech_rep = if_else(Name %in% one.vial, count, 1L)) %>%
    ungroup() %>%
    rowwise() %>%
    mutate(
      Vial = paste0("P", plate, "-", y, "-", x),
      Vial_impact = paste0(
        plate,
        "-",
        (match(tolower(y), letters) - 1) * max(as.numeric(plate.x)) + as.numeric(x)
      ),
      Method_pos = paste0(Method, "p"),
      Method_neg = paste0(Method, "n")
    ) %>%
    ungroup()
  
  build_sample_name <- function(df, parts, method_col, pad_run) {
    valid <- c("Project", "Method", "Date", "Run_N", "Name", "BioRep", "TechRep")
    parts <- parts[parts %in% valid]
    if (length(parts) == 0) parts <- valid
    run_val <- if (pad_run) df$Run_N else as.character(as.integer(df$Run_N))
    tokens <- list(Project = df$Project,
                   Method = df[[method_col]],
                   Date = df$Date,
                   Run_N = run_val,
                   Name = df$Name,
                   BioRep = as.character(df$bio_rep),
                   TechRep = as.character(df$tech_rep))
    paste(vapply(parts, function(p) as.character(tokens[[p]]), character(1)), collapse = "_")
  }
  
  sample.list.pos <- positioned %>%
    rowwise() %>%
    mutate(Sample_name = build_sample_name(cur_data(), sample.name.parts, "Method_pos", sample.name.pad)) %>%
    ungroup() %>%
    select(Name, Sample_name, Vial, Vial_impact, Run_N) %>%
    arrange(as.integer(Run_N)) %>%
    select(-Run_N)
  
  sample.list.neg <- positioned %>%
    rowwise() %>%
    mutate(Sample_name = build_sample_name(cur_data(), sample.name.parts, "Method_neg", sample.name.pad)) %>%
    ungroup() %>%
    select(Name, Sample_name, Vial, Vial_impact, Run_N) %>%
    arrange(as.integer(Run_N)) %>%
    select(-Run_N)
  
  build_plate_table <- function(df, plate_id) {
    plate_rows <- df %>% filter(plate == plate_id) %>% select(Name, x, y) %>% distinct()
    grid <- expand_grid(y = plate.y, x = plate.x) %>% left_join(plate_rows, by = c("x", "y"))
    tidyr::pivot_wider(grid, names_from = x, values_from = Name)
  }
  
  plate_tables <- lapply(sort(unique(positioned$plate)), function(pid) build_plate_table(positioned, pid))
  rack.position <- bind_rows(plate_tables, .id = "plate")
  
  rand.check <- positioned %>% select(Name, all_of(block.vars), tidyselect::any_of(subject.var))
  
  list(
    sample.list.pos = sample.list.pos,
    sample.list.neg = sample.list.neg,
    rack.position = rack.position,
    rand.check = rand.check
  )
}

add_plate_position <- function(S,
                               x = as.character(1:9),
                               y = c("A", "B", "C", "D", "E", "F"),
                               one.vial = character(0),
                               plate.separate = character(0)) {
  
  stopifnot(is.data.frame(S))
  if (!"Name" %in% names(S)) {
    stop("add_plate_position: required column 'Name' not found in input")
  }
  
  assign_positions <- function(df, start_plate = 1) {
    if (nrow(df) == 0) return(df)
    plate.position <- length(x) * length(y)
    df$run <- seq_len(nrow(df))
    df$x <- x[((df$run - 1) %% length(x)) + 1]
    df$y <- y[(floor((df$run - 1) / length(x)) %% length(y)) + 1]
    df$plate <- start_plate + floor((df$run - 1) / plate.position)
    df$run <- NULL
    df
  }
  
  # one.vial must live on plate.separate; one.vial reuses position, others do not
  plate_separate_all <- union(plate.separate, one.vial)
  
  main_df <- S[!(S$Name %in% plate_separate_all), , drop = FALSE]
  sep_df  <- S[S$Name %in% plate_separate_all, , drop = FALSE]
  
  main_pos <- assign_positions(main_df, start_plate = 1)
  next_plate <- if (nrow(main_pos) == 0) 1 else max(main_pos$plate) + 1
  
  # For plate_separate: assign positions per row; for one.vial: assign once per Name and reuse
  if (nrow(sep_df) > 0) {
    sep_df$.row_id <- seq_len(nrow(sep_df))
    # Build assignment source: first occurrence for one.vial, all rows for others
    sep_assign_src <- rbind(
      sep_df[!(sep_df$Name %in% one.vial), , drop = FALSE],
      sep_df[sep_df$Name %in% one.vial & !duplicated(sep_df$Name), , drop = FALSE]
    )
    sep_assign <- assign_positions(sep_assign_src, start_plate = next_plate)
    
    sep_pos <- rbind(
      merge(sep_df[!(sep_df$Name %in% one.vial), , drop = FALSE],
            sep_assign[!(sep_assign$Name %in% one.vial), c(".row_id", "x", "y", "plate")],
            by = ".row_id", all.x = TRUE, sort = FALSE),
      merge(sep_df[sep_df$Name %in% one.vial, , drop = FALSE],
            sep_assign[sep_assign$Name %in% one.vial, c("Name", "x", "y", "plate")],
            by = "Name", all.x = TRUE, sort = FALSE)
    )
    sep_pos$.row_id <- NULL
  } else {
    sep_pos <- sep_df
  }
  
  out <- rbind(main_pos, sep_pos)
  out[order(out$plate, out$y, out$x), , drop = FALSE]
}

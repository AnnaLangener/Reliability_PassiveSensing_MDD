############# Helper Functions ################

# Optimizer: Nelder_Mead
# Change REML to maximum likelihood
# Scale time & uid
# Number of iterations (increase)
# Bayesian Framework (Stan): library(brms) -> do all in bayesian
create_table_imp <- function(
    scaler,
    suffix,
    results_dir = "/Users/anna/Documents/4_Reliability Project_Data/Results_R"
  ) {
    
    library(flextable)
    
    constructs <- c(
      "Sleep",
      "AffectiveDysregulation",
      "BehavioralInactivation"
    )
    
    timescales <- c(
      Day = "Daily",
      Week = "Weekly",
      Month = "Monthly"
    )
    
    methods <- c(
      "Cranford",
      "Nezlek",
      "Nezlek_Extended",
      "Omega"
    )
    
    # Extract individual values safely
    safe_extract <- function(x, idx) {
      if (is.null(x) || length(x) < idx) {
        return(NA_real_)
      }
      
      val <- tryCatch(
        suppressWarnings(as.numeric(x[[idx]])),
        error = function(e) NA_real_
      )
      
      if (length(val) != 1 || !is.finite(val)) {
        return(NA_real_)
      }
      
      round(val, 2)
    }
    
    # Load results and extract Between/Within reliability
    read_values <- function(method, timescale, construct) {
      
      filename <- switch(
        method,
        
        Cranford = paste0(
          timescale, "_", construct, "_",
          scaler, "_", suffix, ".rds"
        ),
        
        Nezlek = paste0(
          timescale, "_Nez_", construct, "_",
          scaler, "_", suffix, ".rds"
        ),
        
        Nezlek_Extended = paste0(
          timescale, "_Nez_", construct, "_",
          scaler, "_item_", suffix, ".rds"
        ),
        
        Omega = paste0(
          timescale, "_multi_", construct, "_",
          scaler, "_", suffix, ".rds"
        )
      )
      
      obj <- readRDS(file.path(results_dir, filename))
      
      if (method == "Cranford") {
        values <- obj
        idx <- c(4, 5)
        
      } else if (method == "Omega") {
        values <- tryCatch(
          obj$result$omega$omega,
          error = function(e) NULL
        )
        idx <- c(2, 1)
        
      } else {
        values <- obj
        idx <- c(1, 2)
      }
      
      # Between first, Within second
      vapply(idx, function(i) safe_extract(values, i), numeric(1))
    }
    
    # Create summary table
    reliability_summary <- data.frame(
      Construct = rep(constructs, each = 2),
      Level = rep(c("Between", "Within"), times = length(constructs))
    )
    
    for (method in methods) {
      for (time in names(timescales)) {
        
        values <- unlist(
          lapply(constructs, function(con) {
            read_values(method, timescales[[time]], con)
          }),
          use.names = FALSE
        )
        
        col_name <- paste(method, time, sep = "_")
        reliability_summary[[col_name]] <- values
      }
    }
    
    # Create flextable
    ft <- flextable(reliability_summary)
    
    # Header labels for each timescale
    header_labels <- c(
      "Construct",
      "Level",
      rep(c("Day", "Week", "Month"), times = 4)
    )
    
    names(header_labels) <- names(reliability_summary)
    
    ft <- set_header_labels(
      ft,
      values = header_labels
    )
    
    # Group methods (three timescales per method)
    ft <- add_header_row(
      ft,
      values = c(
        "", "",
        "Cranford",
        "Nezlek",
        "Nezlek Extended",
        "Omega"
      ),
      colwidths = c(1, 1, 3, 3, 3, 3)
    )
    
    # Merge construct names across Between/Within rows
    for (i in seq(1, nrow(reliability_summary), by = 2)) {
      ft <- merge_at(
        ft,
        i = i:(i + 1),
        j = 1,
        part = "body"
      )
    }
    
    # Heatmap palette
    heat_palette <- colorRampPalette(
      c("#d95f02", "moccasin", "#1b9e77")
    )(101)
    
    get_heatmap_colors <- function(x, na_col = "white") {
      
      out <- rep(na_col, length(x))
      ok <- is.finite(x)
      
      # Fixed scale: 0 = orange, 0.5 = midpoint, 1 = green
      x_scaled <- pmax(0, pmin(1, x[ok]))
      idx <- round(x_scaled * 100) + 1
      
      out[ok] <- heat_palette[idx]
      
      out
    }
    
    # Apply heatmap to all reliability columns
    for (col in 3:ncol(reliability_summary)) {
      ft <- bg(
        ft,
        j = col,
        bg = get_heatmap_colors,
        part = "body"
      )
    }
    
    # Formatting
    ft <- bold(ft, part = "header")
    ft <- align(ft, align = "center", part = "header")
    ft <- align(ft, j = 3:ncol(reliability_summary),
                align = "center", part = "body")
    ft <- valign(ft, valign = "center", part = "body")
    ft <- autofit(ft)
    
    return(ft)
  }
  


create_table <- function(
    scaler,
    suffix,
    results_dir = "/Users/anna/Documents/4_Reliability Project_Data/Results_R"
) {
  
  library(flextable)
  
  constructs <- c(
    "Sleep",
    "Activity",
    "AffectiveDysregulation",
    "BehavioralInactivation",
    "Social"
  )
  
  timescales <- c(
    Day = "Daily",
    Week = "Weekly",
    Month = "Monthly"
  )
  
  methods <- c(
    "Cranford",
    "Nezlek",
    "Nezlek_Extended",
    "Omega"
  )
  
  # Extract individual values safely
  safe_extract <- function(x, idx) {
    if (is.null(x) || length(x) < idx) {
      return(NA_real_)
    }
    
    val <- tryCatch(
      suppressWarnings(as.numeric(x[[idx]])),
      error = function(e) NA_real_
    )
    
    if (length(val) != 1 || !is.finite(val)) {
      return(NA_real_)
    }
    
    round(val, 2)
  }
  
  # Load results and extract Between/Within reliability
  read_values <- function(method, timescale, construct) {
    
    filename <- switch(
      method,
      
      Cranford = paste0(
        timescale, "_", construct, "_",
        scaler, "_", suffix, ".rds"
      ),
      
      Nezlek = paste0(
        timescale, "_Nez_", construct, "_",
        scaler, "_", suffix, ".rds"
      ),
      
      Nezlek_Extended = paste0(
        timescale, "_Nez_", construct, "_",
        scaler, "_item_", suffix, ".rds"
      ),
      
      Omega = paste0(
        timescale, "_multi_", construct, "_",
        scaler, "_", suffix, ".rds"
      )
    )
    
    obj <- readRDS(file.path(results_dir, filename))
    
    if (method == "Cranford") {
      values <- obj
      idx <- c(4, 5)
      
    } else if (method == "Omega") {
      values <- tryCatch(
        obj$result$omega$omega,
        error = function(e) NULL
      )
      idx <- c(2, 1)
      
    } else {
      values <- obj
      idx <- c(1, 2)
    }
    
    # Between first, Within second
    vapply(idx, function(i) safe_extract(values, i), numeric(1))
  }
  
  # Create summary table
  reliability_summary <- data.frame(
    Construct = rep(constructs, each = 2),
    Level = rep(c("Between", "Within"), times = length(constructs))
  )
  
  for (method in methods) {
    for (time in names(timescales)) {
      
      values <- unlist(
        lapply(constructs, function(con) {
          read_values(method, timescales[[time]], con)
        }),
        use.names = FALSE
      )
      
      col_name <- paste(method, time, sep = "_")
      reliability_summary[[col_name]] <- values
    }
  }
  
  # Create flextable
  ft <- flextable(reliability_summary)
  
  # Header labels for each timescale
  header_labels <- c(
    "Construct",
    "Level",
    rep(c("Day", "Week", "Month"), times = 4)
  )
  
  names(header_labels) <- names(reliability_summary)
  
  ft <- set_header_labels(
    ft,
    values = header_labels
  )
  
  # Group methods (three timescales per method)
  ft <- add_header_row(
    ft,
    values = c(
      "", "",
      "Cranford",
      "Nezlek",
      "Nezlek Extended",
      "Omega"
    ),
    colwidths = c(1, 1, 3, 3, 3, 3)
  )
  
  # Merge construct names across Between/Within rows
  for (i in seq(1, nrow(reliability_summary), by = 2)) {
    ft <- merge_at(
      ft,
      i = i:(i + 1),
      j = 1,
      part = "body"
    )
  }
  
  # Heatmap palette
  heat_palette <- colorRampPalette(
    c("#d95f02", "moccasin", "#1b9e77")
  )(101)
  
  get_heatmap_colors <- function(x, na_col = "white") {
    
    out <- rep(na_col, length(x))
    ok <- is.finite(x)
    
    # Fixed scale: 0 = orange, 0.5 = midpoint, 1 = green
    x_scaled <- pmax(0, pmin(1, x[ok]))
    idx <- round(x_scaled * 100) + 1
    
    out[ok] <- heat_palette[idx]
    
    out
  }
  
  # Apply heatmap to all reliability columns
  for (col in 3:ncol(reliability_summary)) {
    ft <- bg(
      ft,
      j = col,
      bg = get_heatmap_colors,
      part = "body"
    )
  }
  
  # Formatting
  ft <- bold(ft, part = "header")
  ft <- align(ft, align = "center", part = "header")
  ft <- align(ft, j = 3:ncol(reliability_summary),
              align = "center", part = "body")
  ft <- valign(ft, valign = "center", part = "body")
  ft <- autofit(ft)
  
  return(ft)
}



return_summary <- function(
    scaler,
    suffix,
    results_dir = "/Users/anna/Documents/4_Reliability Project_Data/Results_R"
) {
  
  library(flextable)
  
  constructs <- c(
    "Sleep",
    "Activity",
    "AffectiveDysregulation",
    "BehavioralInactivation",
    "Social"
  )
  
  timescales <- c(
    Day = "Daily",
    Week = "Weekly",
    Month = "Monthly"
  )
  
  methods <- c(
    "Cranford",
    "Nezlek",
    "Nezlek_Extended",
    "Omega"
  )
  
  # Extract individual values safely
  safe_extract <- function(x, idx) {
    if (is.null(x) || length(x) < idx) {
      return(NA_real_)
    }
    
    val <- tryCatch(
      suppressWarnings(as.numeric(x[[idx]])),
      error = function(e) NA_real_
    )
    
    if (length(val) != 1 || !is.finite(val)) {
      return(NA_real_)
    }
    
    round(val, 2)
  }
  
  # Load results and extract Between/Within reliability
  read_values <- function(method, timescale, construct) {
    
    filename <- switch(
      method,
      
      Cranford = paste0(
        timescale, "_", construct, "_",
        scaler, "_", suffix, ".rds"
      ),
      
      Nezlek = paste0(
        timescale, "_Nez_", construct, "_",
        scaler, "_", suffix, ".rds"
      ),
      
      Nezlek_Extended = paste0(
        timescale, "_Nez_", construct, "_",
        scaler, "_item_", suffix, ".rds"
      ),
      
      Omega = paste0(
        timescale, "_multi_", construct, "_",
        scaler, "_", suffix, ".rds"
      )
    )
    
    obj <- readRDS(file.path(results_dir, filename))
    
    if (method == "Cranford") {
      values <- obj
      idx <- c(4, 5)
      
    } else if (method == "Omega") {
      values <- tryCatch(
        obj$result$omega$omega,
        error = function(e) NULL
      )
      idx <- c(2, 1)
      
    } else {
      values <- obj
      idx <- c(1, 2)
    }
    
    # Between first, Within second
    vapply(idx, function(i) safe_extract(values, i), numeric(1))
  }
  
  # Create summary table
  reliability_summary <- data.frame(
    Construct = rep(constructs, each = 2),
    Level = rep(c("Between", "Within"), times = length(constructs))
  )
  
  for (method in methods) {
    for (time in names(timescales)) {
      
      values <- unlist(
        lapply(constructs, function(con) {
          read_values(method, timescales[[time]], con)
        }),
        use.names = FALSE
      )
      
      col_name <- paste(method, time, sep = "_")
      reliability_summary[[col_name]] <- values
    }
  }
  
  # Create flextable
  ft <- flextable(reliability_summary)
  
  # Header labels for each timescale
  header_labels <- c(
    "Construct",
    "Level",
    rep(c("Day", "Week", "Month"), times = 4)
  )
  
  names(header_labels) <- names(reliability_summary)
  
  ft <- set_header_labels(
    ft,
    values = header_labels
  )
  
  # Group methods (three timescales per method)
  ft <- add_header_row(
    ft,
    values = c(
      "", "",
      "Cranford",
      "Nezlek",
      "Nezlek Extended",
      "Omega"
    ),
    colwidths = c(1, 1, 3, 3, 3, 3)
  )
  
  # Merge construct names across Between/Within rows
  for (i in seq(1, nrow(reliability_summary), by = 2)) {
    ft <- merge_at(
      ft,
      i = i:(i + 1),
      j = 1,
      part = "body"
    )
  }
  
  # Heatmap palette
  heat_palette <- colorRampPalette(
    c("#d95f02", "moccasin", "#1b9e77")
  )(101)
  
  get_heatmap_colors <- function(x, na_col = "white") {
    
    out <- rep(na_col, length(x))
    ok <- is.finite(x)
    
    # Fixed scale: 0 = orange, 0.5 = midpoint, 1 = green
    x_scaled <- pmax(0, pmin(1, x[ok]))
    idx <- round(x_scaled * 100) + 1
    
    out[ok] <- heat_palette[idx]
    
    out
  }
  
  # Apply heatmap to all reliability columns
  for (col in 3:ncol(reliability_summary)) {
    ft <- bg(
      ft,
      j = col,
      bg = get_heatmap_colors,
      part = "body"
    )
  }
  
  # Formatting
  ft <- bold(ft, part = "header")
  ft <- align(ft, align = "center", part = "header")
  ft <- align(ft, j = 3:ncol(reliability_summary),
              align = "center", part = "body")
  ft <- valign(ft, valign = "center", part = "body")
  ft <- autofit(ft)
  
  return(reliability_summary)
}


set.seed("12361488")
run_gen_models <- function(data,
                           vars,        # named list
                           timescale,
                           time_var,
                           id_var = "uid",
                           optimizers = c("nloptwrap", "Nelder_Mead"),
                           REML_list = c(TRUE, FALSE),
                           save_dir = "/Users/anna/Documents/4_Reliability Project_Data/Results_R",
                           scale_name = "minmax",
                           suffix = "main") {
  
  # ---- Input checks ----
  if (!is.list(vars) || is.null(names(vars))) {
    stop("`vars` must be a named list.")
  }
  
  n <- length(vars)
  results <- list()
  summary <- data.frame(
    timescale = timescale,
    suffix = suffix,
    scale_name = scale_name,
    variable   = names(vars),
    optimizer  = NA,
    REML       = NA,
    converged  = NA,
    singular   = NA,
    error      = NA,
    stringsAsFactors = FALSE
  )
  
  pb <- txtProgressBar(min = 0, max = n, style = 3)
  
  # =====================================================================
  # MAIN LOOP
  # =====================================================================
  for (i in seq_len(n)) {
    
    var_name <- names(vars)[i]
    var_vec  <- vars[[i]]
    
    message("\nRunning: ", var_name, " (", timescale, ")")
    
    # ---- Column existence check ----
    missing_cols <- setdiff(var_vec, names(data))
    if (length(missing_cols) > 0) {
      summary$converged[i] <- FALSE
      summary$error[i] <- paste0("Missing columns: ", paste(missing_cols, collapse = ", "))
      setTxtProgressBar(pb, i)
      next
    }
    
    # =================================================================
    # TRY → FIT GENERALIZABILITY MODEL WITH MULTIPLE OPTIMIZERS / REML
    # =================================================================
    fit_success <- FALSE
    for (rem in REML_list) {
      for (opt in optimizers) {
        message("Trying optimizer: ", opt, " with REML = ", rem)
        
        model_result <- try(
          GeneralizabilityTheory(
            data,
            construct = var_vec,
            time_var  = time_var,
            uid_var   = id_var,
            REML_YN   = rem,
            optimizer = opt
          ),
          silent = TRUE
        )
        
        # Check if fit converged
        if (paste(model_result$converged, collapse = " | ") > 0 | is.null(model_result$converged) && !grepl('failed to converge', paste(model_result$converged, collapse = " | "))){
          message("Converged with optimizer: ", opt, " REML = ", rem)
          fit_success <- TRUE
          break
        }
      }
      if (fit_success) break
    }
    
    # =================================================================
    # RECORD RESULTS
    # =================================================================
    if (fit_success) {
      summary$optimizer[i] <- opt
      summary$REML[i]      <- rem
      summary$converged[i] <- TRUE
      summary$singular[i]  <- model_result$is_singular
      summary$error[i]     <- NA
      
      # ---- Save full result (model + reliabilities + flags) ----
      file_name <- paste0(timescale, "_", var_name, "_", scale_name, "_", suffix, ".rds")
      file_path <- file.path(save_dir, file_name)
      
      
      saveRDS(model_result$gt_rel_pa, file_path)
      message("Saved → ", file_path)
      
      
      results[[var_name]] <- model_result
    } else {
      summary$converged[i] <- FALSE
      summary$error[i] <- "No optimizer / REML combination converged"
      results[[var_name]] <- NULL
      
      # ---- Save full result (model + reliabilities + flags) ----
      file_name <- paste0(timescale, "_", var_name, "_", scale_name, "_", suffix, ".rds")
      file_path <- file.path(save_dir, file_name)
      
      
      saveRDS(c(NA,NA,NA,NA,NA), file_path)
      message("Saved → ", file_path)
      
    }
    
    file_path <- "/Users/anna/Documents/4_Reliability Project_Data/Results_R/Summary2.csv"
    
    write.table(
      summary[i,],
      file_path,
      sep = ",",
      row.names = FALSE,
      col.names = !file.exists(file_path),
      append = file.exists(file_path)
    )
    
    
    setTxtProgressBar(pb, i)
  }
  
  
  close(pb)
  
  return(list(results = results, summary = summary))
}



Test_Retest <- function(data,construct, time_var,uid_var){
  
  
  data[[time_var]] <- ave(seq_along(data[[uid_var]]),data[[uid_var]], FUN = seq_along)
  
  long <-reshape(data[,c(uid_var, time_var, construct)], direction ="long", idvar=c(uid_var, time_var), timevar = "item",varying =list(construct), v.names   ="resp")
  

  formula <- as.formula(paste("resp ~ (1 |", uid_var, ")"))
  
  ml3_pa<-lmer(formula,data =long)
  
  print(summary(ml3_pa))
  print(isSingular(ml3_pa, tol = 1e-4))
  print(VarCorr(ml3_pa, tol = 1e-4))
  
  
  var_ml3_pa <- as.data.frame(VarCorr(ml3_pa))
  print(var_ml3_pa)
  
  varP   <- var_ml3_pa[1, "vcov"]
  varE   <- var_ml3_pa[2, "vcov"] # ID effect (Between subject variation)
  
  print(paste("Variance P:",varP))

  k <- length(unique(long[[time_var]])) # maximum number of observations like in mlr; possibly replace with harmonic mean
  m <- length(construct)
  
  print(paste("Measurement Occasions:",k))
  print(paste("Items:",m))
  
  
  test_retest <- varP / (varP +  varE )

  print(round(test_retest,2))
  
  return(test_retest)
  
}

############
# 
# 
# construct = Sleep
# time_var = "day"
# REML_YN = FALSE
# optimizer = "nloptwrap"
# uid_var = "time"
# 
# 
# 
# 
# data[[time_var]] <- ave(seq_along(data[[uid_var]]),data[[uid_var]], FUN = seq_along)
# 
# 
# long <-reshape(data[,c(uid_var, time_var, construct)], direction ="long", idvar=c(uid_var, time_var), timevar = "item",varying =list(construct), v.names   ="resp")
# 
# mlr(
#   x = long,
#   grp = "uid",
#   Time = "day",
#   items = "item",
#   values = "resp",
#   long = TRUE
# )  
# # 


GeneralizabilityTheory_Nezlek <- function(data,construct, time_var,uid_var){
  
  data[[time_var]] <- ave(seq_along(data[[uid_var]]),data[[uid_var]], FUN = seq_along)
  
  long <- reshape(data[,c(uid_var, time_var, construct)], direction ="long", idvar=c(uid_var, time_var), timevar = "item",varying =list(construct), v.names = "resp")
  long$resp = long$resp * 10
  
  formula <- as.formula(
    paste0("resp ~  (1 | ", uid_var, "/",time_var,")") # resp ~ (1|uid) + (1|time:uid) (time:uid = random intercept for each day for each uid (occasions are nested in people))
  )

  #formula <- as.formula(paste("resp ~ (1 |", uid_var, ") + (1 |", uid_var,":",time_var, ")"))
  
  ml3_pa<-lmer(formula,long,  control = lmerControl(optimizer="Nelder_Mead"))
  
  
  print(summary(ml3_pa))
  print(isSingular(ml3_pa, tol = 1e-4))
  print(VarCorr(ml3_pa, tol = 1e-4))
  
  
  var_ml3_pa <- VarCorr(ml3_pa)
  ran_eff = ranef((ml3_pa))
  #print(ranef((ml3_pa)))
  
  varP   <- var_ml3_pa[[uid_var]][[1]]  # ID effect (Between subject variation)
  varOxP <- var_ml3_pa[[paste0(time_var,":",uid_var)]][[1]] # Day:ID effect (random intercept for each day-uid combination -> 0 means no meaningful day to day variation)
  varE   <- (attributes(var_ml3_pa)$sc)^2 # Residual Variance
  
  print(paste("Variance P:",varP))
  print(paste("Variance PxO:",varOxP))
  
  k <- length(unique(long[[time_var]])) # maximum number of observations like in mlr; possibly replace with harmonic mean
  m <- length(construct)
  
  print(paste("Measurement Occasions:",k))
  print(paste("Items:",m))
  
  
  rkrn <- varP / (varP + varOxP / k + varE / (m * k))
  rcn  <- varOxP / (varOxP + varE / m)  # Within: Person by occasion/(person by occasion + measurement error), "the within-person reliability indicates how consistent the responses  of the persons are at a given occasion."
  
  
  ml3_rel_pa <-  c(rkrn, rcn)
  print(ml3_rel_pa)
  
  print(round(ml3_rel_pa,2))
  
  return(ml3_rel_pa)
  
}

GeneralizabilityTheory_Nezlek_Model <- function(data,construct, time_var,uid_var){
  
  data[[time_var]] <- ave(seq_along(data[[uid_var]]),data[[uid_var]], FUN = seq_along)
  
  long <- reshape(data[,c(uid_var, time_var, construct)], direction ="long", idvar=c(uid_var, time_var), timevar = "item",varying =list(construct), v.names = "resp")
  long$resp = long$resp * 10
  
  formula <- as.formula(
    paste0("resp ~  (1 | ", uid_var, "/",time_var,")") # resp ~ (1|uid) + (1|time:uid) (time:uid = random intercept for each day for each uid (occasions are nested in people))
  )
  
  #formula <- as.formula(paste("resp ~ (1 |", uid_var, ") + (1 |", uid_var,":",time_var, ")"))
  
  ml3_pa<-lmer(formula,long,  control = lmerControl(optimizer="Nelder_Mead"))
  
  
  print(summary(ml3_pa))
  print(isSingular(ml3_pa, tol = 1e-4))
  print(VarCorr(ml3_pa, tol = 1e-4))
  
  
  var_ml3_pa <- VarCorr(ml3_pa)
  ran_eff = ranef((ml3_pa))
  #print(ranef((ml3_pa)))
  
  varP   <- var_ml3_pa[[uid_var]][[1]]  # ID effect (Between subject variation)
  varOxP <- var_ml3_pa[[paste0(time_var,":",uid_var)]][[1]] # Day:ID effect (random intercept for each day-uid combination -> 0 means no meaningful day to day variation)
  varE   <- (attributes(var_ml3_pa)$sc)^2 # Residual Variance
  
  print(paste("Variance P:",varP))
  print(paste("Variance PxO:",varOxP))
  
  k <- length(unique(long[[time_var]])) # maximum number of observations like in mlr; possibly replace with harmonic mean
  m <- length(construct)
  
  print(paste("Measurement Occasions:",k))
  print(paste("Items:",m))
  
  
  rkrn <- varP / (varP + varOxP / k + varE / (m * k))
  rcn  <- varOxP / (varOxP + varE / m)  # Within: Person by occasion/(person by occasion + measurement error), "the within-person reliability indicates how consistent the responses  of the persons are at a given occasion."
  
  
  ml3_rel_pa <-  c(rkrn, rcn)
  print(ml3_rel_pa)
  
  print(round(ml3_rel_pa,2))
  
  return(ml3_pa)
  
}

GeneralizabilityTheory_Nezlek_Item <- function(data,construct, time_var,uid_var){
  
  data[[time_var]] <- ave(seq_along(data[[uid_var]]),data[[uid_var]], FUN = seq_along)
  
  long <- reshape(data[,c(uid_var, time_var, construct)], direction ="long", idvar=c(uid_var, time_var), timevar = "item",varying =list(construct), v.names = "resp")
  long$resp = long$resp * 10
  
  formula <- as.formula(
    paste0("resp ~  (1 | ", uid_var, "/",time_var,") + (1 | ", uid_var, ":item) + (1 | item)") 
  )
  
  #formula <- as.formula(paste("resp ~ (1 |", uid_var, ") + (1 |", uid_var,":",time_var, ")"))
  
  ml3_pa<-lmer(formula,long,  control = lmerControl(optimizer="Nelder_Mead"))
  

  print(summary(ml3_pa))
  print(isSingular(ml3_pa, tol = 1e-4))
  print(VarCorr(ml3_pa, tol = 1e-4))
  
  
  var_ml3_pa <- VarCorr(ml3_pa)
  ran_eff = ranef((ml3_pa))
  #print(ranef((ml3_pa)))
  
  varP   <- var_ml3_pa[[uid_var]][[1]]  # ID effect (Between subject variation)
  varOxP <- var_ml3_pa[[paste0(time_var,":",uid_var)]][[1]] # Day:ID effect (random intercept for each day-uid combination -> 0 means no meaningful day to day variation)
  varE   <- (attributes(var_ml3_pa)$sc)^2 # Residual Variance
  varPxI <- var_ml3_pa[[paste0(uid_var, ":item")]][[1]] # ID:item effect variance
  
  
  print(paste("Variance P:",varP))
  print(paste("Variance PxO:",varOxP))
  
  k <- length(unique(long[[time_var]])) # maximum number of observations like in mlr; possibly replace with harmonic mean
  m <- length(construct)
  
  print(paste("Measurement Occasions:",k))
  print(paste("Items:",m))
  
  
  rkrn <- (varP + varPxI / m) / (varP + varPxI / m + varOxP / k + varE / (m * k))
  rcn  <- varOxP / (varOxP + varE / m)  # Within: Person by occasion/(person by occasion + measurement error), "the within-person reliability indicates how consistent the responses  of the persons are at a given occasion."
  
  
  ml3_rel_pa <-  c(rkrn, rcn)
  
  print(round(ml3_rel_pa,2))
  
  return(ml3_rel_pa)
  
}


GeneralizabilityTheory_Nezlek_Item_Model <- function(data,construct, time_var,uid_var){
  
  data[[time_var]] <- ave(seq_along(data[[uid_var]]),data[[uid_var]], FUN = seq_along)
  
  long <- reshape(data[,c(uid_var, time_var, construct)], direction ="long", idvar=c(uid_var, time_var), timevar = "item",varying =list(construct), v.names = "resp")
  long$resp = long$resp * 10
  
  formula <- as.formula(
    paste0("resp ~  (1 | ", uid_var, "/",time_var,") + (1 | ", uid_var, ":item) + (1 | item)") 
  )
  
  #formula <- as.formula(paste("resp ~ (1 |", uid_var, ") + (1 |", uid_var,":",time_var, ")"))
  
  ml3_pa<-lmer(formula,long,  control = lmerControl(optimizer="Nelder_Mead"))
  
  
  print(summary(ml3_pa))
  print(isSingular(ml3_pa, tol = 1e-4))
  print(VarCorr(ml3_pa, tol = 1e-4))
  
  
  var_ml3_pa <- VarCorr(ml3_pa)
  ran_eff = ranef((ml3_pa))
  #print(ranef((ml3_pa)))
  
  varP   <- var_ml3_pa[[uid_var]][[1]]  # ID effect (Between subject variation)
  varOxP <- var_ml3_pa[[paste0(time_var,":",uid_var)]][[1]] # Day:ID effect (random intercept for each day-uid combination -> 0 means no meaningful day to day variation)
  varE   <- (attributes(var_ml3_pa)$sc)^2 # Residual Variance
  varPxI <- var_ml3_pa[[paste0(uid_var, ":item")]][[1]] # ID:item effect variance
  varI <- var_ml3_pa[["item"]][[1]]
  
  print(paste("Variance P:",varP))
  print(paste("Variance PxO:",varOxP))
  
  k <- length(unique(long[[time_var]])) # maximum number of observations like in mlr; possibly replace with harmonic mean
  m <- length(construct)
  
  print(paste("Measurement Occasions:",k))
  print(paste("Items:",m))
  
  
  rkrn <- (varP + varPxI / m) / (varP + varPxI / m + varOxP / k + varE / (m * k))
  rcn  <- varOxP / (varOxP + varE / m)  # Within: Person by occasion/(person by occasion + measurement error), "the within-person reliability indicates how consistent the responses  of the persons are at a given occasion."
  
  
  ml3_rel_pa <-  c(rkrn, rcn)
  
  print(round(ml3_rel_pa,2))
  
  return(ml3_pa)
  
}



GeneralizabilityTheory_Nezlek_Item_Test <- function(data,construct, time_var,uid_var){
  
  data[[time_var]] <- ave(seq_along(data[[uid_var]]),data[[uid_var]], FUN = seq_along)
  
  long <- reshape(data[,c(uid_var, time_var, construct)], direction ="long", idvar=c(uid_var, time_var), timevar = "item",varying =list(construct), v.names = "resp")
  long$resp = long$resp * 10
  
  formula <- as.formula(
    paste0("resp ~  (1 | ", uid_var, "/",time_var,") + (1 | ", uid_var, ":item)") 
  )
  
  #formula <- as.formula(paste("resp ~ (1 |", uid_var, ") + (1 |", uid_var,":",time_var, ")"))
  
  ml3_pa<-lmer(formula,long,  control = lmerControl(optimizer="Nelder_Mead"))
  
  
  print(summary(ml3_pa))
  print(isSingular(ml3_pa, tol = 1e-4))
  print(VarCorr(ml3_pa, tol = 1e-4))
  
  
  var_ml3_pa <- VarCorr(ml3_pa)
  ran_eff = ranef((ml3_pa))
  #print(ranef((ml3_pa)))
  
  varP   <- var_ml3_pa[[uid_var]][[1]]  # ID effect (Between subject variation)
  varOxP <- var_ml3_pa[[paste0(time_var,":",uid_var)]][[1]] # Day:ID effect (random intercept for each day-uid combination -> 0 means no meaningful day to day variation)
  varE   <- (attributes(var_ml3_pa)$sc)^2 # Residual Variance
  varPxI <- var_ml3_pa[[paste0(uid_var, ":item")]][[1]] # ID:item effect variance
  
  
  print(paste("Variance P:",varP))
  print(paste("Variance PxO:",varOxP))
  
  k <- length(unique(long[[time_var]])) # maximum number of observations like in mlr; possibly replace with harmonic mean
  m <- length(construct)
  
  print(paste("Measurement Occasions:",k))
  print(paste("Items:",m))
  
  
  # Total variance of the person-level composite
  total_var <- varP + varPxI / m +
    varOxP / k + varE / (m * k)
  
  # Original Extended Nezlek:
  # Stable person x item differences count as reliable
  rkrn <- (varP + varPxI / m) / total_var
  
  # Alternative: only common person variance is reliable
  rkrn_common <- varP / total_var
  
  # Contribution of stable person x item differences
  contribution_PxI <- (varPxI / m) / total_var
  
  # Within-person reliability (unchanged)
  rcn <- varOxP / (varOxP + varE / m)
  
  # Return all results
  ml3_rel_pa <- c(
    RKRn = rkrn,
    RCn = rcn,
    RKRn_common = rkrn_common,
    Contribution_PxI = contribution_PxI
  )
  
  print(round(ml3_rel_pa, 3))
  
  return(ml3_rel_pa)
  
}


GeneralizabilityTheory <- function(data,construct, time_var,uid_var,REML_YN, optimizer = "nloptwrap"){
  

  data[[time_var]] <- ave(seq_along(data[[uid_var]]),data[[uid_var]], FUN = seq_along)
  
  long <-reshape(data[,c(uid_var, time_var, construct)], direction ="long", idvar=c(uid_var, time_var), timevar = "item",varying =list(construct), v.names = "resp")
  #long$resp = long$resp * 10
  
  
  
  
  formula <- as.formula(
    paste0("resp ~ 1 + 
           (1 | ", uid_var, ") + 
           (1 | ", time_var, ") + 
           (1 | item) + 
           (1 | ", uid_var, ":", time_var, ") + # each subject has their own intercept at a specific day
           (1 | ", uid_var, ":item) + 
           (1 | item:", time_var,")")
  ) ### mlr package
  

  # formula <- as.formula(
  #   paste0("resp ~ 1 +
  #          (1 | ", uid_var, ") +
  #          (1 | ", time_var, ") +
  #          (1 | item) +
  #          (1 | ", uid_var, ":", time_var, ") + # each subject has their own intercept at a specific day
  #          (1 | ", uid_var, ":item) +
  #          (1 |",time_var,":item)")
  # )
  
  
  #test1 <- lmer(formula, data = long)
  test1 <- lmer(formula, data = long, REML = REML_YN, control = lmerControl(optimizer=optimizer)) #nloptwrap, #bobyqa, #nlminb
  print(summary(test1))


  #print(ranef((test1)))

  test <- VarCorr(test1)

  varP<-test[[uid_var]][[1]] # ID effect variance
  varI<-test[["item"]][[1]] # item effect variance
  varO<- test[[time_var]][[1]] # day effect variance
  varPxI<-test[[paste0(uid_var,":item")]][[1]]# ID:item effect variance
  varPxO<- test[[paste0(uid_var,":",time_var)]][[1]]# ID:day effect variance
  varIxO<- test[[paste0("item:",time_var)]][[1]]# day:item effect variance
  varE <- (attributes(test)$sc)^2 # residual variance
  # 
  # varP<-test[4,"vcov"]# ID effect variance
  # varI<-test[6,"vcov"]# item effect variance
  # varO<-test[5,"vcov"]# day effect variance
  # varPxI<-test[2,"vcov"]# ID:item effect variance
  # varPxO<-test[1,"vcov"]# ID:day effect variance
  # varIxO<-test[3,"vcov"]# day:item effect variance
  # varE<-test[7,"vcov"]# residual variance
  # 

  
  
  print(isSingular(test1, tol = 1e-4))
  print(VarCorr(test1))

  # Calculate time points and items
  k <- length(unique(long[[time_var]])) # maximum number of observations like in mlr; possibly replace with harmonic mean
  m <- length(construct)
  print(paste("Measurement Occasions:",k))
  print(paste("Items:",m))

  r1f <- (varP + varPxI / m) /
    (varP + varPxI / m + varE / (m))
  rkf <- (varP + varPxI / m) /
    (varP + varPxI / m + varE / (k * m))
  r1r <- (varP + varPxI / m) /
    (varP + varPxI / m + varO + varPxO + varE / m)


 # Rkr <- (MS_id + MS_pxitem/n.items)/((MS_id + MS_pxitem/n.items + MS_time/n.time + MS_pxt/n.time + error/( n.time * n.items)))


  rkr <- (varP + varPxI / m) /
    (varP + varPxI / m + varO / k + varPxO / (k) + varE / (k * m))

  rc <- (varPxO) / (varPxO + varE / m)

  gt_rel_pa <- c(r1f, rkf, r1r,rkr, rc)

  print(gt_rel_pa)
  #print(long$resp[1:10])
  conv <- unlist(test1@optinfo$conv$lme4)

  return(list(
    gt_rel_pa = gt_rel_pa,
    model        = test1,
    converged    = conv,
    is_singular  = isSingular(test1, tol = 1e-4)
  ))
  
  
  
# 
# 
#  vc <- lme4::VarCorr(test1)
#  MS_id <- vc$uid[1,1]
#  MS_time <- vc$month_num[1,1]
#  MS_items <- vc$item[1,1]
#  MS_pxt <- vc[["uid:month_num"]][[1]]
#  MS_pxitem <- vc[["uid:item"]][[1]]
#  MS_txitem <- vc[["item:month_num"]][[1]]
#  error <- MS_resid <- (attributes(vc)$sc)^2
#  s.lmer <- s.aov <- summary(test1)
# 
#  MS.df <- data.frame(variance= c(MS_id, MS_time ,MS_items, MS_pxt, MS_pxitem, MS_txitem, MS_resid,NA))
# 
#  #rownames(MS.df) <- c("ID","Time","Items","ID x time", "ID x items", "time x items", "Residual","Total")
# 
#  n.items = k
#  n.time = m
# 
# 
#  Rkf <- (MS_id + MS_pxitem/n.items)/((MS_id + MS_pxitem/n.items + error/(n.time * n.items)))
#  R1r <- (MS_id + MS_pxitem/n.items)/((MS_id + MS_pxitem/n.items + MS_time + MS_pxt + error/( n.items)))  #per Sean Lane
#  Rkr <- (MS_id + MS_pxitem/n.items)/((MS_id + MS_pxitem/n.items + MS_time/n.time + MS_pxt/n.time + error/( n.time * n.items)))
#  Rc <- (MS_pxt)/(MS_pxt + error/n.items)
# 
#  gt_rel_pa <- c(NA, Rkf, R1r,Rkr, Rc)
#  print(gt_rel_pa)
#   return(gt_rel_pa)
  
}




#Sleep_omega_day <- multilevel.omega(data[, Sleep], cluster = data$uid, missing = "listwise",nrep = 100000, optim.method = c("nlminb")) # No solution (implausible values)


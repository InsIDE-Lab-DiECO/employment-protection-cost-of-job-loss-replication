#!/usr/bin/env Rscript

install.packages(c('data.table', 'here'))

# Load libraries
library(data.table)

# Print start time
print(paste("Ready, steady, GO!", Sys.time()))

# Set working directory
setwd(here::here())

# Initialise required functions
source("functions.R")

setwd("..") 
Root <- getwd()
source_dir <- file.path(Root, "data")
output_dir <- "Arthur_Output/"

# Define constants
fname <- list.files(source_dir)
fname <- fname[grepl("^lf", fname)]
outcome <- c("job_spell", "job_spell_perm", "lw")
controls <- c("wid", "time", "T")
reps <- 200

# Loop through files and outcomes

for (ii in seq_along(fname)) {
  for (j in seq_along(outcome)) {
    print(paste(ii, j, "start", outcome[j], "from file", fname[ii], Sys.time()))
    
    # Read and prepare data
    mydata <- haven::read_dta(file.path(source_dir, fname[ii]))
    mydata <- as.data.frame(mydata[, c(controls, outcome[j])])
    mysetup <- panel.matrices(panel = mydata, unit = "wid", time = "time", outcome = outcome[j], treatment = "T")
    rm(mydata)
    
    # Estimate tau
    print(paste(ii, j, "tau", Sys.time()))
    tau <- synthdid_estimate(mysetup$Y, mysetup$N0, mysetup$T0)
    rm(mysetup)
    
    # Set seed for bootstrap sampling to ensure reproducibility
    set.seed(103025 + ii * 1000 + j) # Create a unique seed for each (file, outcome) pair
    print(paste(ii, j, "bootstrap", Sys.time()))
    data_boot <- bootstrap_sample(tau, reps)
    # filename_boot <- paste0(output_dir, "boot_", substr(fname[ii], 1, nchar(fname[ii]) - 4), "_", outcome[j], ".RDS")
    # print(paste(ii, j, "save bootstrap samples for", outcome[j], "to file", filename_boot, Sys.time()))
    # saveRDS(data_boot, filename_boot)
    
    # Initialise list for storing sdid estimates for each bootstrap sample. 
    bdata <- list()
    bdata[[1]] <- traj_dif(tau)
    bdata_norm <- list()
    bdata_norm[[1]] <- traj_dif_norm(tau)
    
    colnames(bdata[[1]]) <- c("yo", "ys", "yd")
    colnames(bdata_norm[[1]]) <- c("yo", "ys", "yd")
    for(i in 1:reps) {
      bdata[[i + 1]] <- traj_dif(data_boot[[i]])
      if (j == 3) {
        bdata_norm[[i + 1]] <- traj_dif_norm(data_boot[[i]])
      }
    }
    
    # Transform to data table and add "x" as a period indicator
    bdata <- as.data.table(bdata)
    bdata$x <- 1:nrow(bdata)
    if (j == 3) {
      bdata_norm <- as.data.table(bdata_norm)
      bdata_norm$x <- 1:nrow(bdata_norm)
    }
     
    rm(data_boot)
    
    # Standard deviation calculations over bootstraped samples
    pat <- c("dif", "obs.trajectory", "syn.trajectory")
    for (i in seq_along(pat)) {
      cols <- grep(pat[i], colnames(bdata), value = TRUE)
      bdata[, paste0(substr(pat[i], 1, 3), ".sd") := apply(.SD, 1, sd), .SDcols = cols]
      bdata[, (cols) := NULL]
      
      if (j == 3) {
        cols_norm <- grep(pat[i], colnames(bdata_norm), value = TRUE)
        bdata_norm[, paste0(substr(pat[i], 1, 3), ".sd") := apply(.SD, 1, sd), .SDcols = cols_norm]
        bdata_norm[, (cols_norm) := NULL]
      }
    }
    
    # Save results
    fnameout <- paste0(output_dir, "new_plotdata_", substr(fname[ii], 1, nchar(fname[ii]) - 4), "_", outcome[j], ".RDS")
    print(paste(ii, j, "save files for", outcome[j], "to file", fnameout, Sys.time()))
    saveRDS(bdata, fnameout)
    
    if (j == 3) {
      fnameout_norm <- paste0(output_dir, "norm_plotdata_", substr(fname[ii], 1, nchar(fname[ii]) - 4), "_", outcome[j], ".RDS")
      print(paste(ii, j, "save NORM files for", outcome[j], "to file", fnameout_norm, Sys.time()))
      saveRDS(bdata_norm, fnameout_norm)
    }
    
    rm(bdata, fnameout)
    if (j == 3) {
      rm(bdata_norm, fnameout_norm)
    }
  }
}

print(paste("THE END", Sys.time()))

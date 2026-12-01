

#install.packages(c('readr', 'data.table', 'ggplot2', 'gridExtra', 'paletteer', 'here', 'dplyr'))

library(gridExtra)
library(ggplot2)
library(data.table)
library(dplyr)
library(readr)
library(paletteer)

#setwd(here::here())
#setwd("..")  
Root <- "C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda\\"
Pathdata <- file.path(Root, "data")
Pathcsv <- file.path(Root, "csv")



z <- qnorm(0.975, lower.tail=TRUE)
titles <- c("Hiring Earnings", "Employment Probability", "Open-ended Job Prob.")
tit <- letters[1:3]

###-----------------Functions-------------

# General function to process data
process_data <- function(file_name, outcome, d_val, group_val, scale_factor, group_label, group_names) {
  df <- fread(file.path(Pathcsv, file_name))
  df[, `:=`(
    d = d_val,
    outcome_flag = outcome,
    group_label = group_label,
    biw_hrs1 = biw_hrs1 *100 / scale_factor,
    ci2_l = ci2_l *100 / scale_factor,
    ci2_u = ci2_u *100 / scale_factor,
    sd2 = sd2 *100 / scale_factor,
    label = ifelse(group_val == 0, group_names[1], group_names[2])
  )]
  return(df)
}

# Function to process bootstrap data
process_bootstrap <- function(file_name, outcome, group_val, scale_factor, group_label, group_names) {
  df <- fread(file.path(Pathcsv, file_name))
  for (i in 1:46) {
    sd_i <- sd(df[, get(paste0("B", i))])
    df[, paste0("sd", i)] <- sd_i * 100 / scale_factor
  }
  df$y <- df$y - 14 
  df <- df[df$y <= 33, ]
  for (i in -12:33) {
    df$se[df$y == i] <- df[, get(paste0("sd", i + 13))][df$y == i]
  }
  df$outcome_flag = outcome
  df <- df[, .(y, se, outcome_flag, group_label = group_label, label = ifelse(group_val == 0, group_names[1], group_names[2]))]
  return(df)
}


process_filter_data <- function(data, period){
  data <- data[, {
    biw_tr <- ifelse(d == 1, biw_hrs1, -9999999)
    biw_untr <- ifelse(d == 0, biw_hrs1, -9999999)
    biw_treated <- max(biw_tr)
    biw_untreated <- max(biw_untr)
    diff_biw <- biw_treated - biw_untreated
    ci2_u <- se * z + diff_biw
    ci2_l <- -se * z + diff_biw
    .(biw_treated, biw_untreated, diff_biw, ci2_u, ci2_l)
  }, by = .(y, outcome_flag, group_label, label)]
  
  data <- data[y == period, .SD[1], by = .(y, outcome_flag, group_label, label)]
  
  data[, `:=`(
    eff = diff_biw,
    eff_lb = ci2_l,
    eff_ub = ci2_u,
    fact = 0
  )]
  
  data[, fact := fcase(
    group_label == "gender" & label == "Women", 1,
    group_label == "gender" & label == "Men", 2,
    group_label == "compul_educ" & label == "No", 3,
    group_label == "compul_educ" & label == "Yes", 4,
    group_label == "mage" & label == "Below", 5,
    group_label == "mage" & label == "Above", 6,
    group_label == "south" & label == "Yes", 7,
    group_label == "south" & label == "No", 8,
    group_label == "chsect" & label == "Stayers", 9,
    group_label == "chsect" & label == "Movers", 10,
    group_label == "parttime" & label == "No", 11,
    group_label == "parttime" & label == "Yes", 12
  )]
  
  data <- data[, .(
    eff = mean(eff, na.rm = TRUE),
    eff_lb = mean(eff_lb, na.rm = TRUE),
    eff_ub = mean(eff_ub, na.rm = TRUE)
  ), by = fact]
  
  
  data  <- data %>% arrange(fact) 
  new_values <- data.frame(
    fact = 13:18,
    eff = NA_real_,
    eff_lb = NA_real_,
    eff_ub = NA_real_,
    ord = seq(1, 18, 3)
  )
  data $ord <- seq(1, 18, 1)[-seq(1, 18, 3)]
  data  <- rbindlist(list(data, new_values))
  
  fact_lab <- c(
    "Gender", "Women", "Men", "Education", "Above Compulsory", "Compulsory and Below",
    "Age", "Below Median", "Above Median", "Region", "South", "Rest",
    "Industry mobility", "Stayers", "Movers", "Labor market involvement", "Full Time", "Part Time"
  )
  
  data <- data %>%
    arrange(ord) %>%
    mutate(fact = factor(ord, labels = fact_lab))
  
  return(data)
}


fun_plot <- function(data, limits, breaks, title){
  p <- ggplot(data) +
    geom_segment(aes(x = eff_lb, xend = eff_ub, y = reorder(fact, -ord)), color = "darkblue", linewidth = 0.7) +
 #   geom_segment(aes(x = eff_lb, xend = eff_ub, y = reorder(fact, -ord)), color = "darkblue") +
    geom_point(aes(x = eff, y = reorder(fact, -ord)), color = "darkred", size = 2, shape = 15) +
    geom_vline(xintercept = 0, linetype = "longdash", color = "red", alpha = 0.7, linewidth = 0.7) +
    theme_classic() +
    scale_x_continuous(limits = limits, breaks = breaks, expand = c(0, 0)) +
    labs(title = title) +
    theme(
      panel.grid.major.y = element_line(color = gridcolour),
      plot.title = element_text(hjust = 0.5),
      axis.title = element_blank(),
      legend.position = "None",
      axis.line = element_line(color = "black"),
      axis.text.y = element_text(
        colour = ycolour,
        size = 12,
        face = c(rep(c("plain", "plain", "bold"), 8)))
      )
  return(p)
}

###-----------------Hire Earnings-------------

# Define the parameters for different groupings
groups <- list(
  list(file_prefix = "IW_untr33mwg", d_val = 0, group_label = "gender", group_names = c("Women", "Men"), scale_factors = c(877.3588 , 922.5083  )),
  list(file_prefix = "IW_tr33mwg", d_val = 1, group_label = "gender", group_names = c("Women", "Men"), scale_factors = c(912.1925, 955.0108)),
  list(file_prefix = "IW_untr33mwcompedu", d_val = 0, group_label = "compul_educ", group_names = c("No", "Yes"), scale_factors = c(815.878 , 742.3881)),
  list(file_prefix = "IW_tr33mwcompedu", d_val = 1, group_label = "compul_educ", group_names = c("No", "Yes"), scale_factors = c(769.3697, 701.6314)),
  list(file_prefix = "IW_untr33mwsouth", d_val = 0, group_label = "south", group_names = c("No", "Yes"), scale_factors = c(901.364  , 901.0352  )),
  list(file_prefix = "IW_tr33mwsouth", d_val = 1, group_label = "south", group_names = c("No", "Yes"), scale_factors = c(941.0676 , 924.339 )),
  list(file_prefix = "IW_untr33mwmage", d_val = 0, group_label = "mage", group_names = c("Below", "Above"), scale_factors = c(902.2184 , 916.6882 )),
  list(file_prefix = "IW_tr33mwmedage", d_val = 1, group_label = "mage", group_names = c("Below", "Above"), scale_factors = c(923.6408 , 948.5251 )),
  list(file_prefix = "IW_untr33mwsec", d_val = 0, group_label = "chsect", group_names = c("Stayers", "Movers"), scale_factors = c(912.0297 , 894.4504 )),
  list(file_prefix = "IW_tr33mwsec", d_val = 1, group_label = "chsect", group_names = c("Stayers", "Movers"), scale_factors = c(941.906 ,  929.0021)),
  list(file_prefix = "IW_untr33mwpt", d_val = 0, group_label = "parttime", group_names = c("No", "Yes"), scale_factors = c(996.547 , 664.2296 )),
  list(file_prefix = "IW_tr33mwpt", d_val = 1, group_label = "parttime", group_names = c("No", "Yes"), scale_factors = c(1026.421 , 710.1402 ))
)

# Process all datasets
all_data_list <- lapply(groups, function(group) {
  file_names <- paste0(group$file_prefix, c("0.csv", "1.csv"))
  lapply(seq_along(file_names), function(i) {
    process_data(file_names[i], outcome = 1, group$d_val, i - 1, group$scale_factors[i], group$group_label, group$group_names)
  }) %>%
    rbindlist()
})

# Combine all processed datasets
all_data <- rbindlist(all_data_list, fill = TRUE)

# Define the bootstrap parameters with consistent structure
bootstrap_groups <- list(
  list(file_prefix = "boot_DIWwg", group_label = "gender", group_names = c("Women", "Men"), scale_factors = c(877.3588 , 922.5083)),
  list(file_prefix = "boot_DIWwed", group_label = "compul_educ", group_names = c("No", "Yes"), scale_factors = c(815.878 , 742.3881)),
  list(file_prefix = "boot_DIWwsouth", group_label = "south", group_names = c("No", "Yes"), scale_factors = c(901.364  , 901.0352 )),
  list(file_prefix = "boot_DIWwmage", group_label = "mage", group_names = c("Below", "Above"), scale_factors = c(902.2184 , 916.6882 )),
  list(file_prefix = "boot_DIWwmov", group_label = "chsect", group_names = c("Stayers", "Movers"), scale_factors = c(912.0297 , 894.4504 )),
  list(file_prefix = "boot_DIWwpt", group_label = "parttime", group_names = c("No", "Yes"), scale_factors = c(996.547, 664.2296 ))
)

# Process all bootstrap datasets
bootstrap_data_list <- lapply(bootstrap_groups, function(group) {
  file_names <- paste0(group$file_prefix, c("0.csv", "1.csv"))
  #file_names <- ifelse(file_names == "boot_DIWwg1.csv", "boot_DIWwg2.csv", file_names)
  lapply(seq_along(file_names), function(i) {
    process_bootstrap(file_names[i], outcome = 1, i - 1, group$scale_factors[i], group$group_label, group$group_names)
  }) %>%
    rbindlist()
})

# Combine all processed bootstrap datasets
bootstrap_data <- rbindlist(bootstrap_data_list)

# Merge all_data with bootstrap_data
merged_data1 <- merge(all_data, bootstrap_data, by = c("y", "outcome_flag", "group_label", "label"))

###-----------------Job Spell-------------

# Define the parameters for different groupings
groups2 <- list(
  list(file_prefix = "IW_untr33mjob_spellg", d_val = 0, group_label = "gender", group_names = c("Women", "Men"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spellg", d_val = 1, group_label = "gender", group_names = c("Women", "Men"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spellcompedu", d_val = 0, group_label = "compul_educ", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spellcompedu", d_val = 1, group_label = "compul_educ", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spellsouth", d_val = 0, group_label = "south", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spellsouth", d_val = 1, group_label = "south", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spellmage", d_val = 0, group_label = "mage", group_names = c("Below", "Above"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spellmedage", d_val = 1, group_label = "mage", group_names = c("Below", "Above"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spellsec", d_val = 0, group_label = "chsect", group_names = c("Stayers", "Movers"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spellsec", d_val = 1, group_label = "chsect", group_names = c("Stayers", "Movers"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spellpt", d_val = 0, group_label = "parttime", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spellpt", d_val = 1, group_label = "parttime", group_names = c("No", "Yes"), scale_factors = c(100, 100))
)

# Process all datasets
all_data_list2 <- lapply(groups2, function(group) {
  file_names <- paste0(group$file_prefix, c("0.csv", "1.csv"))
  lapply(seq_along(file_names), function(i) {
    process_data(file_names[i], outcome = 2, group$d_val, i - 1, group$scale_factors[i], group$group_label, group$group_names)
  }) %>%
    rbindlist()
})

# Combine all processed datasets
all_data2 <- rbindlist(all_data_list2, fill = TRUE)

# Define the bootstrap parameters with consistent structure
bootstrap_groups2 <- list(
  list(file_prefix = "boot_DIWjsg", group_label = "gender", group_names = c("Women", "Men"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWjseduc", group_label = "compul_educ", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWjssouth", group_label = "south", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWjsmedage", group_label = "mage", group_names = c("Below", "Above"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWjsmov", group_label = "chsect", group_names = c("Stayers", "Movers"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWjspt", group_label = "parttime", group_names = c("No", "Yes"), scale_factors = c(100, 100))
)

# Process all bootstrap datasets
bootstrap_data_list2 <- lapply(bootstrap_groups2, function(group) {
  file_names <- paste0(group$file_prefix, c("0.csv", "1.csv"))
  file_names <- ifelse(file_names == "boot_DIWjsg0.csv", "boot_DIWjsg2.csv", file_names)
  file_names <- ifelse(file_names == "boot_DIWjspt1.csv", "boot_DIWjpt1.csv", file_names)
  lapply(seq_along(file_names), function(i) {
    process_bootstrap(file_names[i], outcome = 2, i - 1, group$scale_factors[i], group$group_label, group$group_names)
  }) %>%
    rbindlist()
})

# Combine all processed bootstrap datasets
bootstrap_data2 <- rbindlist(bootstrap_data_list2)

# Merge all_data with bootstrap_data
merged_data2 <- merge(all_data2, bootstrap_data2, by = c("y", "outcome_flag", "group_label", "label"))

###-----------------Permanent Job Probability-------------

# Define the parameters for different groupings
groups3 <- list(
  list(file_prefix = "IW_untr33mjob_spell_permg", d_val = 0, group_label = "gender", group_names = c("Women", "Men"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spell_permg", d_val = 1, group_label = "gender", group_names = c("Women", "Men"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spell_permcompedu", d_val = 0, group_label = "compul_educ", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spell_permcompedu", d_val = 1, group_label = "compul_educ", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spell_permsouth", d_val = 0, group_label = "south", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spell_permsouth", d_val = 1, group_label = "south", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spell_permmage", d_val = 0, group_label = "mage", group_names = c("Below", "Above"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spell_permmedage", d_val = 1, group_label = "mage", group_names = c("Below", "Above"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spell_permsec", d_val = 0, group_label = "chsect", group_names = c("Stayers", "Movers"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spell_permsec", d_val = 1, group_label = "chsect", group_names = c("Stayers", "Movers"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_untr33mjob_spell_permpt", d_val = 0, group_label = "parttime", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "IW_tr33mjob_spell_permpt", d_val = 1, group_label = "parttime", group_names = c("No", "Yes"), scale_factors = c(100, 100))
)

# Process all datasets
all_data_list3 <- lapply(groups3, function(group) {
  file_names <- paste0(group$file_prefix, c("0.csv", "1.csv"))
  lapply(seq_along(file_names), function(i) {
    process_data(file_names[i], outcome = 3, group$d_val, i - 1, group$scale_factors[i], group$group_label, group$group_names)
  }) %>%
    rbindlist()
})

# Combine all processed datasets
all_data3 <- rbindlist(all_data_list3, fill = TRUE)

# Define the bootstrap parameters with consistent structure
bootstrap_groups3 <- list(
  list(file_prefix = "boot_DIWpjsg", group_label = "gender", group_names = c("Women", "Men"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWjspeduc", group_label = "compul_educ", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWpjsouth", group_label = "south", group_names = c("No", "Yes"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWpjsmage", group_label = "mage", group_names = c("Below", "Above"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWpjsmov", group_label = "chsect", group_names = c("Stayers", "Movers"), scale_factors = c(100, 100)),
  list(file_prefix = "boot_DIWpjpt", group_label = "parttime", group_names = c("No", "Yes"), scale_factors = c(100, 100))
)

# Process all bootstrap datasets
bootstrap_data_list3 <- lapply(bootstrap_groups3, function(group) {
  file_names <- paste0(group$file_prefix, c("0.csv", "1.csv"))
  file_names <- ifelse(file_names == "boot_DIWpjsg0.csv", "boot_DIWpjsg2.csv", file_names)
  file_names <- ifelse(file_names == "boot_DIWpjspt1.csv", "boot_DIWjpt1.csv", file_names)
  lapply(seq_along(file_names), function(i) {
    process_bootstrap(file_names[i], outcome = 3, i - 1, group$scale_factors[i], group$group_label, group$group_names)
  }) %>%
    rbindlist()
})

# Combine all processed bootstrap datasets
bootstrap_data3 <- rbindlist(bootstrap_data_list3)

# Merge all_data with bootstrap_data
merged_data3 <- merge(all_data3, bootstrap_data3, by = c("y", "outcome_flag", "group_label", "label"))

###-----------------Plots-------------

empty_plot <- ggplot() + theme_void() # Initialise empty plot to add space in grids

plot_data_1m <- list()
plot_data_12m <- list()
plot_data_33m <- list()
for(i in 1:3){
  plot_data_1m[[i]] <- process_filter_data(get(paste0("merged_data", i)), period = 1)
  plot_data_12m[[i]] <- process_filter_data(get(paste0("merged_data", i)), period = 12)
  plot_data_33m[[i]] <- process_filter_data(get(paste0("merged_data", i)), period = 33)
  }

ycolour <- c(rep(c("black", "black", "darkred"), 8))
gridcolour <- c(rep(c("azure3", "azure3", "white"), 8))

###-----------------Figure 6-------------  

lim1 <- data.frame(lw = c(-22, 5), 
                  js = c(-0.105, 0.01), 
                  pj = c(-0.05, 0.05))

br1 <- data.frame(lw = seq(-20, 10, by = 5), 
                 js = seq(-0.15, 0.03, by = 0.03), 
                 pj = seq(-0.06, 0.06, by = 0.02))

panel_plot <- list()
for (i in seq_along(titles)) {
  panel_plot[[i]] <- fun_plot(
    data = plot_data_1m[[i]], 
    limits = lim1 %>% pull(i),
    breaks = br1 %>% pull(i),
    title = paste0("(", tit[i], ") ", titles[i]))
}
figure_7 <- list()
for(i in seq_along(titles)){
  combined_plot <- arrangeGrob(empty_plot, panel_plot[[i]], empty_plot, 
                               ncol = 1, heights = c(0.7, 9.5, 0.7))
  figure_7[[i]] <- combined_plot
}

pdf("C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda\\figures\\Figure_6.pdf", width = 16, height = 10.67)
grid.arrange(grobs = figure_7, ncol = 3)
dev.off()

###-----------------Figure 7------------- 

lim2 <- data.frame(lw = c(-35, 1), 
                  js = c(-0.30, 0.10), 
                  pj = c(-0.06, 0.06))

br2 <- data.frame(lw = seq(-30, 5, by = 5), 
                js = round(seq(-0.30, 0.05, by = 0.05), 2),
              #   js = seq(-0.30, 0.05, by = 0.05), 
                 pj = seq(-0.25, 0.1, by = 0.05))


panel_plot2 <- list()
for (i in seq_along(titles)) {
  panel_plot2[[i]] <- fun_plot(
    data = plot_data_12m[[i]], 
    limits = lim2 %>% pull(i),
    breaks = br2 %>% pull(i),
    title = paste0("(", tit[i], ") ", titles[i]))
}

figure_8 <- list()
for(i in seq_along(titles)){
  combined_plot <- arrangeGrob(empty_plot, panel_plot2[[i]], empty_plot, 
                               ncol = 1, heights = c(0.7, 9.5, 0.7))
  figure_8[[i]] <- combined_plot
}

pdf("C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda\\figures\\Figure_7.pdf", width = 16, height = 10.67)
grid.arrange(grobs = figure_8, ncol = 3)
dev.off()

###-----------------Figure 8------------- 

lim3 <- data.frame(lw = c(-20, 12), 
                  js = c(-0.12, 0.055), 
                  pj = c(-0.05, 0.2))

br3 <- data.frame(lw = seq(-15, 15, by = 5), 
                 js = seq(-0.1, 0.20, by = 0.05), 
                 pj = seq(-0.05, 0.25, by = 0.05))

panel_plot3 <- list()
for (i in seq_along(titles)) {
  panel_plot3[[i]] <- fun_plot(
    data = plot_data_33m[[i]], 
    limits = lim3 %>% pull(i),
    breaks = br3 %>% pull(i),
    title = paste0("(", tit[i], ") ", titles[i]))
}
figure_9 <- list()
for(i in seq_along(titles)){
  combined_plot <- arrangeGrob(empty_plot, panel_plot3[[i]], empty_plot, 
                               ncol = 1, heights = c(0.7, 9.5, 0.7))
  figure_9[[i]] <- combined_plot
}

pdf("C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda\\figures\\Figure_8.pdf", width = 16, height = 10.67)
grid.arrange(grobs = figure_9, ncol = 3)
dev.off()


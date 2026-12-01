

#install.packages(c('data.table', 'ggplot2', 'ggthemes', 'dplyr', 'gridExtra', 'here'))

library(data.table)
library(dplyr)
library(ggplot2)
library(ggthemes)
library(gridExtra)


#setwd(here::here())
#setwd("..")  



Root <- "C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda"
Pathdata <- file.path(Root, "data")
Pathcsv <- file.path(Root, "csv")
Pathint <- file.path(Root, "intermediate_data")
Pathout <- file.path(Root, "Arthur_Output")

var <- c("lw", "js", "pj")
type <- c("all", "lay0", "lay1")

datafiles <- c("/boot_DIW_quits.dta", "/boot_DIW_quit.dta", "/boot_DIW_quitspj.dta") # for figure 5

fnames <- list.files("C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda\\Arthur_Output") # for figure 6
fnames <- fnames[grepl("^ne", fnames) & !grepl("lw", fnames) | grepl("^no", fnames)]

z <- qnorm(0.975, lower.tail=TRUE)
titles <- c("Hiring Earnings", "Employment Probability", "Open-ended Job Prob.")
tit <- letters[1:6]

norm_factor_tr <- 936.3429
norm_factor_untr <- 903.3044

empty_plot <- ggplot() + theme_void() # Initialise empty plot to add space in grids


##--------------Functions --------------------

process_data <- function(data, var, layoff) {
  for(i in 1:46) {
    data[[paste0("sd", i)]] <- sd(data[[paste0("B", i)]])
  }
  data <- data %>%
    mutate(y = y - 14) %>%
    filter(y <= 33) %>%
    mutate(outcome_flag = ifelse(var == "js", 2, ifelse(var == "lw", 1, 3)),
           layoffs = ifelse(layoff == "all", 2, ifelse(layoff == "lay0", 0, 1)),
           se = NA)
  for(i in -12:33) {
    t <- i + 13
    data$se[data$y == i] <- mean(data[[paste0("sd", t)]], na.rm = TRUE)
  }
  data <- data %>%
    select(y, se, outcome_flag, layoffs, starts_with("sd"))
  
  return(data)
}

process_file <- function(file_path, d, outcome_flag, norm, lw = FALSE) {
  data <- fread(file_path)
  data[, d := d]
  data[, outcome_flag := outcome_flag]
  if(lw) {
    cols <- c("b2way_hrs1", "ci1_l", "ci1_u", "biw_hrs1", "ci2_l", "ci2_u", "sd2")
    data[, (cols) := lapply(.SD, function(x) x * 100 / norm), .SDcols = cols]
  }
  return(data)
}

plot_common <- function(data, title, labels, line1, line2, se1, se2, breaks, facet = FALSE, panela = FALSE) {
  p <- ggplot(data, aes(x = y)) +
    geom_line(aes(y = !!sym(line1), color = labels[1], linetype = labels[1]), linewidth = 0.9) +
    geom_ribbon(aes(ymin = !!sym(line1) - z * !!sym(se1), 
                    ymax = !!sym(line1) + z * !!sym(se1)), 
                alpha = 0.3, fill = 'grey45') +
    geom_line(aes(y = !!sym(line2), color = labels[2], linetype = labels[2]), linewidth = 0.9) +
    geom_ribbon(aes(ymin = !!sym(line2) - z * !!sym(se2), 
                    ymax = !!sym(line2) + z * !!sym(se2)), 
                alpha = 0.3, fill = 'grey45') +
    geom_hline(yintercept = 0, color = "black", alpha = 0.7, linetype = "longdash", linewidth = 0.5) +
    geom_vline(xintercept = 12, color = "black", alpha = 0.7, linetype = "longdash", linewidth = 0.5) +
    geom_vline(xintercept = -1, color = "black", alpha = 0.7, linetype = "dashed", linewidth = 0.6) +
    geom_vline(xintercept = 21, color = "black", alpha = 0.7, linetype = "dashed", linewidth = 0.6) +
    scale_y_continuous(breaks = breaks,
      labels = function(x) {
      if (data$outcome_flag[i] == 1 & !panela) {
        scales::percent(x/100, accuracy = 1)
      } else { if(data$outcome_flag[i] == 1 & panela) {
        sprintf('%.0f', x)
      } else
        sprintf('%.2f', x)
      }
    }) +
    scale_color_manual(values = setNames(c('red', 'blue'), labels)) +
    scale_linetype_manual(values = setNames(c("solid", "dashed"), labels)) +
    labs(color = "", linetype = "", x = "Month deviation from dismissal", y = "Differential trend by treatment", title = title) +
    theme_bw() +
    theme(plot.margin = margin(0.5, 0.5, 0.5, 0.5, "cm"), panel.background = element_blank(),
          panel.border = element_blank(), 
          panel.grid.minor = element_blank(), plot.title = element_text(hjust = 0.5), 
          legend.position = "bottom", 
          legend.background = element_rect(color = "black", linewidth = 0.5, fill = "white"), 
          legend.key.size = unit(2.2, "cm"),
          legend.key.height = unit(0.5,"cm"),
          legend.text = element_text(size = 12),
          legend.key.spacing.x = unit(1, "cm"),
          axis.line = element_line(color = "black")) +
    guides(color = guide_legend(override.aes = list(linewidth = 2)))
   
  if (facet) {
    p <- p + facet_wrap(~ layoffs) + theme(strip.background = element_rect(fill = "azure2"))
  }
  
  return(p)
}

plot_single <- function(data, title, line, se, breaks, facet = FALSE, panela = FALSE) {
  p <- ggplot(data, aes(x = y)) +
    geom_line(aes(y = !!sym(line)), color = "midnightblue", linewidth = 0.9) +
    geom_ribbon(aes(ymin = !!sym(line) - z * !!sym(se), 
                    ymax = !!sym(line) + z * !!sym(se)), 
                alpha = 0.3, fill = 'grey45') +
    geom_hline(yintercept = 0, color = "black", alpha = 0.7, linetype = "longdash", linewidth = 0.5) +
    geom_vline(xintercept = 12, color = "black", alpha = 0.7, linetype = "longdash", linewidth = 0.5) +
    geom_vline(xintercept = -1, color = "black", alpha = 0.7, linetype = "dashed", linewidth = 0.6) +
    geom_vline(xintercept = 21, color = "black", alpha = 0.7, linetype = "dashed", linewidth = 0.6) +
    scale_y_continuous(breaks = breaks,
      labels = function(x) {
      if (data$outcome_flag[i] == 1 & !panela) {
        scales::percent(x/100, accuracy = 1)
      } else { if(data$outcome_flag[i] == 1 & panela) {
        sprintf('%.0f', x)
      } else
        sprintf('%.2f', x)
      }
    }) +
    labs(color = "", x = "Month deviation from dismissal", y = "Treatment Effects", title = title) +
    theme_bw() +
    theme(plot.margin = margin(0.5, 0.5, 0.5, 0.5, "cm"), panel.background = element_blank(),
          panel.border = element_blank(), 
          panel.grid.minor = element_blank(), plot.title = element_text(hjust = 0.5),
          legend.position = "none",
          legend.key.size = unit(2.2, "cm"),
          legend.key.height = unit(0.5,"cm"),
          legend.text = element_text(size = 12),
          legend.key.spacing.x = unit(1, "cm"),
          axis.line = element_line(color = "black")) +
    guides(color = guide_legend(override.aes = list(linewidth = 2)))
  
  if (facet) {
    p <- p + facet_wrap(~ layoffs) + theme(strip.background = element_rect(fill = "azure2"))
  }
  
  return(p)
}

plot_diwsdid <- function(data, title, labels, line1, line2, se1, se2, breaks, facet = FALSE, panela = FALSE) {
  p <- ggplot(data, aes(x = y)) +
    geom_line(aes(y = !!sym(line1), color = labels[1], linetype = labels[1]), linewidth = 0.9) +
    geom_ribbon(aes(ymin = !!sym(line1) - z * !!sym(se1), 
                    ymax = !!sym(line1) + z * !!sym(se1)), 
                alpha = 0.3, fill = 'grey45') +
    geom_line(aes(y = !!sym(line2), color = labels[2], linetype = labels[2]), linewidth = 0.9) +
    geom_ribbon(aes(ymin = !!sym(line2) - z * !!sym(se2), 
                    ymax = !!sym(line2) + z * !!sym(se2)), 
                alpha = 0.3, fill = 'grey45') +
    geom_hline(yintercept = 0, color = "black", alpha = 0.7, linetype = "longdash", linewidth = 0.5) +
    geom_vline(xintercept = 12, color = "black", alpha = 0.7, linetype = "longdash", linewidth = 0.5) +
    geom_vline(xintercept = -1, color = "black", alpha = 0.7, linetype = "dashed", linewidth = 0.6) +
    geom_vline(xintercept = 21, color = "black", alpha = 0.7, linetype = "dashed", linewidth = 0.6) +
    scale_y_continuous(breaks = breaks,
                       labels = function(x) {
                         if (data$outcome_flag[i] == 1 & !panela) {
                           scales::percent(x/100, accuracy = 1)
                         } else { if(data$outcome_flag[i] == 1 & panela) {
                           sprintf('%.0f', x)
                         } else
                           sprintf('%.2f', x)
                         }
                       }) +
    scale_color_manual(values = setNames(c( "midnightblue", "midnightblue"), labels)) +
    scale_linetype_manual(values = setNames(c("solid", "dashed"), labels)) +
    labs(color = "", linetype = "", x = "Month deviation from dismissal", y = "Differential trend by treatment", title = title) +
    theme_bw() +
    theme(plot.margin = margin(0.5, 0.5, 0.5, 0.5, "cm"), panel.background = element_blank(),
          panel.border = element_blank(), 
          panel.grid.minor = element_blank(), plot.title = element_text(hjust = 0.5), 
          legend.position = "bottom", 
          legend.background = element_rect(color = "black", linewidth = 0.5, fill = "white"), 
          legend.key.size = unit(2.2, "cm"),
          legend.key.height = unit(0.5,"cm"),
          legend.text = element_text(size = 12),
          legend.key.spacing.x = unit(1, "cm"),
          axis.line = element_line(color = "black")) +
    guides(color = guide_legend(override.aes = list(linewidth = 2)))
  
  if (facet) {
    p <- p + facet_wrap(~ layoffs) + theme(strip.background = element_rect(fill = "azure2"))
  }
  
  return(p)
}


##--------------Data preparation --------------------

## Data for figure 2 --------------------------------------- 

w_tr <- process_file(file.path(Pathcsv, "IW_tr33mw.csv"), 1, 1, 100, lw = TRUE)
w_untr <- process_file(file.path(Pathcsv, "IW_untr33mw.csv"), 0, 1, 100, lw = TRUE)
js_tr <- process_file(file.path(Pathcsv, "IW_tr33mjob_spell.csv"), 1, 2, 100)
js_untr <- process_file(file.path(Pathcsv, "IW_untr33mjob_spell.csv"), 0, 2, 100)
pj_tr <- process_file(file.path(Pathcsv, "IW_tr33mjob_spell_perm.csv"), 1, 3, 100)
pj_untr <- process_file(file.path(Pathcsv, "IW_untr33mjob_spell_perm.csv"), 0, 3, 100)

combined_data <- rbind(w_tr, w_untr, js_tr, js_untr, pj_tr, pj_untr, fill = TRUE)

alldata <- data.table()
for (i in 1:3) {
  subset_data <- combined_data[outcome_flag == i]
  collapsed_data <- subset_data[, .(biw_hrs1 = mean(biw_hrs1, na.rm = TRUE),
                                    ci2_l = mean(ci2_l, na.rm = TRUE),
                                    ci2_u = mean(ci2_u, na.rm = TRUE)), 
                                keyby = .(y, d)]
  
  collapsed_data[, outcome_flag := i]
  alldata <- rbind(alldata, collapsed_data)
}
alldata[d == 1, ':='(biw_hrs1_tr = biw_hrs1,
                     se1 = (ci2_u - ci2_l) / (2 * qnorm(0.975)))]
alldata[d == 0, ':='(biw_hrs1_untr = biw_hrs1,
                     se2 = (ci2_u - ci2_l) / (2 * qnorm(0.975)))]
alldata[, c("biw_hrs1", "ci2_l", "ci2_u") := NULL]

alldata <- merge(alldata[d == 0, !c("d", "biw_hrs1_tr", "se1")],
                 alldata[d == 1, !c("d", "biw_hrs1_untr", "se2")],
                 by = c("y", "outcome_flag"))


## Data for figure 4 --------------------------------------- 

cols = c("y", "d", "outcome_flag", "biw_hrs1", "quits")  
data1 <- haven::read_dta(file.path(Pathint, "IW_quits_33m.dta"), col_select = all_of(cols))
mdata <- list()

for(i in seq_along(datafiles)) {
  data2 <- haven::read_dta(file.path(Pathint, paste0(datafiles[i])))
  mdata[[i]] <- merge(data1, data2, by = c("y", "outcome_flag",  "quits"), all.x = TRUE)
  
  mdata[[i]] <- mdata[[i]] %>% 
    group_by(y, outcome_flag, quits) %>%
    mutate(biw_tr = ifelse(d == 1, biw_hrs1, -9999999),
           biw_treated = max(biw_tr, na.rm = TRUE),
           biw_untr = ifelse(d == 0, biw_hrs1, -9999999),
           biw_untreated = max(biw_untr, na.rm = TRUE),
           diff_biw = biw_treated - biw_untreated) %>%
    summarise(diff_biw = mean(diff_biw),
              se = mean(se, na.rm = TRUE),
              biw_treated = mean(biw_treated),
              biw_untreated = mean(biw_untreated),
              .groups = "drop")
  
  mdata[[i]] <- rename(mdata[[i]], layoffs = quits)
  mdata[[i]]$layoffs <- factor(mdata[[i]]$layoffs, labels = c("Non Quitters", "Quitters"))
  setDT(mdata[[i]])
}


## Data for figure 5. The merged dataset will be used for figures 2 and 3 as well -----

data.l <- list()
k <- 1
for(i in seq_along(var)) {
  for(j in seq_along(type)) {
    fname <- file.path(Pathcsv, paste0("boot_DIW", var[i], ifelse(type[j] == "all", "", paste0(type[j])), ".csv"))
    data <- fread(fname)
    data <- process_data(data, var[i], type[j])
    data.l$data[[k]] <- data
    data.l$name[[k]] <- paste0(var[i], "_" ,type[j])
    k <- k + 1
  }
}

cols <- c("temp", "y", "d", "outcome_flag", "biw_hrs1", "layoffs")
data_dta <- data.frame(matrix(ncol = 5, nrow = 0))
colnames(data_dta) <- cols[-1]
for(j in 1:2){
  fname <- file.path(Pathint, paste0("IW_all33m", ifelse(type[j] == "all", "", "_lay"), ".dta"))
  data1 <- haven::read_dta(fname) %>%
    select(all_of(cols[-c(1, 1 + 5*(type[j] == "all"))]))
  if(!"layoffs" %in% names(data1)) data1$layoffs <- 2
  data_dta <- rbind(data_dta, data1)
}

for(i in seq_along(data.l$data)) {
  data.l$data[[i]] <- merge(data.l$data[[i]], data_dta, by = c("y", "outcome_flag", "layoffs"), all.x = TRUE) %>%
    group_by(y, outcome_flag, layoffs) %>%
    mutate(biw_tr = ifelse(d == 1, biw_hrs1, -9999999),
           biw_treated = max(biw_tr, na.rm = TRUE),
           biw_untr = ifelse(d == 0, biw_hrs1, -9999999),
           biw_untreated = max(biw_untr, na.rm = TRUE),
           diff_biw = biw_treated - biw_untreated) %>%
    summarise(diff_biw = mean(diff_biw),
              se = mean(se, na.rm = TRUE),
              biw_treated = mean(biw_treated),
              biw_untreated = mean(biw_untreated),
              .groups = "drop")

  data.l$data[[i]]$se <- ifelse(data.l$data[[i]]$outcome_flag == 1,
                                data.l$data[[i]]$se  * 100 / norm_factor_untr,
                                data.l$data[[i]]$se)
}

pld <- list()
for(i in seq_along(fnames)){
  pld$data[[i]] <- readRDS(file.path(Pathout, fnames[i])) %>%
    mutate(x = x - 14, layoffs = ifelse(grepl("lf1", fnames[i]), 1, ifelse(grepl("lf0", fnames[i]), 0, 2)),
           outcome_flag = ifelse(grepl("job_spell_perm", fnames[i]), 3, ifelse(grepl("lw", fnames[i]), 1, 2))) %>%
    rename(y = x)
  pld$name[[i]] <- paste0(ifelse(grepl("job_spell_perm", fnames[i]), "pj", ifelse(grepl("lw", fnames[i]), "lw", "js")), "_", 
                          ifelse(grepl("lf1", fnames[i]), "lay1", ifelse(grepl("lf0", fnames[i]), "lay0", "all")))
}  

rm(data, data1, data_dta, cols, k)

mdata.l <- rbindlist(data.l$data)
mpld <- rbindlist(pld$data)
merged_data <- merge(mdata.l, mpld, by = c("y", "layoffs", "outcome_flag"), all = TRUE)
merged_data$layoffs <- factor(merged_data$layoffs, labels = c("Non Laid off", "Laid off", "All"))

##-------------Data update --------------------

##--for figure 2 and 5--

tempfname <- file.path(Pathcsv, "boot_DIWw.csv")
tempdata <- fread(tempfname)
tempdata <- process_data(tempdata, var[1], type[1])
tempdata$layoffs <- factor(tempdata$layoffs, labels = c("All"))
tempdata <- tempdata[alldata[outcome_flag == 1, c("y", "biw_hrs1_untr", "biw_hrs1_tr")], on = "y"]
tempdata$biw_hrs1_tr <- tempdata$biw_hrs1_tr * 100 / norm_factor_tr
tempdata$biw_hrs1_untr <- tempdata$biw_hrs1_untr * 100 / norm_factor_untr
tempdata$diff_biw <- tempdata$biw_hrs1_tr - tempdata$biw_hrs1_untr

merged_result <- merge(
  tempdata[, .(y, outcome_flag, layoffs, diff_biw, se)], 
  merged_data[outcome_flag == 1 & layoffs == "All",], 
  by = c("y", "outcome_flag", "layoffs"), 
  all = TRUE
)
merged_result[, `:=`(
  se = ifelse(outcome_flag == 1 & layoffs == "All", se.x, se.y),
  diff_biw = ifelse(outcome_flag == 1 & layoffs == "All", diff_biw.x, diff_biw.y)
)][, c("se.x", "se.y", "diff_biw.x", "diff_biw.y") := NULL]

merged_data[outcome_flag == 1 & layoffs == "All",] <- merged_data[outcome_flag == 1 & layoffs == "All",
][merged_result[, .(diff_biw, se, y)], on = .(y), `:=`(se = i.se * 100 / norm_factor_untr,
                                                       diff_biw = i.diff_biw)]

rm(tempfname, tempdata, merged_result)

#--for figure 3 and 5--

lab <- c("Non Laid off", "Laid off")
for(i in 1:2){
tempfname <- file.path(Pathcsv, paste0("boot_DIWwl", i-1,".csv"))
tempdata <- fread(tempfname)
tempdata <- process_data(tempdata, var[1], type[i+1])
tempdata$layoffs <- factor(tempdata$layoffs, labels = lab[i])
w_tr <- fread(file.path(Pathcsv, paste0("IW_trwl", i-1, ".csv")))
w_untr <- fread(file.path(Pathcsv, paste0("IWunt_wl", i-1, ".csv")))
w_tr$biw_hrs1 <- w_tr$biw_hrs1 * 100 / norm_factor_tr
w_untr$biw_hrs1 <- w_untr$biw_hrs1 * 100 / norm_factor_untr
merged_data[outcome_flag == 1 & layoffs == lab[i],] <- merged_data[outcome_flag == 1 & layoffs == lab[i],][w_tr[, .(biw_hrs1, y)], on = .(y), biw_treated := i.biw_hrs1]
merged_data[outcome_flag == 1 & layoffs == lab[i],] <- merged_data[outcome_flag == 1 & layoffs == lab[i],][w_untr[, .(biw_hrs1, y)], on = .(y), biw_untreated := i.biw_hrs1]
merged_data[outcome_flag == 1 & layoffs == lab[i],] <- merged_data[outcome_flag == 1 & layoffs == lab[i],][tempdata[, .(se, y)], on = .(y), se := i.se  * 100 / norm_factor_untr]

merged_data[outcome_flag == 1 & layoffs == lab[i], diff_biw := biw_treated - biw_untreated]
}
rm(tempfname, tempdata, lab)

#--for figure 4--

lab <- c("Non Quitters", "Quitters")
for(i in 1:2){
  tempfname <- file.path(Pathcsv, paste0("boot_DIWwq", i-1,".csv"))
  tempdata <- fread(tempfname)
  tempdata <- process_data(tempdata, var[1], type[i+1])
  tempdata$layoffs <- factor(tempdata$layoffs, labels = lab[i])
  w_tr <- fread(file.path(Pathcsv, paste0("IW_trwq", i-1, ".csv")))
  w_untr <- fread(file.path(Pathcsv, paste0("IWunt_wq", i-1, ".csv")))
  w_tr$biw_hrs1 <- w_tr$biw_hrs1 * 100 / norm_factor_tr
  w_untr$biw_hrs1 <- w_untr$biw_hrs1 * 100 / norm_factor_untr
  mdata[[1]][outcome_flag == 1 & layoffs == lab[i],] <- mdata[[1]][outcome_flag == 1 & layoffs == lab[i],][w_tr[, .(biw_hrs1, y)], on = .(y), biw_treated := i.biw_hrs1]
  mdata[[1]][outcome_flag == 1 & layoffs == lab[i],] <- mdata[[1]][outcome_flag == 1 & layoffs == lab[i],][w_untr[, .(biw_hrs1, y)], on = .(y), biw_untreated := i.biw_hrs1]
  mdata[[1]][outcome_flag == 1 & layoffs == lab[i],] <- mdata[[1]][outcome_flag == 1 & layoffs == lab[i],][tempdata[, .(se, y)], on = .(y), se := i.se * 100 / norm_factor_untr]
  mdata[[1]][outcome_flag == 1 & layoffs == lab[i], diff_biw := biw_treated - biw_untreated]
}
rm(tempfname, tempdata)

#############---Plots --------------------
##-------------Figure 2 --------------------

panel_ac_plot <- list()
panel_df_plot <- list()

lbreaks <- list()
lbreaks[[1]] <- c(0, -250, -500, -750)
lbreaks[[2]] <- c(0, -0.2, -0.4, -0.6)
lbreaks[[3]] <- c(0.2, 0.1, 0, -0.1)
lbreaks[[4]] <- c(0, -5, -10, -15)
lbreaks[[5]] <- c(0, -0.02, -0.04, -0.06, -0.08)
lbreaks[[6]] <- c(0.06, 0.04, 0.02, 0, -0.02)

for (i in seq_along(titles)) {
  panel_ac_plot[[i]] <- plot_common(
    data = subset(alldata, outcome_flag == i), 
    title = paste0("(", tit[i], ") ", titles[i]),
    labels = c("Treated", "Untreated"), 
    line1 = "biw_hrs1_tr", 
    line2 = "biw_hrs1_untr",
    se1 = "se1",
    se2 = "se2",
    breaks = lbreaks[[i]],
    panela = TRUE)
}

for (i in seq_along(titles)) {
  panel_df_plot[[i]] <- plot_single(
    data = subset(merged_data, layoffs == "All" & outcome_flag == i), 
    title = paste0("(", tit[i + 3], ") ", titles[i]),
    line = "diff_biw", 
    se = "se",
    breaks = lbreaks[[3 + i]])
}

figure_3 <- list()
for(i in seq_along(titles)){
  combined_plot <- arrangeGrob(empty_plot, panel_ac_plot[[i]], empty_plot, panel_df_plot[[i]], empty_plot, 
                               ncol = 1, heights = c(0.1, 8.6, 0.2, 8.4, 0.7))
  figure_3[[i]] <- combined_plot
}

pdf("C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda\\figures\\Figure_2.pdf", width = 16, height = 10.67)
grid.arrange(grobs = figure_3, ncol = 3)
dev.off()

rm(lbreaks)

##-------------------Figure 3------------------

figure_4 <- list()
figure_4_panel <- list()

lbreaks <- list()
lbreaks[[1]] <-  c(0, -5, -10, -15)
lbreaks[[2]] <- c(0.04, 0, -0.04, -0.08)
lbreaks[[3]] <- c(0.08, 0.04, 0, -0.04)

for (i in seq_along(titles)) {
  figure_4_panel[[i]] <- plot_single(
    data = subset(merged_data, layoffs != "All" & outcome_flag == i), 
    title = paste0("(", tit[i], ") ", titles[i]),
    line = "diff_biw", 
    se = "se",
    breaks = lbreaks[[i]],
    facet = TRUE)
}

for(i in seq_along(titles)){
  combined_plot <- arrangeGrob(empty_plot, figure_4_panel[[i]], empty_plot, 
                               ncol = 1, heights = c(0.7, 9.5, 0.7))
  figure_4[[i]] <- combined_plot
}

pdf("C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda\\figures\\Figure_3.pdf", width = 16, height = 10.67)
grid.arrange(grobs = figure_4, ncol = 3)
dev.off()

rm(lbreaks)

##-------------------Figure 4------------------

figure_5 <- list()
figure_5_panel <- list()

lbreaks <- list()
lbreaks[[1]] <- c(0, -5, -10, -15, -20)
lbreaks[[2]] <- c(0, -0.05, -0.1, -0.15, -0.2)
lbreaks[[3]] <- c(0.06, 0.04, 0.02, 0, -0.02)

for (i in seq_along(titles)) {
  figure_5_panel[[i]] <- plot_single(
    data = subset(mdata[[i]], outcome_flag == i), 
    title = paste0("(", tit[i], ") ", titles[i]),
    line = "diff_biw", 
    se = "se",
    breaks = lbreaks[[i]],
    facet = TRUE) 
}

for(i in seq_along(titles)){
  combined_plot <- arrangeGrob(empty_plot, figure_5_panel[[i]], empty_plot, 
                               ncol = 1, heights = c(0.7, 9.5, 0.7))
  figure_5[[i]] <- combined_plot
}

pdf("C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda\\figures\\Figure_4.pdf", width = 16, height = 10.67)
grid.arrange(grobs = figure_5, ncol = 3)
dev.off()

rm(lbreaks)

##-------------------Figure 5------------------

oneplot <- list()
twoplots <- list()

lbreaks <- list()
lbreaks[[1]] <- c(0, -5, -10, -15)
lbreaks[[2]] <- c(0, -0.02, -0.04, -0.06, -0.08)
lbreaks[[3]] <- c(0.06, 0.04, 0.02, 0, -0.02)
lbreaks[[4]] <- c(0, -5, -10, -15)
lbreaks[[5]] <- c(0.4, 0, -0.04, -0.08)
lbreaks[[6]] <- c(0.08, 0.04, 0, -0.04)


for (i in seq_along(titles)) {
  
  oneplot[[i]] <- plot_diwsdid(
    data = subset(merged_data, layoffs == "All" & outcome_flag == i), 
    title = paste0("(", tit[i], ") ", titles[i]),
    labels = c('D-IW', 'SDiD'), 
    line1 = "diff_biw", 
    line2 = "yd",
    se1 = "se",
    se2 = "dif.sd",
    breaks = lbreaks[[i]],
    panela = FALSE)
  
  twoplots[[i]] <- plot_diwsdid(
    data = subset(merged_data, layoffs != "All" & outcome_flag == i), 
    title = paste0("(", tit[i + 3], ") ", titles[i]),
    labels = c('D-IW', 'SDiD'), 
    line1 = "diff_biw", 
    line2 = "yd",
    se1 = "se",
    se2 = "dif.sd",
    breaks = lbreaks[[3 + i]],
    facet = TRUE)
}

figure_6 <- list()
for(i in seq_along(titles)){
  combined_plot <- arrangeGrob(empty_plot, oneplot[[i]], empty_plot, twoplots[[i]], ncol = 1, heights = c(0.1, 8.6, 0.2, 9))
  figure_6[[i]] <- combined_plot
}

pdf("C:\\Users\\IDS79777052\\Dropbox\\FS_EPL_Cost_of_job_loss\\Replication files_0725-14408_FrancesconiSonedda\\figures\\Figure_5.pdf", width = 16, height = 10.67)
grid.arrange(grobs = figure_6, ncol = 3)
dev.off()

rm(lbreaks)




#install.packages(c('ggplot2', 'ggrepel', 'haven', 'dplyr', 'paletteer', 'gridExtra', 'here'))

library(ggplot2)
library(ggrepel)
library(haven) 
library(dplyr)
library(paletteer)
library(gridExtra)

# Define the reference folder
#setwd()
setwd("C:/Users/IDS79777052/Dropbox/FS_EPL_Cost_of_job_loss/Replication files_0725-14408_FrancesconiSonedda")

  
Root <- getwd()
Pathdata <- file.path(Root, "data")
Pathcsv <- file.path(Root, "csv")
Pathint <- file.path(Root, "intermediate_data")

countries <- c("Canada", "Germany", "Italy", "Denmark", "United Kingdom", 
               "Netherlands", "Austria", "Australia", "Greece", "Ireland", 
               "Norway", "France", "Sweden", "United States", "Spain", 
               "Belgium", "Finland")

plottitle <- c("Possibility of Reinstatement After Unfair Dismissal",
               "Strictness of regulation for hiring temprorary workers",
               "Relationship of Indexes in Panels (a) and (b), 2000-2012",
               "Share of well-matched workers")
ylabel <- c("Possibility reinstatement index", 
            "Strictness of regulation for hiring temprorary workers",
            "Strictness of regulation for hiring temprorary workers",
            "Share of well matched workers")

# Read and preprocess OECD_EPL_index.dta
df_epl_index <- read_dta(file.path(Pathdata, "OECD_EPL_index.dta"))

# Possibility of Reinstatement After Unfair Dismissal
data_plot1 <- df_epl_index %>%
  mutate(our_countries = ifelse(Country %in% countries[1:11], 1, 0)) %>%
  filter(Year > 2011 & Year < 2014 & our_countries == 1)

data_plot1 <- data_plot1 %>% mutate(high = factor(ifelse(Country == "Italy", 1, 0)))

plot_panel_a <- ggplot(data_plot1, 
                       aes(x = reorder(Country, -Item8), y = Item8, fill = factor(Year), 
                           alpha = high, colour = high)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("blue", "red")) +
  scale_colour_manual(values = c("darkblue", "darkred")) +
  scale_alpha_manual(values = c(0.4, 1)) + 
  labs(title = paste("(a)", plottitle[1]), 
       y = ylabel[1]) +
  theme_bw() +
  theme(
    plot.margin = margin(0.5, 0.5, 0.5, 0.5, "cm"),
    panel.background = element_blank(),
    panel.border = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.title = element_text(hjust = 0.5),
    legend.position = "right",
    legend.background = element_rect(color = "black", linewidth = 0.5, fill = "white"),
    legend.key.size = unit(0.2, "cm"),
    legend.title = element_blank(),
    axis.title.x = element_blank(),
    axis.line = element_line(color = "black"),
    axis.text.x = element_text(angle = 90, hjust = 1, face = c('plain', "bold", rep('plain', 8)))
  ) +
  guides(alpha = "none",
         colour = "none")

# Read and preprocess EPL_tempjobs.dta
df_epl_tempjobs <- read_dta(file.path(Pathdata, "EPL_tempjobs.dta"))

# Strictness of Temporary Workers' Hiring
data_plot2 <- df_epl_tempjobs %>%
  mutate(our_countries = ifelse(Country %in% countries, 1, 0)) %>%
  filter(Year > 2011 & Year < 2014 & our_countries == 1)

data_plot2 <- data_plot2 %>% mutate(high = factor(ifelse(Country == "Italy", 1, 0)))

plot_panel_b <- ggplot(data_plot2, 
                       aes(x = reorder(Country, -EPL_Tempjobs), y = EPL_Tempjobs, fill = factor(Year),
                           alpha = high, colour = high)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("blue", "red")) +
  scale_colour_manual(values = c("darkblue", "darkred")) +
  scale_alpha_manual(values = c(0.4, 1)) + 
  labs(title = paste("(b)", plottitle[2]), 
       y = ylabel[2]) +
  theme_bw() +
  theme(
    plot.margin = margin(0.5, 0.7, 0.5, 0.5, "cm"),
    panel.background = element_blank(),
    panel.border = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.title = element_text(hjust = 0.5),
    legend.position = "right",
    legend.background = element_rect(color = "black", linewidth = 0.5, fill = "white"),
    legend.key.size = unit(0.2, "cm"),
    legend.title = element_blank(),
    axis.title.x = element_blank(),
    axis.line = element_line(color = "black"),
    axis.text.x = element_text(angle = 90, hjust = 1, face = (c(rep('plain', 5), "bold", rep('plain', 10))))  
  ) +
  guides(alpha = "none",
         colour = "none")

# Merge datasets and filter
df_merged <- merge(df_epl_index, df_epl_tempjobs, by = c("Country", "Year")) %>%
  mutate(our_countries = ifelse(Country %in% countries, 1, 0)) %>%
  filter(our_countries == 1, Year > 1999 & Year < 2013)

# Plot scatter with linear fit and annotations

df_merged <- df_merged %>% mutate(
  highlight = case_when(
    Country == "France" & Year == 2012 ~ "FRA 2012",
    Country == "Italy" & Year == 2012 ~ "ITA 2012",
    Country == "United Kingdom" & Year == 2012 ~ "UK 2012",
    Country == "United States" & Year == 2012 ~ "US 2012",
    Country == "Germany" & Year == 2012 ~ "GER 2012",
    TRUE ~ ""
  )
)
df_merged <- df_merged %>% mutate(nx = ifelse(Item8 == 2 | Item8 == 6, -0.3, 0.3),
                                  ny = case_when(
                                    EPL_Tempjobs == 0.375 ~ 0.1,
                                    EPL_Tempjobs == 1 ~ -0.2,
                                    EPL_Tempjobs == 2 ~ 0.3,
                                    EPL_Tempjobs == 3.125 ~ 0.4,
                                    TRUE ~ 0.2
                                  )) 

cols <- c("ITA 2012" = "red", "FRA 2012"  = "blue", "GER 2012" = "darkgreen", "UK 2012" = "orange",  "US 2012" = "maroon")

plot_panel_c <- ggplot(df_merged, aes(x = Item8, y = EPL_Tempjobs)) +
  geom_smooth(aes(color = "Fitted Values 2000-2012", fill = "95% Confidence Interval"),
              method = "lm", formula = y ~ x, se = TRUE, level = 0.95, alpha = 0.5) +
  geom_point(aes(color = highlight, fill = highlight), shape = 21, size = 3) +
  geom_text_repel(
    aes(label = highlight, colour = factor(highlight)),
    size = 5,
    max.overlaps = 1000,
    show.legend = FALSE,
    nudge_x = df_merged$nx,
    nudge_y = df_merged$ny,
    segment.linetype = 1,
    arrow = arrow(length = unit(0.2, "cm")),
    seed = 123
  ) +
  scale_fill_manual(NULL, values = c("95% Confidence Interval" = "gray70", cols),
                    breaks = c("95% Confidence Interval")) +
  scale_color_manual(NULL, values = c("Fitted Values 2000-2012" = "darkblue", cols),
                     breaks = c("Fitted Values 2000-2012")) +
  guides(
    color = guide_legend(override.aes = list(fill = NA, size = 2), order = 2),
    fill = guide_legend(override.aes = list(color = NA), order = 1)
  ) +
  labs(x = ylabel[1], 
       y = ylabel[3],
       title = paste("(c)", plottitle[3])) + 
  theme_bw() +
  theme(
    plot.margin = margin(0.5, 0.5, 0.5, 0.5, "cm"),
    panel.background = element_blank(),
    panel.border = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.title = element_text(hjust = 0.5),
    legend.position = "top",
    axis.title = element_text(size = 12),
    axis.line = element_line(color = "black"),
    legend.box.background = element_rect(color="black"),
    legend.box.margin = margin(0.2, 0.1, 0.1, 0.1)
  )

# Read and preprocess OECD_wellmatched.dta
df_wellmatched <- read_dta(file.path(Pathdata, "OECD_wellmatched.dta"))
countlist <- c("Germany", "Italy", "Denmark", "United Kingdom", 
               "Netherlands", "Austria",  "Greece", "Ireland", 
               "Norway", "France", "Sweden", "Spain", 
               "Belgium", "Finland")

df_wellmatched <- df_wellmatched %>%
  mutate(our_countries = ifelse(country %in% countlist, 1, 0)) %>%
  filter(our_countries == 1, var == "WELLM", sex == "T") %>%
  mutate(value = value / 100)

unique(df_wellmatched %>% filter(country %in% countlist) %>% select(country))

# Time series plot for well-matched workers

# Define highlighted countries and their colors
highlighted_countries <- c("Germany", "Austria", "France", "United Kingdom", "Italy", "United States", "Norway")
highlight_colors <- c("Germany" = "darkgreen", "Austria" = "darkblue", "France" = "blue",
                      "United Kingdom" = "orange", "Italy" = "red2", "Norway" = "purple")

# Create a highlight column in the dataframe
df_wellmatched<- df_wellmatched %>% mutate(highlight = ifelse(country %in% highlighted_countries, 1, 0))

# Filter for the last year of each country for labeling
df_labels <- df_wellmatched %>% filter(highlight == 1) %>% 
  group_by(country) %>% 
  filter(year == max(year))

# Add a line_size column to control line thickness
df_wellmatched <- df_wellmatched %>%
  mutate(line_size = ifelse(country == "Italy", 1.5, 0.8))

# Filter for the last year of each country for labeling
df_labels <- df_wellmatched %>% filter(highlight == 1) %>% 
  group_by(country) %>% 
  filter(year == max(year))

# Plot the data
plot_panel_d <- ggplot(df_wellmatched %>% filter(highlight == 1), 
                       aes(x = year, y = value, group = factor(country))) +
  geom_line(
    data = df_wellmatched %>% filter(highlight == 0),
    color = "grey75",
    size = .7,
    alpha = .8
  ) +
  geom_line(aes(color = country, size = line_size)) +  # Use dynamic size
  scale_size_identity() +  # Accept size values as-is from data
  scale_y_continuous(limits = c(0.55, 0.75), breaks = seq(0.55, 0.75, by = 0.05)) +
  scale_x_continuous(limits = c(2003, 2015), breaks = seq(2003, 2013, by = 1), 
                     expand = c(0.005, 0)) +
  geom_vline(xintercept = 2012, linetype = "longdash", color = "red") +
  labs(y = ylabel[4],
       title = paste("(d)", plottitle[4])) +
  scale_color_manual(values = highlight_colors) + 
  geom_text_repel(data = df_labels,
                  aes(color = country, label = country),
                  max.overlaps = 1000,
                  xlim = c(2013.02, NA),
                  hjust = 0,
                  vjust = 0.5,
                  nudge_y = 0,  
                  segment.size = .7,
                  segment.alpha = .5,
                  segment.linetype = "dotted"
  ) +
  theme_bw() +
  theme(
    plot.margin = margin(0.5, 0.5, 1, 0.1, "cm"),
    panel.background = element_blank(),
    panel.border = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    axis.title = element_text(size = 12),
    axis.line = element_line(color = "black"),
    axis.title.x = element_blank()
  )

pdf("figures/Figure_1.pdf", width = 12, height = 10)
grid.arrange(plot_panel_a, plot_panel_b, plot_panel_c, plot_panel_d, ncol = 2)
dev.off()








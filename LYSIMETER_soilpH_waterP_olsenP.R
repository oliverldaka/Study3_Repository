
# Askov Lysimeter---- 16/10/2025
# Oliver

-----------------------------------------------------------------------------------------------------------------

# Libraries----
require(dplyr)
require(tidyverse)
require(broom)
require(lubridate)
require(hms)
require(ggplot2)
require(scales)
require(readxl)
require(emmeans)
require(lme4)
require(lmerTest)
require(MuMIn)
require(sjmisc)
library(caTools)
library(patchwork)
#library(flextable)
library(officer)
library(openxlsx)
library(writexl)
library(pbkrtest)

-----------------------------------------------------------------------------------------------------------------

# Directory----

wd.oliver <- "C:/Users/au757869/OneDrive/Aarhus University/Data_Analysis"

wd.p = "C:/Users/au757869/OneDrive/Aarhus University/Data_Analysis/lab"

wd.figures = "C:/Users/au757869/OneDrive/Aarhus University/Data_Analysis/Figures"

wd.data = "C:/Users/au757869/OneDrive/Aarhus University/Data_Analysis"

setwd(wd.oliver)
setwd("C:/Users/au757869/OneDrive/Aarhus University/Data_Analysis")

-----------------------------------------------------------------------------------------------------------------

# (1) Soil pH, Pw, Olsen P ----

soildata <- read.csv("askov_25D.csv", sep = ";", header = TRUE, dec = ",")
soildata <- read.csv("askov_25D.csv", sep = ";", header = TRUE, dec = ",",
                     stringsAsFactors = FALSE)


str(soildata)
head(soildata)
tail(soildata)

soildata <- soildata %>%
  mutate(
    year = as.factor(year),
    depth = factor(depth, 
                   levels = c("0-10 cm", "10-25 cm", "25-50 cm", "50-100 cm"),
                   ordered = TRUE),
    treatment_name = as.factor(treatment_name)
  )

str(soildata)


# Summary stats (mean ± SE) ----

soil_summary <- soildata %>%
  group_by(year, depth, treatment_name) %>%
  summarise(
    ph_mean = mean(ph.cacl2., na.rm = TRUE),
    ph_se = sd(ph.cacl2., na.rm = TRUE) / sqrt(n()),
    pwater_mean = mean(p_water_mg_p.kg, na.rm = TRUE),
    pwater_se = sd(p_water_mg_p.kg, na.rm = TRUE) / sqrt(n()),
    olsen_mean = mean(olsen_p_mg_p.kg, na.rm = TRUE),
    olsen_se = sd(olsen_p_mg_p.kg, na.rm = TRUE) / sqrt(n())
  ) %>%
  ungroup()


# Sort
soil_summary <- soil_summary %>%
  mutate(depth = factor(depth,
                        levels = c( "50-100 cm", "25-50 cm", "10-25 cm", "0-10 cm" ),
                        ordered = TRUE)) %>%
  arrange(year, treatment_name, depth)


treatment_colors <- c("0P" = "#007191", "90-P biokul-piller" = "#62c8d3","90-P biokul-pulver" = "#f47a00","90P-min" = "#d31f11")

# Visualization ----

# (a)Soil pH ----

plot_ph <- ggplot(soil_summary, aes(x = ph_mean, y = depth, color = treatment_name)) +
  geom_point(size = 2) +
  geom_path(aes(group = interaction(treatment_name, year)), linewidth = 0.8) +
  geom_errorbarh(aes(xmin = ph_mean - ph_se, xmax = ph_mean + ph_se), height = 0.1) +
  facet_wrap(~ year, ncol = 2, scales = "free_x") +
    scale_x_continuous(
    breaks = c(5.5, 5.75, 6.0, 6.25, 6.5, 6.75, 7.0, 7.25, 7.5),
    limits = c(5.5, 7.5),
    labels = scales::number_format(accuracy = 0.1)) +
  scale_color_manual(values = treatment_colors) +
  theme_bw(base_size = 13) +
  labs(x = "pH", y = "Soil depth (cm)", color = "Treatment") +
  theme(
    legend.position = "right",
    legend.direction = "vertical",
    strip.background = element_rect(fill = "white", color = NA),
    strip.text = element_text(size = 12),
    panel.spacing = unit(1, "lines")
  ) +
 
   ggtitle(expression("A. Soil pH (1:" * 2.5 * " 0.01M CaCl" [2] * ")"))

# (b) Water-extractable P ----

plot_pwater <- ggplot(soil_summary, aes(x = pwater_mean, y = depth, color = treatment_name)) +
  geom_point(size = 2) +
  geom_path(aes(group = interaction(treatment_name, year)), linewidth = 0.8) +
  geom_errorbarh(aes(xmin = pwater_mean - pwater_se, xmax = pwater_mean + pwater_se), height = 0.1) +
  facet_wrap(~ year, ncol = 2, scales = "free_x") +
  scale_x_continuous(
    breaks = c(5.0, 10.0, 15.0, 20.0),
    limits = c(0.0, 20.0),
  
    labels = scales::number_format(accuracy = 0.1)) +
  scale_color_manual(values = treatment_colors) +
  theme_bw(base_size = 13) +
  labs(x = "mg P/kg soil", y = "Soil depth (cm)", color = "Treatment") +
  theme(
    legend.position = "right",
    legend.direction = "vertical",
    strip.background = element_rect(fill = "white", color = NA),
    strip.text = element_text(size = 12),
    panel.spacing = unit(1, "lines")
  ) +
  ggtitle("B. Water-extractable soil P")

# (c)Soil Olsen P ----

plot_olsen <- ggplot(soil_summary, aes(x = olsen_mean, y = depth, color = treatment_name)) +
  geom_point(size = 2) +
  geom_path(aes(group = interaction(treatment_name, year)), linewidth = 0.8) +
  geom_errorbarh(aes(xmin = olsen_mean - olsen_se, xmax = olsen_mean + olsen_se), height = 0.1) +
  facet_wrap(~ year, ncol = 2, scales = "free_x") +
  scale_x_continuous(
    breaks = c(10.0, 20.0, 30.0, 40.0, 50.0),
    limits = c(5.0, 60.0),
    labels = scales::number_format(accuracy = 0.1)) +
  scale_color_manual(values = treatment_colors) +
  theme_bw(base_size = 13) +
  labs(x = "mg P/kg soil", y = "Soil depth (cm)", color = "Treatment") +
  theme(
    legend.position = "right",
    legend.direction = "vertical",
    strip.background = element_rect(fill = "white", color = NA),
    strip.text = element_text(size = 12),
    panel.spacing = unit(1, "lines")
  ) +
  ggtitle("C. Olsen P")

# Combined plots ----

all_plot <- plot_ph / plot_pwater / plot_olsen +
  plot_layout(ncol = 1, heights = c(1, 1, 1), guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10),
    legend.key.height = unit(1, "cm")
  )

all_plot

setwd(wd.figures)
ggsave(filename = "Soil_P_pH_profiles.png", plot = all_plot, width = 18, height = 25, dpi = 800, units = "cm")

# Summary Statistics

soil_summary <- soil_summary %>% mutate(ph = sprintf("%.2f ± %.2f", 
                                                     ph_mean, ph_se), p_water = sprintf("%.2f ± %.2f", pwater_mean, pwater_se), 
                                        olsen_p = sprintf("%.2f ± %.2f", olsen_mean, olsen_se)) %>% 
  select(year, depth, treatment_name, ph, p_water, olsen_p)


soil_comparison <- soil_summary %>%
  mutate(
    depth = factor(depth, levels = c("0-10 cm", "10-25 cm", "25-50 cm", "50-100 cm")),
    treatment_name = factor(treatment_name, levels = c("0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min"))
  ) %>%
  arrange(depth, treatment_name) %>%
  pivot_wider(
    names_from = year,
    values_from = c(ph, p_water, olsen_p),
    names_glue = "{.value}_Year_{year}"
  )
soil_comparison

write_xlsx(soil_comparison, path = file.path(wd.figures, "soil_summary_comparison1.xlsx"))


# Linear Mixed Effects Models ----


data_y1 <- soildata %>% filter(year == "Year-1")
data_y2 <- soildata %>% filter(year == "Year-2")

#Soil pH ---

# Year-1
model_ph_y1 <- lmer(ph.cacl2. ~ treatment_name + depth + (1|block), data = data_y1)
summary(model_ph_y1)
anova(model_ph_y1, type = 3)

# Pairwise comparisons of treatments at each depth
emmeans(model_ph_y1, pairwise ~ treatment_name | depth)


# Year-2
model_ph_y2 <- lmer(ph.cacl2. ~ treatment_name + depth + (1|block), data = data_y2)
summary(model_ph_y2)
anova(model_ph_y2, type = 3)

# Pairwise comparisons of treatments at each depth
emmeans(model_ph_y2, pairwise ~ treatment_name | depth)

#Water-extractable P ---

# Year-1
model_pwater_y1 <- lmer(p_water_mg_p.kg ~ treatment_name * depth + (1|block), data = data_y1)
summary(model_pwater_y1)
anova(model_pwater_y1, type = 3)

# Pairwise comparisons of treatments at each depth
emmeans(model_pwater_y1, pairwise ~ treatment_name | depth)

# Year-2
model_pwater_y2 <- lmer(p_water_mg_p.kg ~ treatment_name * depth + (1|block), data = data_y2)
summary(model_pwater_y2)
anova(model_pwater_y2, type = 3)

# Pairwise comparisons of treatments at each depth
emmeans(model_pwater_y2, pairwise ~ treatment_name | depth)

# Olsen P ---

# Year-1
model_olsen_y1 <- lmer(olsen_p_mg_p.kg ~ treatment_name * depth + (1|block), data = data_y1)
summary(model_olsen_y1)
anova(model_olsen_y1, type = 3)

# Pairwise comparisons of treatments at each depth
emmeans(model_olsen_y1, pairwise ~ treatment_name | depth)

# Year-2
model_olsen_y2 <- lmer(olsen_p_mg_p.kg ~ treatment_name * depth + (1|block), data = data_y2)
summary(model_olsen_y2)
anova(model_olsen_y2, type = 3)

# Pairwise comparisons of treatments at each depth
emmeans(model_olsen_y2, pairwise ~ treatment_name | depth)

-----------------------------------------------------------------------------------------------------------------

# (2) Biomass and P Uptake ----

setwd(wd.oliver)

harvestdata <- read.csv("DM_Askov.csv", sep = ";", header = TRUE, dec = ",")

str(harvestdata)
head(harvestdata)
tail(harvestdata)

harvestdata <- harvestdata %>%
  mutate(
    Year = factor(Year, levels = c("Year-1","Year-2")),
    treatment_name = factor(treatment_name),
    block = factor(block)
  )


# Summary stats (mean ± SE) ----
summary_harvest <- harvestdata %>%
  group_by(Year, treatment_name) %>%
  summarise(
    n = n(),
    dm_mean = mean(DM.yield_ton.ha, na.rm = TRUE),
    dm_se   = sd(DM.yield_ton.ha, na.rm = TRUE) / sqrt(n),
    p_mean  = mean(P_uptake_harvest_kg.ha, na.rm = TRUE),
    p_se    = sd(P_uptake_harvest_kg.ha, na.rm = TRUE) / sqrt(n),
    .groups = "drop"
  )
summary_harvest

write.csv(summary_harvest, file = file.path(wd.figures, "harvest_summary.csv"), row.names = FALSE)
openxlsx::write.xlsx(summary_harvest, file = file.path(wd.figures, "harvest_summary.xlsx"))


# Visualization ----

treatment_colors <- c("0P" = "#007191", "90-P biokul-piller" = "#62c8d3","90-P biokul-pulver" = "#f47a00","90P-min" = "#d31f11")


# (a) DM yield ----

plot_dm <- ggplot(summary_harvest, aes(x = treatment_name, y = dm_mean, fill = treatment_name)) +
  geom_col(width = 0.7, color = "black") +
  geom_errorbar(aes(ymin = dm_mean - dm_se, ymax = dm_mean + dm_se), width = 0.2) +
  facet_wrap(~ Year, ncol = 2, scales = "fixed") +
  scale_fill_manual(values = treatment_colors) +
  theme_bw(base_size = 13) +
  labs(x = "", y = "DM yield (ton/ha)", fill = "Treatment") +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    strip.background = element_rect(fill = "white", color = NA),
    strip.text = element_text(size = 10),
    axis.text.x = element_text(angle = 35, hjust = 1),
    axis.ticks.x = element_blank(),
    panel.spacing = unit(1, "lines")
  ) +
  ggtitle("A. Dry matter yield at harvest")

# (b) P uptake ----
plot_puptake <- ggplot(summary_harvest, aes(x = treatment_name, y = p_mean, fill = treatment_name)) +
  geom_col(width = 0.7, color = "black") +
  geom_errorbar(aes(ymin = p_mean - p_se, ymax = p_mean + p_se), width = 0.2) +
  facet_wrap(~ Year, ncol = 2, scales = "fixed") +
  scale_fill_manual(values = treatment_colors) +
  theme_bw(base_size = 13) +
  labs(x = "", y = "P uptake at Harvest (kg/ha)", fill = "Treatment") +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    strip.background = element_rect(fill = "white", color = NA),
    strip.text = element_text(size = 10),
    axis.text.x = element_text(angle = 35, hjust = 1),
    axis.ticks.x = element_blank(),
    panel.spacing = unit(1, "lines")
  ) +
  ggtitle("B. P uptake at harvest")

# Combined plots

harvest_plot <- plot_dm / plot_puptake +
  plot_layout(ncol = 1, heights = c(1, 1), guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    legend.key.height = unit(0.3, "cm")
  )

harvest_plot

setwd(wd.figures)
ggsave(filename = "Harvest_DM_P_uptake_profiles.png",plot = harvest_plot, width = 18, height = 25, dpi = 800, units = "cm")


# Visualization 2 Annotations ----

treatment_colors <- c("0P" = "#007191", "90-P biokul-piller" = "#62c8d3","90-P biokul-pulver" = "#f47a00","90P-min" = "#d31f11")


# Annotations
letters_dm <- data.frame(
  Year = rep(c("Year-1", "Year-2"), each = 4),
  treatment_name = rep(c("0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min"), 2),
  label = c("a", "a", "a", "a", "a", "a", "a", "a"),
  y_position = c(25, 27, 25, 25, 22, 22, 22, 21)
)

letters_p <- data.frame(
  Year = rep(c("Year-1", "Year-2"), each = 4),
  treatment_name = rep(c("0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min"), 2),
  label = c("a", "a", "a", "a", "a", "a", "a", "a"),
  y_position = c(40, 47, 42, 45, 37, 37, 35, 35)
)

# (a) DM yield ----

plot_dm <- ggplot(summary_harvest, aes(x = treatment_name, y = dm_mean, fill = treatment_name)) +
  geom_col(width = 0.7, color = "black") +
  geom_errorbar(aes(ymin = dm_mean - dm_se, ymax = dm_mean + dm_se), width = 0.2) +
  geom_text(
    data = letters_dm,
    aes(y = y_position, label = label),
    vjust = 0, size = 4, fontface = "bold"
  ) +
  facet_wrap(~ Year, ncol = 2, scales = "fixed") +
  scale_fill_manual(values = treatment_colors) +
  scale_y_continuous(limits = c(0, 35)) +
  theme_bw(base_size = 13) +
  labs(x = "", y = "DM yield (ton/ha)", fill = "Treatment") +
  ggtitle("A. Dry matter yield at harvest") +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    strip.background = element_rect(fill = "white", color = NA),
    strip.text = element_text(size = 10),
    axis.text.x = element_text(angle = 35, hjust = 1),
    axis.ticks.x = element_blank(),
    panel.spacing = unit(1, "lines")
  )

# (b) P uptake ----

plot_puptake <- ggplot(summary_harvest, aes(x = treatment_name, y = p_mean, fill = treatment_name)) +
  geom_col(width = 0.7, color = "black") +
  geom_errorbar(aes(ymin = p_mean - p_se, ymax = p_mean + p_se), width = 0.2) +
  geom_text(
    data = letters_p,
    aes(y = y_position, label = label),
    vjust = 0, size = 4, fontface = "bold"
  ) +
  facet_wrap(~ Year, ncol = 2, scales = "fixed") +
  scale_fill_manual(values = treatment_colors) +
  scale_y_continuous(limits = c(0, 55)) +
  theme_bw(base_size = 13) +
  labs(x = "", y = "P uptake at harvest (kg/ha)", fill = "Treatment") +
  ggtitle("B. P uptake at harvest") +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    strip.background = element_rect(fill = "white", color = NA),
    strip.text = element_text(size = 10),
    axis.text.x = element_text(angle = 35, hjust = 1),
    axis.ticks.x = element_blank(),
    panel.spacing = unit(1, "lines")
  )


# Combine plots----

harvest_plotan <- plot_dm / plot_puptake +
  plot_layout(ncol = 1, heights = c(1, 1), guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    legend.key.height = unit(0.3, "cm")
  )

harvest_plotan


setwd(wd.figures) 
ggsave(filename = "Harvest_DM_P_uptake_profiles_annotated.png",plot = harvest_plotan,
                         width = 18, height = 25, dpi = 800, units = "cm")


# Linear Mixed Effects----

data_y1 <- harvestdata %>% filter(Year == "Year-1")
data_y2 <- harvestdata %>% filter(Year == "Year-2")


# Dry Matter Yield (DM) ----


# Year-1
model_dm_y1 <- lmer(DM.yield_ton.ha ~ treatment_name + (1|block), data = data_y1)
summary(model_dm_y1)
anova(model_dm_y1, type = 3)

plot(residuals(model_dm_y1) ~ fitted(model_dm_y1))
qqnorm(residuals(model_dm_y1)); qqline(residuals(model_dm_y1))

# Pairwise comparisons of treatments
emmeans(model_dm_y1, pairwise ~ treatment_name, adjust = "tukey")

# Year-2
model_dm_y2 <- lmer(DM.yield_ton.ha ~ treatment_name + (1|block), data = data_y2)
summary(model_dm_y2)
anova(model_dm_y2, type = 3)

plot(residuals(model_dm_y2) ~ fitted(model_dm_y2))
qqnorm(residuals(model_dm_y2)); qqline(residuals(model_dm_y2))

# Pairwise comparisons of treatments
emmeans(model_dm_y2, pairwise ~ treatment_name, adjust = "tukey")


# P Uptake ----


# Year-1
model_p_y1 <- lmer(P_uptake_harvest_kg.ha ~ treatment_name + (1|block), data = data_y1)
summary(model_p_y1)
anova(model_p_y1, type = 3)

plot(residuals(model_p_y1) ~ fitted(model_p_y1))
qqnorm(residuals(model_p_y1)); qqline(residuals(model_p_y1))

# Pairwise comparisons of treatments
emmeans(model_p_y1, pairwise ~ treatment_name, adjust = "tukey")

# Year-2
model_p_y2 <- lmer(P_uptake_harvest_kg.ha ~ treatment_name + (1|block), data = data_y2)
summary(model_p_y2)
anova(model_p_y2, type = 3)

plot(residuals(model_p_y2) ~ fitted(model_p_y2))
qqnorm(residuals(model_p_y2)); qqline(residuals(model_p_y2))

# Pairwise comparisons of treatments
emmeans(model_p_y2, pairwise ~ treatment_name, adjust = "tukey")

-----------------------------------------------------------------------------------------------------------------

# (3) Cummulative P Lysimeter ----

setwd(wd.oliver)

cumpdata <- read.csv("CumP_Askov.csv", sep = ";", header = TRUE, dec = ",")
cumpdata$Date_sampling <- as.Date(cumpdata$Date_sampling, format = "%d/%m/%Y")

str(cumpdata)
head(cumpdata)
tail(cumpdata)



cump_summary <- cumpdata %>%
  mutate( treatment_name = factor(
      treatment_name,
      levels = c("0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min")
    )
  ) %>%
  group_by(treatment_name) %>%
  filter(Date_sampling == max(Date_sampling, na.rm = TRUE)) %>%
  summarise(
    mean_totalP = mean(Cumulated.total.P_kg.ha, na.rm = TRUE),
    se_totalP   = sd(Cumulated.total.P_kg.ha, na.rm = TRUE) / sqrt(n()),
    mean_DRP    = mean(Cumulated.DRP_kg.ha, na.rm = TRUE),
    se_DRP      = sd(Cumulated.DRP_kg.ha, na.rm = TRUE) / sqrt(n())
  ) %>%
  ungroup()

cump_summary

# Date check
max(cumpdata$Date_sampling, na.rm = TRUE)



# Cumulative Plot ----

treatment_colors <- c("0P" = "#007191","90-P biokul-piller" = "#62c8d3","90-P biokul-pulver" = "#f47a00","90P-min" = "#d31f11")

annotations <- data.frame( P_type = rep(c("DRP", "Total P"), each = 4),
      treatment_name = factor(c("0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min",
                                "0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min"),
                       levels = c("0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min")),
                       label = c("a", "b", "a", "a",  # DRP
                                 "a", "b", "a", "a"), # Total P
                      y_pos = c(0.70, 0.53, 0.70, 0.71,   # DRP
                                0.75, 0.57, 0.75, 0.75)   # Total P
)

plot_cumul_P <-
  cumpdata %>%
  mutate(treatment_name = factor(treatment_name,
    levels = c("0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min")
  )
  ) %>%
  group_by(treatment_name) %>%
  filter(Date_sampling == max(Date_sampling, na.rm = TRUE)) %>%
  summarise(
    mean_totalP = mean(Cumulated.total.P_kg.ha, na.rm = TRUE),
    se_totalP   = sd(Cumulated.total.P_kg.ha, na.rm = TRUE) / sqrt(n()),
    mean_DRP    = mean(Cumulated.DRP_kg.ha, na.rm = TRUE),
    se_DRP      = sd(Cumulated.DRP_kg.ha, na.rm = TRUE) / sqrt(n())
  ) %>%
  pivot_longer(
    cols = starts_with("mean_"),
    names_to = "P_type",
    values_to = "mean_value"
  ) %>%
  mutate(
    P_type = recode(P_type,
                    "mean_totalP" = "Total P",
                    "mean_DRP" = "DRP")
  ) %>%
  ggplot(aes(x = P_type,
             y = mean_value,
             fill = treatment_name)) +
  geom_col(position = position_dodge(0.9),
           color = "black",
           width = 0.7) +
  geom_errorbar(aes(
    ymin = mean_value - ifelse(P_type == "Total P", se_totalP, se_DRP),
    ymax = mean_value + ifelse(P_type == "Total P", se_totalP, se_DRP),
    group = treatment_name
  ),
  width = 0.25,
  position = position_dodge(0.9)) +
  geom_vline(xintercept = 1.5, linetype = "dashed", color = "grey45", linewidth = 0.8) +
  # Add annotations
  geom_text(data = annotations,
            aes(x = P_type, y = y_pos, label = label, group = treatment_name),
            position = position_dodge(0.9),
            size = 6,
            color = "black") +
  scale_fill_manual(values = treatment_colors) +
  labs(
    x = "P Fraction",
    y = expression(paste("Cumulative P loss (kg ", ha^-1, ")")),
    fill = "Treatment"
  ) +
  theme_bw(base_size = 15) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 13, color = "black"),
    axis.text.y = element_text(size = 13, color = "black"),
    axis.title = element_text(size = 15),
    strip.text = element_text(size = 15, face = "bold")
  )

plot_cumul_P

setwd(wd.figures)
ggsave(filename = "Cumul_P.png", plot = plot_cumul_P, width = 20, height = 25, dpi = 800, units = "cm")



#Time Series Cum P loss ----

plot_timeseries_P <-
  cumpdata %>%
  mutate(
    Date_sampling = as.Date(Date_sampling, format = "%d/%m/%Y"),
    treatment_name = factor(
      treatment_name,
      levels = c("0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min")
    )
  ) %>%
  group_by(treatment_name, Date_sampling) %>%
  summarise(
    mean_totalP = mean(Cumulated.total.P_kg.ha, na.rm = TRUE),
    se_totalP   = sd(Cumulated.total.P_kg.ha, na.rm = TRUE) / sqrt(n()),
    mean_DRP    = mean(Cumulated.DRP_kg.ha, na.rm = TRUE),
    se_DRP      = sd(Cumulated.DRP_kg.ha, na.rm = TRUE) / sqrt(n())
  ) %>%
  pivot_longer(cols = starts_with("mean_"),
               names_to = "P_type",
               values_to = "mean_value") %>%
  mutate(
    P_type = recode(P_type,
                    "mean_totalP" = "Total P",
                    "mean_DRP" = "DRP")
  ) %>%
  ggplot(aes(
    x = Date_sampling,
    y = mean_value,
    color = treatment_name,
    group = treatment_name
  )) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  facet_wrap(~P_type, scales = "fixed", ncol = 1) +
  scale_color_manual(values = treatment_colors) +
  labs(
    x = "Sampling Date",
    y = expression(paste("Cumulative P loss (kg ", ha^-1, ")")),
    color = "Treatment"
  ) +
  theme_bw(base_size = 15) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 13),
    axis.text.y = element_text(size = 13),
    axis.title = element_text(size = 15),
    strip.text = element_text(size = 15, face = "bold")
  )

plot_timeseries_P

setwd(wd.figures)
ggsave(filename = "Time_Series_P_Loss.png", plot = plot_timeseries_P, width = 20, height = 25, dpi = 800, units = "cm")


# Time Series Cum P loss with error bars ----

setwd(wd.oliver)
cumpdata <- read.csv("CumP_Askov.csv", sep = ";", header = TRUE, dec = ",")
cumpdata$Date_sampling <- as.Date(cumpdata$Date_sampling, format = "%d/%m/%Y")

treatment_colors <- c( "0P" = "#007191", "90-P biokul-piller" = "#62c8d3","90-P biokul-pulver" = "#f47a00","90P-min" = "#d31f11")

# Summary mean and SE 

cump_summary_timeseries <- cumpdata %>%
  mutate(treatment_name = factor(
    treatment_name,
    levels = c("0P", "90-P biokul-piller", "90-P biokul-pulver", "90P-min")
  )
  ) %>%
  group_by(treatment_name, Date_sampling) %>%
  summarise(
    mean_totalP = mean(Cumulated.total.P_kg.ha, na.rm = TRUE),
    se_totalP   = sd(Cumulated.total.P_kg.ha, na.rm = TRUE) / sqrt(n()),
    mean_DRP    = mean(Cumulated.DRP_kg.ha, na.rm = TRUE),
    se_DRP      = sd(Cumulated.DRP_kg.ha, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(mean_totalP, mean_DRP, se_totalP, se_DRP),
    names_to = c(".value", "P_type"),
    names_pattern = "(mean|se)_(.*)"
  ) %>%
  mutate(
    P_type = recode(P_type,
                    "totalP" = "Total P",
                    "DRP" = "DRP")
  )

# Plot
plot_timeseries_P <- ggplot(cump_summary_timeseries,
                            aes(x = Date_sampling,
                                y = mean,
                                color = treatment_name,
                                group = treatment_name)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  geom_errorbar(aes(
    ymin = mean - se,
    ymax = mean + se
  ),
  width = 0.5) +
  facet_wrap(~P_type, scales = "fixed", ncol = 1) +
  scale_color_manual(values = treatment_colors) +
  labs(
    x = "Sampling Date",
    y = expression(paste("Cumulative P loss (kg ", ha^-1, ")")),
    color = "Treatment"
  ) +
  theme_bw(base_size = 15) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 13),
    axis.text.y = element_text(size = 13),
    axis.title = element_text(size = 15),
    strip.text = element_text(size = 15, face = "bold")
  )


plot_timeseries_P


setwd(wd.figures)
ggsave(filename = "Time_Series_P_Loss1.png", plot = plot_timeseries_P, width = 20, height = 25, dpi = 800, units = "cm")



# Linear Mixed Effects Models ----

setwd(wd.oliver)

cumpdata <- read.csv("CumP_Askov.csv", sep = ";", header = TRUE, dec = ",")

str(cumpdata)

names(cumpdata)

cumpdata <- cumpdata %>%
  rename(
    DRP = Dissolved.reactive.P..DRP...mg.L,
    TotalP = Total.P..TP...mg.L,
    TreatmentName = treatment_name,
    Date = Date_sampling,
    Block = block
  )


# Convert to factor

cumpdata$TreatmentName <- as.factor(cumpdata$TreatmentName)
cumpdata$Date <- as.factor(cumpdata$Date)
cumpdata$Block <- as.factor(cumpdata$Block)

str(cumpdata)


# DRP----

mdrp <- lmer(DRP ~ TreatmentName + (1|Date) + (1|Block), data = cumpdata, REML = FALSE)
summary(mdrp)
anova(mdrp)
# Pairwise comparisons of treatments
emmeans(mdrp, pairwise ~ TreatmentName, adjust = "tukey")

# Total P----

mtotalp <- lmer(TotalP ~ TreatmentName + (1|Date) + (1|Block), data = cumpdata, REML = FALSE)

summary(mtotalp)
anova(mtotalp)

emmeans(mtotalp, pairwise ~ TreatmentName, adjust = "tukey")

#Residuals

par(mfrow=c(1,2))
plot(resid(mdrp), main="Residuals DRP")
plot(resid(mtotalp), main="Residuals Total P")

------------------------------------------------------------------------------------------------------------

# (4)Climate Data - Askov ----


data.climate.askov <- read.csv("weather_askov.csv", sep = ";", header = TRUE, dec = ",")
str(data.climate.askov)
head(data.climate.askov)
tail(data.climate.askov)


# Summary Statistics ----

summary_monthly <- summary_stats %>%
  group_by(month) %>%
  summarise(
    avg_temp = mean(avg_temp, na.rm = TRUE),
    se_temp = sqrt(sum(se_temp^2)/n()),
    min_temp = min(min_temp, na.rm = TRUE),
    max_temp = max(max_temp, na.rm = TRUE),
    total_prcp = mean(total_prcp, na.rm = TRUE),
    se_prcp = sqrt(sum(se_prcp^2)/n())
  ) %>%
  ungroup() %>%
  mutate(month_num = as.numeric(month))

summary_monthly

# Climate Plot ----

plot_climate <- ggplot(summary_monthly, aes(x = month_num)) +
  
  # Min-max ribbon
  geom_ribbon(aes(ymin = min_temp, ymax = max_temp, fill = "Min-Max Temp"), alpha = 0.3) +
  
  # SE ribbon
  geom_ribbon(aes(ymin = avg_temp - se_temp, ymax = avg_temp + se_temp, fill = "SE Temp"), alpha = 0.25) +
  
  # Mean temperature line
  geom_line(aes(y = avg_temp, color = "Mean Temp"), linewidth = 1) +
  geom_point(aes(y = avg_temp, color = "Mean Temp"), size = 3) +
  
  # Precipitation bars with SE
  geom_bar(aes(y = total_prcp/4, fill = "Precipitation"), stat = "identity", alpha = 0.7, width = 0.4) +
  geom_errorbar(aes(ymin = (total_prcp - se_prcp)/4, ymax = (total_prcp + se_prcp)/4), 
                width = 0.2, color = "blue4", alpha = 0.7) +
  scale_x_continuous(breaks = 1:12, labels = levels(summary_stats$month)) +
  scale_y_continuous(
    name = expression("Air temperature ("*degree*"C)"),
    sec.axis = sec_axis(~.*4, name = "Precipitation (mm)")
  ) +
  scale_fill_manual(name = "", values = c(
    "Min-Max Temp" = "grey70",
    "SE Temp" = "red",
    "Precipitation" = "royalblue"
  )) +
  scale_color_manual(name = "", values = c("Mean Temp" = "red3")) +
  theme_minimal(base_size = 15) +
  labs(x = "Month", title = "") +
  theme(
    axis.title.y.left = element_text(color = "red4"),
    axis.title.y.right = element_text(color = "blue4"),
    legend.position = "bottom"
  )

setwd(wd.figures)
ggsave(filename = "Climate_Askov.jpeg", plot = plot_climate, width = 30, height = 20, dpi = 800, units = "cm")


-----------------------------------------------------------------------------------------------------------------

# (5) Climate Data Longterm Askov ----


data.climate.askov <- read.csv("weather_askov.csv", 
                               sep = ";", 
                               header = TRUE, dec = ",")

str(data.climate.askov)
head(data.climate.askov)
tail(data.climate.askov)


data.climate.askov <- data.climate.askov %>%
  separate(col = station.date.minte.maxte.temp.prec,
           into = c("station", "date", "min_temp", "max_temp", "avg_temp", "prec"),
           sep = ",",
           convert = TRUE) %>%
  mutate(
    station = as.integer(station),
    date = as.Date(date, format = "%d/%m/%Y"),
    prec = as.numeric(prec)
  )

data.climate.askovlongterm <- read.csv("askov_longterm_climate.csv", sep = ";", header = TRUE, dec = ",")

str(data.climate.askovlongterm)
head(data.climate.askovlongterm)
tail(data.climate.askovlongterm)

data.climate.askovlongterm <- data.climate.askovlongterm %>%
  mutate(
    station = as.integer(station),
    date = as.Date(date, format = "%d/%m/%Y"),
    temp08 = as.numeric(temp08),
    prec08 = as.numeric(gsub(",", ".", prec08)) # convert comma decimals
  )


# Merge

data.climate.merged <- full_join(
  data.climate.askov,
  data.climate.askovlongterm,
  by = c("station", "date"),
  suffix = c("_current", "_longterm")
)


str(data.climate.merged)
head(data.climate.merged)



# Re-read raw file
data.climate.askov <- read.csv("weather_askov.csv",
                               sep = ";", header = TRUE, dec = ",",
                               stringsAsFactors = FALSE)

# Split the single column into actual columns
data.climate.askov <- data.climate.askov %>%
  separate(station.date.minte.maxte.temp.prec,
           into = c("station", "date", "min_temp", "max_temp", "avg_temp_current", "prec_current"),
           sep = ",",
           convert = TRUE)

# Convert date and numeric values
data.climate.askov <- data.climate.askov %>%
  mutate(
    date = dmy(date),
    prec_current = as.numeric(gsub(",", ".", prec_current)),
    avg_temp_current = as.numeric(gsub(",", ".", avg_temp_current))
  )


data.climate.askovlongterm <- read.csv("askov_longterm_climate.csv",
                                       sep = ";", header = TRUE, dec = ",",
                                       stringsAsFactors = FALSE)

data.climate.askovlongterm <- data.climate.askovlongterm %>%
  mutate(
    date = dmy(date),
    prec08 = as.numeric(gsub(",", ".", prec08)),
    temp08 = as.numeric(temp08)
  )


data.climate.merged <- left_join(data.climate.askov, data.climate.askovlongterm,
                                 by = c("station", "date"))


climate_data <- data.climate.merged %>%
  mutate(
    year = year(date),
    month = month(date),
    month_name = month(date, label = TRUE, abbr = TRUE)
  )

# Define climate years
climate_2425 <- climate_data %>%
  filter(date >= as.Date("2024-03-01") & date <= as.Date("2025-02-28")) %>%
  mutate(climate_year = "Mar 2024 – Feb 2025")

climate_2526 <- climate_data %>%
  filter(date >= as.Date("2025-03-01") & date <= as.Date("2026-02-28")) %>%
  mutate(climate_year = "Mar 2025 – Feb 2026")

climate_plotdata <- bind_rows(climate_2425, climate_2526)

summary_monthly <- climate_plotdata %>%
  group_by(climate_year, month_name, month) %>%
  summarise(
    avg_temp = mean(avg_temp_current, na.rm = TRUE),
    se_temp = sd(avg_temp_current, na.rm = TRUE)/sqrt(sum(!is.na(avg_temp_current))),
    total_prcp = sum(prec_current, na.rm = TRUE),
    se_prcp = sd(prec_current, na.rm = TRUE)/sqrt(sum(!is.na(prec_current))),
    .groups = "drop"
  )

summary_longterm <- climate_data %>%
  group_by(month_name, month) %>%
  summarise(
    longterm_temp = mean(temp08, na.rm = TRUE),
    longterm_prcp = mean(prec08, na.rm = TRUE),
    .groups = "drop"
  )

summary_monthly <- left_join(summary_monthly, summary_longterm, by = c("month_name", "month"))


plot_climate <- ggplot(summary_monthly, aes(x = month)) +
  geom_ribbon(aes(ymin = avg_temp - se_temp, ymax = avg_temp + se_temp, fill = climate_year), alpha = 0.15) +
  geom_line(aes(y = avg_temp, color = climate_year), linewidth = 1) +
  geom_point(aes(y = avg_temp, color = climate_year), size = 3) +
  geom_line(aes(y = longterm_temp, color = "Long-term mean"), linewidth = 1.2, linetype = "dashed") +
  geom_bar(aes(y = total_prcp/4, fill = climate_year), stat = "identity", alpha = 0.4, width = 0.5, position = position_dodge(width = 0.6)) +
  geom_line(aes(y = longterm_prcp/4, color = "Long-term precipitation"), linewidth = 1, linetype = "dotted") +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  scale_y_continuous(
    name = expression("Air temperature ("*degree*"C)"),
    sec.axis = sec_axis(~.*4, name = "Precipitation (mm)")
  ) +
  scale_fill_manual(values = c("Mar 2024 – Feb 2025" = "#FF6666", "Mar 2025 – Feb 2026" = "#0072B2")) +
  scale_color_manual(values = c("Mar 2024 – Feb 2025" = "#FF0000", "Mar 2025 – Feb 2026" = "#0033A0", "Long-term mean" = "black", "Long-term precipitation" = "grey40")) +
  labs(x = "Month", y = "Temperature (°C)", title = "Askov Climate: Seasonal Years 2024–2025 and 2025–2026") +
  theme_minimal(base_size = 16) +
  theme(legend.position = "bottom", legend.title = element_blank(), axis.title.y.left = element_text(color = "red3"), axis.title.y.right = element_text(color = "blue4"))

plot_climate

ggsave(filename = "Climate_Askov_Comparison.jpeg", plot = plot_climate,
       path = wd.figures, width = 30, height = 20, dpi = 800, units = "cm")


##Try 2

# ---- Load Packages ----
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

# ---- Set Working Directory ----
setwd("C:/Users/au757869/OneDrive/Aarhus University/Data_Analysis")

# ---- 1. Import and Clean Daily Weather Data (2015–2026) ----
data.climate.askov <- read.csv("weather_askov.csv",
                               sep = ";", header = TRUE, dec = ",",
                               stringsAsFactors = FALSE)

data.climate.askov <- data.climate.askov %>%
  separate(station.date.minte.maxte.temp.prec,
           into = c("station", "date", "min_temp", "max_temp", "avg_temp_current", "prec_current"),
           sep = ",", convert = TRUE) %>%
  mutate(
    date = dmy(date),
    avg_temp_current = as.numeric(gsub(",", ".", avg_temp_current)),
    prec_current = as.numeric(gsub(",", ".", prec_current))
  )

# ---- 2. Import and Clean Long-term Climate Data (1991–2015) ----
data.climate.askovlongterm <- read.csv("askov_longterm_climate.csv",
                                       sep = ";", header = TRUE, dec = ",",
                                       stringsAsFactors = FALSE) %>%
  mutate(
    date = dmy(date),
    temp08 = as.numeric(temp08),
    prec08 = as.numeric(gsub(",", ".", prec08))
  )

# ---- 3. Merge Datasets ----
data.climate.merged <- left_join(
  data.climate.askov,
  data.climate.askovlongterm,
  by = c("station", "date")
)

# ---- 4. Prepare Variables ----
climate_data <- data.climate.merged %>%
  mutate(
    year = year(date),
    month = month(date),
    month_name = month(date, label = TRUE, abbr = TRUE)
  )

month_levels <- c("Mar", "Apr", "May", "Jun", "Jul", "Aug",
                  "Sep", "Oct", "Nov", "Dec", "Jan", "Feb")

# ---- 5. Define Seasonal Years ----
climate_2425 <- climate_data %>%
  filter(date >= as.Date("2024-03-01") & date <= as.Date("2025-02-28")) %>%
  mutate(climate_year = "Mar 2024 – Feb 2025")

climate_2526 <- climate_data %>%
  filter(date >= as.Date("2025-03-01") & date <= as.Date("2026-02-28")) %>%
  mutate(climate_year = "Mar 2025 – Feb 2026")

climate_plotdata <- bind_rows(climate_2425, climate_2526)

# ---- 6. Summarize Monthly Data ----
summary_monthly <- climate_plotdata %>%
  group_by(climate_year, month_name, month) %>%
  summarise(
    avg_temp = mean(avg_temp_current, na.rm = TRUE),
    se_temp = sd(avg_temp_current, na.rm = TRUE) / sqrt(sum(!is.na(avg_temp_current))),
    total_prcp = sum(prec_current, na.rm = TRUE),
    se_prcp = sd(prec_current, na.rm = TRUE) / sqrt(sum(!is.na(prec_current))),
    .groups = "drop"
  )

# ---- 7. Long-term Monthly Means (1991–2015) ----
summary_longterm <- climate_data %>%
  filter(date >= as.Date("1991-03-01") & date <= as.Date("2015-02-28")) %>%
  group_by(month_name = factor(month(date, label = TRUE, abbr = TRUE), levels = month_levels),
           month = month(date)) %>%
  summarise(
    longterm_temp = mean(temp08, na.rm = TRUE),
    longterm_prcp_91_15 = mean(prec08, na.rm = TRUE),
    .groups = "drop"
  )

# ---- 8. Merge Long-term Data ----
summary_monthly <- left_join(summary_monthly, summary_longterm, by = c("month_name", "month")) %>%
  mutate(
    month_name = factor(month_name, levels = month_levels),
    month = as.numeric(factor(month_name, levels = month_levels))
  ) %>%
  arrange(climate_year, month)

# ---- 9. Plot ----
plot_climate <- ggplot(summary_monthly, aes(x = month)) +
  
  # SE ribbons for temperature
  geom_ribbon(aes(
    ymin = avg_temp - se_temp,
    ymax = avg_temp + se_temp,
    fill = climate_year
  ), alpha = 0.15) +
  
  # Mean temperature lines
  geom_line(aes(y = avg_temp, color = climate_year), linewidth = 1) +
  geom_point(aes(y = avg_temp, color = climate_year), size = 3) +
  
  # Long-term temperature mean (dashed)
  geom_line(aes(y = longterm_temp, color = "Long-term mean"), linewidth = 1.2, linetype = "dashed") +
  
  # Seasonal year precipitation bars
  geom_bar(aes(y = total_prcp / 4, fill = climate_year),
           stat = "identity", alpha = 0.5, width = 0.5,
           position = position_dodge(width = 0.7)) +
  
  # Long-term precipitation bars (1991–2015)
  geom_bar(aes(y = longterm_prcp_91_15 / 4, fill = "Long-term precipitation"),
           stat = "identity", alpha = 0.6, width = 0.3,
           color = "black", position = position_nudge(x = 0.35)) +
  
  scale_x_continuous(
    breaks = 1:12,
    labels = month_levels
  ) +
  scale_y_continuous(
    name = expression("Air temperature ("*degree*"C)"),
    sec.axis = sec_axis(~ . * 4, name = "Precipitation (mm)")
  ) +
  scale_fill_manual(
    name = "",
    values = c("Mar 2024 – Feb 2025" = "#FF6666",
               "Mar 2025 – Feb 2026" = "#0072B2",
               "Long-term precipitation" = "grey60")
  ) +
  scale_color_manual(
    name = "",
    values = c("Mar 2024 – Feb 2025" = "#FF0000",
               "Mar 2025 – Feb 2026" = "#0033A0",
               "Long-term mean" = "black")
  ) +
  labs(
    x = "Month (March – February cycle)",
    y = "Temperature (°C)",
    title = "Askov Climate: Seasonal Years 2024–2025 and 2025–2026 with Long-term Mean (1991–2015)"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    axis.title.y.left = element_text(color = "red3"),
    axis.title.y.right = element_text(color = "blue4")
  )

# ---- 10. Display Plot ----
plot_climate



#Making nice correlation plots for recruitment correlation
library(tidyverse)
library(ggpubr)
library(writexl)
library(readxl)
library(lmerTest)
library(rsq)
df <- read_csv("Data/Larval_Correlations_Sum_Density.csv")
df2 <- read_excel("Data/Larval_Correlations_Same_Names.xlsx", sheet = 1)

#Subsetting the data by year
data2021 <- df %>%
  filter(Year == 2021) %>%
  dplyr::select(Pond, Metamorph_Estimate, Drift_Fence_Actual_Count)

data2022 <- df %>%
  filter(Year == 2022) %>%
  dplyr::select(Pond, Metamorph_Estimate, Drift_Fence_Actual_Count)

data2023 <- df %>%
  filter(Year == 2023) %>%
  dplyr::select(Pond, Metamorph_Estimate, Drift_Fence_Actual_Count)

data2024 <- df %>%
  filter(Year == 2024) %>%
  dplyr::select(Pond, Metamorph_Estimate, Drift_Fence_Actual_Count)


#2021 Model
model2021 <- lm(log(Drift_Fence_Actual_Count+1) ~ log(Metamorph_Estimate+1), data = data2021)
summary(model2021)

#2022 Model
model2022 <- lm(log(Drift_Fence_Actual_Count+1) ~ log(Metamorph_Estimate+1), data = data2022)
summary(model2022)

#2023 Model
model2023 <- lm(log(Drift_Fence_Actual_Count+1) ~ log(Metamorph_Estimate+1), data = data2023)
summary(model2023)

#2024 Model
model2024 <- lm(log(Drift_Fence_Actual_Count) ~ log(Metamorph_Estimate+1), data = data2024)
summary(model2024)

summary2021 <- summary(model2021)
summary2022 <- summary(model2022)
summary2023 <- summary(model2023)
summary2024 <- summary(model2024)

p_value2021 <- coef(summary(model2021))[2, 4]
p_value2022 <- coef(summary(model2022))[2, 4]
p_value2023 <- coef(summary(model2023))[2, 4]
p_value2024 <- coef(summary(model2024))[2, 4]


options(scipen = 999)

#2021 Plot
plot1 <- ggplot(data2021, aes(x = log(Metamorph_Estimate+1), y = log(Drift_Fence_Actual_Count+1))) +
  stat_smooth(method = "lm", color = "black")+
  labs(x = "Predicted Metamorphs (log count)",
       y = "Observed Metamorphs (log count)",
       title = "2021")+
  theme_classic() +
  theme(plot.title = element_text(size = 8, hjust = 0.5, face = "bold"), 
        axis.text = element_text(size = 8), 
        axis.title = element_text(size = 8)) +
  annotate("text", x = 0, y = 2.5, hjust = 0, label = paste("R² = ", signif(summary2021$r.squared, 1), "\n", "p = ", signif(p_value2021, 2)),
           size = 3, color = "black") +
  geom_point(size = 1) 

plot1

?annotate
#2022 Plot
plot2 <- ggplot(data2022, aes(x = log(Metamorph_Estimate+1), y = log(Drift_Fence_Actual_Count+1))) +
  stat_smooth(method = "lm", color = "black")+
  labs(x = "Predicted Metamorphs (log count)",
       y = "Observed Metamorphs (log count)",
       title = "2022")+
  theme_classic() +
  theme(plot.title = element_text(size = 8, hjust = 0.5, face = "bold"), 
        axis.text = element_text(size = 8), 
        axis.title = element_text(size = 8)) +
  geom_point(size = 1) +
  annotate("text", x = 0, y = 5.5, hjust = 0, label = paste("R² = ", signif(summary2022$r.squared, 2), "\n", "p = ", signif(p_value2022, 2)),
           size = 3, color = "black")

plot2


#2023 Plot
plot3 <- ggplot(data2023, aes(x = log(Metamorph_Estimate+1), y = log(Drift_Fence_Actual_Count+1))) +
  stat_smooth(method = "lm", color = "black")+
  labs(x = "Predicted Metamorphs (log count)",
       y = "Observed Metamorphs (log count)",
       title = "2023")+
  theme_classic() +
  theme(plot.title = element_text(size = 8, hjust = 0.5, face = "bold"), 
        axis.text = element_text(size = 8), 
        axis.title = element_text(size = 8)) +
  geom_point(size = 1) +
  annotate("text",x = 0, y = 5.3, hjust = 0, label = paste("R² = ", signif(summary2023$r.squared, 2), "\n", "p = ", signif(p_value2023, 2)),
           size = 3, color = "black")
plot3


#2024 Plot
plot4 <- ggplot(data2024, aes(x = log(Metamorph_Estimate+1), y = log(Drift_Fence_Actual_Count))) +
  stat_smooth(method = "lm", colour = "black")+
  labs(x = "Predicted Metamorphs (log count)",
       y = "Observed Metamorphs (log count)",
       title = "2024")+
  theme_classic() +
  theme(plot.title = element_text(size = 8, hjust = 0.5, face = "bold"), 
        axis.text = element_text(size = 8), 
        axis.title = element_text(size = 8))+
  geom_point(size = 1) +
  annotate("text",  x = 0, y = 6.2, hjust = 0, label = paste("R² = ", signif(summary2024$r.squared, 2), "\n", "p = ", signif(p_value2024, 2)),
           size = 3, color = "black") 
plot4



#2022 without Calabasas
data2022NoCalabasas <- df %>%
  filter(Year == 2022, Pond != "Calabasas") %>%
  dplyr::select(Pond, Metamorph_Estimate, Drift_Fence_Actual_Count)


model2022NoCalabasas <- lm(log(Drift_Fence_Actual_Count+1) ~ log(Metamorph_Estimate+1), data = data2022NoCalabasas)
summary(model2022NoCalabasas)

summary2022NoCalabasas <- summary(model2022NoCalabasas)
p_value2022NoCalabasas <- coef(summary(model2022NoCalabasas))[2, 4]



plot5 <- ggplot(data2022NoCalabasas, aes(x = log(Metamorph_Estimate+1), y = log(Drift_Fence_Actual_Count+1))) +
  stat_smooth(method = "lm", color = "black")+
  labs(x = "Predicted Metamorphs (log count)",
       y = "Observed Metamorphs (log count)",
       title = "2022 without Calabasas")+
  theme_classic() +
  theme(plot.title = element_text(size = 8, hjust = 0.5, face = "bold"), 
        axis.text = element_text(size = 8), 
        axis.title = element_text(size = 8)) +
  geom_point(size = 1) +
  annotate("text", 
           x = 0, 
           y = 5.9, 
           hjust = 0, 
           label = paste("R² = ", signif(summary2022NoCalabasas$r.squared, 2), "\n", "p = ", signif(p_value2022NoCalabasas, 2)),
           size = 3, 
           color = "black")
plot5



multiPlot <- cowplot::plot_grid(plot1, plot2, plot3, plot4, plot5,
                                nrow = 2,
                                ncol = 3,
                                labels = "AUTO",
                                label_size = 10)
multiPlot
ggsave("Figures/drift_fence_correlations.jpg", multiPlot, width = 30, height = 20)
ggsave("Figures/drift_fence_correlations.tiff", multiPlot, 
       dpi = 1200,
       width = 190, 
       height = 150,
       units = "mm")
ggsave("Figures/drift_fence_correlations.jpeg", multiPlot, 
       dpi = 1200,
       width = 190, 
       height = 150,
       units = "mm")


#Now assessing all years pooled
all_years <- lm(log(Drift_Fence_Actual_Count+1) ~ log(Metamorph_Estimate+1), data = df)
summary(all_years)
df$residuals <- all_years$residuals
write_xlsx(df, path = "Data/drift_fence_correlation_residuals.xlsx")


# All Years Combined as a linear mixed model
all_years_lmm <- lmer(log(Drift_Fence_Actual_Count+1) ~ log(Metamorph_Estimate+1) + Year + (1|Pond), data = df2)
summary(all_years_lmm)
rsq::rsq.lmm(all_years_lmm)

## Quadratic model showing residuals vs. depth
## This is done to demonstrate the predcitive ability of our metric
## Based on this, we can see that the model is not reliable at very shallow 
## ponds, but at intermediate and deep ponds, it does not significantly differ.
quadratic_model <- lm(residuals ~ poly(depth,2) , 
                    data = df, 
                    na.action = na.exclude)
summary(quadratic_model)

  
residuals_vs_depth_plot <- ggplot(df, aes(x = depth, y = residuals)) +
  geom_point(aes(x = depth, y = residuals)) +
  stat_smooth(method = "lm", formula = y ~ poly(x,2), size = 1, color = "black") +
  labs(x = "Depth (cm)",
       y = "Residuals") +
  theme_classic()

residuals_vs_depth_plot

ggsave("Figures/residuals_vs_depth.png", residuals_vs_depth_plot)
ggsave("Figures/residuals_vs_depth.tiff", residuals_vs_depth_plot,
       dpi = 1200,
       width = 190, 
       height = 150,
       units = "mm")


##Returning the slope of the regression to calculate trespass rate
all_years_slope <- coef(all_years)[2]
##Slope is 0.24












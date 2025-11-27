
#----required packages------

library(readxl)
library(tidyverse)
library(janitor)
library(lme4)
library(performance)
library(emmeans)
library(ggpubr)
library(robustlmm)
library(ggthemes)
library(gt)

#----load & clean data------


data <- read_excel("Abd-Add (45,60,90).xlsx") 
data<-clean_names(data)

data <- data %>% 
  mutate(position = case_when(
    position == "Hip AD/AB - 45" ~ "45 degrees",
    position == "Hip AD/AB - 60" ~ "60 degrees",
    position == "Hip AD/AB - 90" ~ "90 degrees",
    TRUE ~ as.character(position)  # Keep other values unchanged
  ))

data_grouped <- data %>% group_by(direction)

#----calculate ratio data ------

data_ratios <- data %>%
  group_by(name,  position) %>%
  summarise(
    l_pull = l_max_force_n[direction == "Pull"],        
    l_squeeze = l_max_force_n[direction == "Squeeze"],  
    r_pull = r_max_force_n[direction == "Pull"],         
    r_squeeze = r_max_force_n[direction == "Squeeze"],   
    l_ratio = l_squeeze / l_pull,                         
    r_ratio = r_squeeze / r_pull,                       
    .groups = 'drop'                                     
  )

#----visualise data ------


pull<- data %>%
  filter(direction %in% "Pull") # filter for abduction (Pull) force

pull_r <-ggplot(pull, aes(x = position, y = r_max_force_n, fill = position)) +
  geom_boxplot() +
  geom_jitter(color = "grey")+
  scale_fill_colorblind() + 
  theme_classic() +
  theme(legend.position = "none")+ 
  labs(title="Maximum abduction force by position",
       subtitle = "Right leg") +
  labs(y = "Force (N)", 
       x = "")

pull_l <-ggplot(pull, aes(x = position, y = l_max_force_n, fill = position)) +
  geom_boxplot() +
  scale_fill_colorblind() + 
  geom_jitter(color = "grey")+
  theme_classic() +
  theme(legend.position = "none")+ 
  labs(title="Maximum abduction force by position",
       subtitle = "Left leg") +
  labs(y = "Force (N)", 
       x = "")


squeeze<- data %>%
  filter(direction %in% "Squeeze") # filter for abduction (Squeeze) force

squeeze_r<- ggplot(squeeze, aes(x = position, y = r_max_force_n, fill = position)) +
  geom_boxplot() +
  scale_fill_colorblind() + 
  geom_jitter(color = "grey")+
  theme_classic() +
  theme(legend.position = "none")+ 
  labs(title="Maximum adduction force by position",
       subtitle = "Right leg") +
  labs(y = "Force (N)", 
       x = "")

squeeze_l<- ggplot(squeeze, aes(x = position, y = l_max_force_n, fill = position)) +
  geom_boxplot() +
  scale_fill_colorblind() + 
  geom_jitter(color = "grey")+
  theme_classic() +
  theme(legend.position = "none")+ 
  labs(title="Maximum adduction force by position",
       subtitle = "Left leg") +
  labs(y = "Force (N)", 
       x = "")

ggarrange(pull_r, pull_l, squeeze_r, squeeze_l, ncol = 2, nrow = 2)

#----summarise data mean and sd ------

data %>% 
  group_by(direction, position) %>%
  summarize(across(where(is.numeric), ~ round(mean(.x, na.rm = TRUE), 2)))
data %>% 
  group_by(direction, position) %>%
  summarize(across(where(is.numeric), ~ round(sd(.x, na.rm = TRUE), 2)))

#---- Explore differences, example of initial mixed linear model ------

pr <- lmer(r_max_force_n ~ 1 + position + (1|name), data = pull)
check_model(pr)
check_normality(pr) 
check_heteroscedasticity(pr)

#----robust mixed linear model ------

robust_pr<- rlmer(r_max_force_n ~ 1 + position + (1|name), data = pull)
summary(robust_pr)
emm_robust_pr <- emmeans(robust_pr, pairwise ~ position)
emm_robust_pr
confint(emm_robust_pr, level = 0.95)


#----Explore associations correlation ------

pull_long <- subset(pull , select = c(name, position, l_max_force_n, r_max_force_n)) %>% 
  pivot_wider(names_from = position, values_from = c(l_max_force_n, r_max_force_n))

pull_long <-clean_names(pull_long)

correlation <- cor.test(pull_long$l_max_force_n_45_degrees, pull_long$l_max_force_n_60_degrees)

lm_model <- lm(l_max_force_n_60_degrees ~ l_max_force_n_45_degrees, pull_long)  

summary(lm_model)
slope <- coef(lm_model)[2]
intercept <- coef(lm_model)[1]

# Calculate the predicted y value for x = 350
x_value <- 350
y_value <- slope * x_value + intercept

# Create the scatter plot with regression line and confidence interval
a <- ggscatter(pull_long, x = "l_max_force_n_45_degrees", y = "l_max_force_n_60_degrees", 
               add = "reg.line", conf.int = TRUE, 
               cor.coef = FALSE, cor.method = "pearson") +
  geom_point(color = "blue") +  
  stat_regline_equation(label.x = 250, label.y = 500, size = 5,family = "Arial") +
  labs(title = "Left leg",
       subtitle = paste("Pearson's r:", round(correlation$estimate, 2), 
                        "95% CI: ", round(correlation$conf.int[1], 2), " to ", round(correlation$conf.int[2], 2)), 
       size = 5,family = "Arial", hjust = 0) +
  labs(y = "Abduction Force: 60 degrees (N)", 
       x = "Abduction Force: 45 degrees (N)") +
  xlim(250, 600) +
  geom_vline(xintercept = x_value, linetype = "dashed", color = "red") +  # Add vertical line at x = 350
  geom_hline(yintercept = y_value, linetype = "dashed", color = "red") +  # Add horizontal line at the predicted y value
  annotate("text", x = 275, y = y_value, label = paste("y = ", round(y_value, 0), ""),
           color = "red", size = 5, family = "Arial", vjust = -1)  +  # Annotate the intersection point
  theme(text = element_text(size = 14, family = "Arial"),  
        plot.title = element_text(size = 16, face = "bold"), 
        plot.subtitle = element_text(size = 14), 
        axis.title = element_text(size = 14),  
        axis.text = element_text(size = 12),  
        axis.title.y = element_text(margin = margin(r = 10)))  

# repeat code for each correlation

correlation <- cor.test(pull_long$l_max_force_n_90_degrees, pull_long$l_max_force_n_60_degrees)
lm_model <- lm(l_max_force_n_60_degrees ~ l_max_force_n_90_degrees, pull_long)  

summary(lm_model)
slope <- coef(lm_model)[2]
intercept <- coef(lm_model)[1]
x_value <- 350
y_value <- slope * x_value + intercept


b <- ggscatter(pull_long, x = "l_max_force_n_90_degrees", y = "l_max_force_n_60_degrees", 
               add = "reg.line", conf.int = TRUE, 
               cor.coef = FALSE, cor.method = "pearson") +
  geom_point(color = "blue") + 
  stat_regline_equation(label.x = 250, label.y = 500, size = 5,family = "Arial") +
  labs(title = "",
       subtitle = paste("Pearson's r:", round(correlation$estimate, 2), 
                        "95% CI: ", round(correlation$conf.int[1], 2), " to ", round(correlation$conf.int[2], 2)), 
       size = 5, family = "Arial",  hjust = 0) +
  labs(y = "", 
       x = "Abduction Force: 90 degrees (N)") +
  xlim(250, 600) +
  geom_vline(xintercept = x_value, linetype = "dashed", color = "red") +  # Add vertical line at x = 350
  geom_hline(yintercept = y_value, linetype = "dashed", color = "red") +  # Add horizontal line at the predicted y value
  annotate("text", x = 275, y = y_value, label = paste("y = ", round(y_value, 0), ""),
           color = "red", size = 5, family = "Arial", vjust = -1)   +  # Annotate the intersection point
  theme(text = element_text(size = 14, family = "Arial"),  
        plot.title = element_text(size = 16, face = "bold"), 
        plot.subtitle = element_text(size = 14),  
        axis.title = element_text(size = 14),  
        axis.text = element_text(size = 12))  


correlation <- cor.test(pull_long$r_max_force_n_45_degrees, pull_long$r_max_force_n_60_degrees)
lm_model <- lm(r_max_force_n_60_degrees  ~ r_max_force_n_45_degrees, pull_long)  

summary(lm_model)
slope <- coef(lm_model)[2]
intercept <- coef(lm_model)[1]
x_value <- 350
y_value <- slope * x_value + intercept

c <- ggscatter(pull_long, x = "r_max_force_n_45_degrees", y = "r_max_force_n_60_degrees", 
               add = "reg.line", conf.int = TRUE, 
               cor.coef = FALSE, cor.method = "pearson") +
  geom_point(color = "blue") +  
  stat_regline_equation(label.x = 250, label.y = 500, 
                        size = 5,family = "Arial") +
  labs(title = "Right leg",
       subtitle = paste("Pearson's r:", round(correlation$estimate, 2), 
                        "95% CI: ", round(correlation$conf.int[1], 2), " to ", round(correlation$conf.int[2], 2)), 
       size = 5,family = "Arial",  hjust = 0) +
  labs(y = "Abduction Force: 60 degrees (N)", 
       x = "Abduction Force: 45 degrees (N)") +
  xlim(250, 600) +
  geom_vline(xintercept = x_value, linetype = "dashed", color = "red") +  # Add vertical line at x = 350
  geom_hline(yintercept = y_value, linetype = "dashed", color = "red") +  # Add horizontal line at the predicted y value
  annotate("text", x = 275, y = y_value, label = paste("y = ", round(y_value, 0), ""),
           color = "red", size = 5, family = "Arial", vjust = -1)   +  # Annotate the intersection point
  theme(text = element_text(size = 14, family = "Arial"), 
        plot.title = element_text(size = 16, face = "bold"), 
        plot.subtitle = element_text(size = 14),  
        axis.title = element_text(size = 14),  
        axis.text = element_text(size = 12),  
        axis.title.y = element_text(margin = margin(r = 10)))  


correlation <- cor.test(pull_long$r_max_force_n_90_degrees, pull_long$r_max_force_n_60_degrees)

lm_model <- lm(r_max_force_n_60_degrees ~ r_max_force_n_90_degrees, pull_long)  
summary(lm_model)
slope <- coef(lm_model)[2]
intercept <- coef(lm_model)[1]
x_value <- 350
y_value <- slope * x_value + intercept

d <- ggscatter(pull_long, x = "r_max_force_n_90_degrees", y = "r_max_force_n_60_degrees", 
               add = "reg.line", conf.int = TRUE, 
               cor.coef = FALSE, cor.method = "pearson") +
  geom_point(color = "blue") + 
  stat_regline_equation(label.x = 250, label.y = 500, 
                        size = 5,family = "Arial") +
  labs(title = "",
       subtitle = paste("Pearson's r:", round(correlation$estimate, 2), 
                        "95% CI: ", round(correlation$conf.int[1], 2), " to ", round(correlation$conf.int[2], 2)), 
       size = 5,family = "Arial", hjust = 0) +
  labs(y = "", 
       x = "Abduction Force: 90 degrees (N)") +
  xlim(250, 600) +
  geom_vline(xintercept = x_value, linetype = "dashed", color = "red") +  # Add vertical line at x = 350
  geom_hline(yintercept = y_value, linetype = "dashed", color = "red") +  # Add horizontal line at the predicted y value
  annotate("text", x = 275, y = y_value, label = paste("y = ", round(y_value, 0), ""),
           color = "red", size = 5, family = "Arial", vjust = -1)   +  # Annotate the intersection point
  theme(text = element_text(size = 14, family = "Arial"),  
        plot.title = element_text(size = 16, face = "bold"),  
        plot.subtitle = element_text(size = 14),  
        axis.title = element_text(size = 14), 
        axis.text = element_text(size = 12))  

#This takes tiem so only do it before you fun final code
#library(extrafont)
#font_import()
#loadfonts(device = "all")

cor_abd<-ggarrange(a, b, c, d, ncol = 2, nrow = 2)

# repeat code for squeeze

#----Explore ratio data ------

# is there a clear relationship relationship  between numerator and denominator? 

ggscatter( data_ratios, x = "l_pull", y = "l_squeeze") + 
  geom_point(colour = "blue") +
  geom_smooth(method=lm, se = TRUE)+
  labs(
    subtitle = "Left leg") +
  labs(y = "Squeeze Force (N)", 
       x = "Pull Force (N)") + facet_wrap(~position)

ggscatter( data_ratios, x = "r_pull", y = "r_squeeze") + 
  geom_point(colour = "blue") +
  geom_smooth(method=lm, se = TRUE)+
  labs(
    subtitle = "Right leg") +
  labs(y = "Squeeze Force (N)", 
       x = "Pull Force (N)") + facet_wrap(~position)

ggplot(data_ratios, aes(x = l_pull, y = l_squeeze, color = position)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    subtitle = "Left leg",
    y = "Squeeze Force (N)",
    x = "Pull Force (N)"
  ) +
  theme_classic() +
  theme(legend.position = "none")


ggplot(data_ratios, aes(x = r_pull, y = r_squeeze, color = position)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    subtitle = "Right leg",
    y = "Squeeze Force (N)",
    x = "Pull Force (N)"
  ) +
  theme_classic() +
  theme(legend.position = "none")


left_correlation <- data_ratios %>%
  group_by(position) %>%
  summarise(
    correlation = cor(l_pull, l_squeeze, use = "complete.obs"),  # Calculate the correlation
    
    conf_low = cor.test(l_pull, l_squeeze, use = "complete.obs")$conf.int[1],  # Lower bound of 95% CI
    conf_high = cor.test(l_pull, l_squeeze, use = "complete.obs")$conf.int[2],  # Upper bound of 95% CI
    p_value = cor.test(l_pull, l_squeeze, use = "complete.obs")$p.value,  # Extract p-value
    .groups = 'drop'  # Drop the grouping afterwards
  )

right_correlation <- data_ratios %>%
  group_by(position) %>%
  summarise(
    correlation = cor(r_pull, r_squeeze, use = "complete.obs"), 
    
    conf_low = cor.test(r_pull, r_squeeze, use = "complete.obs")$conf.int[1],  
    conf_high = cor.test(r_pull, r_squeeze, use = "complete.obs")$conf.int[2],  
    p_value = cor.test(r_pull, r_squeeze, use = "complete.obs")$p.value,  
    .groups = 'drop'  
  )

left_correlation %>%
  gt() %>%
  tab_header(
    title = "Left Correlation"  
  ) %>%
  fmt_number(
    columns = where(is.numeric),  # Apply rounding to all numeric columns
    decimals = 3                  # Round to 3 decimal places
  )

right_correlation %>%
  gt() %>%
  tab_header(
    title = "Right Correlation"
  ) %>%
  fmt_number(
    columns = where(is.numeric),  
    decimals = 3                 
  )

#----Crude summary of mean ratio by position ------

mean_ratios <- data_ratios %>%
  group_by(position) %>%
  summarise(
    mean_l_ratio = mean(l_ratio, na.rm = TRUE),  
    mean_r_ratio = mean(r_ratio, na.rm = TRUE), 
    .groups = 'drop'  
  )

mean_ratios   %>% gt() %>%
  tab_header(
    title = "Mean data"  
  ) %>%
  fmt_number(
    columns = where(is.numeric), 
    decimals = 2            
  )


#----Simple model ------

null<- lmer(r_ratio ~ 1 +  (1| name),  data_ratios)
mod1<- lmer(r_ratio ~ 1 + position + (1| name),  data_ratios)
compare_performance(null, mod1)
compare_performance(null, mod1, rank = TRUE)

check_model(mod1)
summary(mod1)

emm_mod1 <- emmeans(mod1, pairwise ~ position)
emm_mod1
confint(emm_mod1, level = 0.95)

#----Robust interaction model ------


mod_interaction <- lmer(r_squeeze ~ position * r_pull + (1 | name), data = data_ratios)
check_model(mod_interaction) # high collinearity but this should be expected given the ratio data. 

robust_int<- rlmer(r_squeeze ~ position * r_pull + (1 | name), data = data_ratios)
par(mfrow = c(1, 1))
plot(residuals(mod_interaction), main = "Mod Interaction Residuals")
plot(residuals(robust_int), main = "Robust Mod Interaction Residuals")

check_model(robust_int) # robust model chosen to reduce an risk of influential observations. 
# linearity and normality of residuals visually okay.

summary(robust_int)
emm <- emmeans(robust_int, pairwise ~ position)
emm
confint(emm, level = 0.95)
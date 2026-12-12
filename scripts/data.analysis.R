
----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
 #  Cleaning Data
-------------------------------------------------------------------------------------------------------------------
# Read in Excel file 

library(readxl)
data <- read_excel("/home/ldagg/eds222/EDS222-finalproject-CSS-Seedbank-Dagg/data/clean_long_data.xlsx")
View(data)

temp_data <- read_excel("/home/ldagg/eds222/EDS222-finalproject-CSS-Seedbank-Dagg/data/temp data untouched.xlsx")
View(temp_data)

# Load Packages 
library(tidyr)
library(tidyverse)
library(dplyr)
library(ggplot2)
library(vegan)
library(readr)

# clean up temp data
temp_data <- temp_data %>%
   mutate(
    plot = case_when(
      as.character(plot) == "10"   ~ "ch10",
      as.character(plot) == "11"   ~ "ch11",
      tolower(as.character(plot)) == "sra80" ~ "sh80",
      as.character(plot) == "14"   ~ "sh14",
      TRUE ~ as.character(plot)
    ),
    sample_loc = str_remove(as.character(sample_loc), "^p")
  ) |>
 select(plot,sample_loc, lidar_dsm_60, pyrometer)

view(temp_data)


# Filter out pre fire samples, add soil type, and calculat diversity stats

post_fire_data <- data %>%
  mutate(
    'soiltype' = case_when(
      plot %in% c("ch10","ch11") ~ "chamise",
      plot %in% c("sh14", "sh80") ~ "shedd"
    )
  ) %>%
  filter(treatment %in% c("A", "B")) %>%
  group_by(plot, sample_loc) %>%
  summarise(
    # Total diversity
    total_richness = n_distinct(species.ID, na.rm = TRUE),
    total_abundance = sum(count, na.rm = TRUE),

    # Native diversity
    native_richness = n_distinct(
      species.ID[Status == "native"],
      na.rm = TRUE
    ),
    native_abundance = sum(
      count[Status == "native"],
      na.rm = TRUE
    ),

    # Nonnative diversity
    nonnative_richness = n_distinct(
      species.ID[Status == "nonnative"],
      na.rm = TRUE
    ),
    nonnative_abundance = sum(
      count[Status == "nonnative"],
      na.rm = TRUE
    ),

    .groups = "drop"
  )

view(post_fire_data)


# bind to temp data frame

post_fire_data_clean <-left_join(post_fire_data, temp_data, by = c("plot", "sample_loc"))

view(post_fire_data_clean)


# Save post seedbank total diversity data to outputs folder


write_csv(post_fire_data_clean, "/home/ldagg/eds222/EDS222-finalproject-CSS-Seedbank-Dagg/outputs.csv")

----------------------------------------------------------------------------------------------------------------------------------------------------------------
  # Exploratory Analysis
---------------------------------------------------------------------------------------------------------------------------------------------------


 
  # Load clean_post_data data

post_fire_data_clean <- read_csv("EDS222-finalproject-CSS-Seedbank-Dagg/outputs/post_fire_data_clean.csv")

summary(post_fire_data_clean)


#Graphical summaries

hist(post_fire_data_clean$lidar_dsm_60)
hist(post_fire_data_clean$total_richness)


# Visualize the **relationship** between your response and explanatory variables. Describe what you see.

plot(post_fire_data_clean$Richness,post_fire_data_clean$lidar_dsm_60,
xlab = "Native Species Richness",
ylab = "LiDAR DSM 60 Values",
main = "LiDAR calculated shrub volume loss vs. post-fire seedbank native species richness",
col = "blue")

#I created a box and whisker plot for the LiDAR DSM 60 values for each plot. Note that there is no data for plot Shedd 80. 

ggplot(post_fire_data_clean, aes(x= plot, y= lidar_dsm_60)) +
  stat_boxplot(geom = "errorbar", width = 0.5) +
  geom_boxplot(aes(fill = plot), width = 0.5)  +
   scale_fill_manual(values = c("A"="lightblue","B"="lightgreen","C"="lightcoral")) +
  theme_minimal()



post_fire_data_clean$lidar_dsm_60 <- as.numeric(post_fire_data_clean$lidar_dsm_60)
ggplot(post_fire_data_clean, aes(x=total_richness, y=lidar_dsm_60, color = plot)) +
  geom_point() +
  theme_classic()
--------------------------------------------------------------------------------
## 2. Causal relationships
--------------------------------------------------------------------------------
 #Draw a directed acyclic graph (DAG) of the causal relationships you think connect your explanatory variable to your response. Include at least one other variable that affects your response, and at least one potential **confounder** (a variable that affects both your explanatory and response variables). You may draw it by hand and include a photo, or use a tool like `mermaid` (see below).

install.packages("DiagrammeR")
library(DiagrammeR)

mermaid("flowchart LR
  lidar_dsm_60 --> Richness
  lidar_dsm_60 <-- soiltype --> Richness
  plot --> Richness
  
")


------------------------------------------------------------------------------------------

# LINEAR MODELS FOR POST FIRE DIVERSITY DATA
--------------------------------------------------------------------------------------------



# post-fire richness is positively skewed and the qq plot, post fire richness is right skewed and light-tailed 

skewness(post_fire_data_clean$total_richness)
qqnorm(post_fire_data_clean$total_richness)
qqline(post_fire_data_clean$total_richness)

hist(post_fire_data_clean$total_richness)

--------------
#TOTAL RICHNESS LM#
--------------

library(MASS)
library(AER)

#total richness 

qqnorm(log(post_fire_data_clean$total_richness))
qqline(log(post_fire_data_clean$total_richness))



m_rich <- glm(total_richness ~ lidar_dsm_60 + soiltype, data = post_fire_data_clean, family = poisson(link = "log"))

summary(m_rich)
dispersiontest(m_rich)


m_t_rich.nb.a <- glm.nb(total_richness ~ lidar_dsm_60 + soiltype, data = post_fire_data_clean)
summary(m_t_rich.nb)

m_t_rich.nb.i <-glm.nb(total_richness ~ lidar_dsm_60*soiltype, data = post_fire_data_clean)
summary(m_t_rich.nb.i)
# permanova is the non-normal partner to anova 
# does adding the interactive term increase or decrease the explanatory power of my model?
 

anova(m_t_rich.nb.i, m_t_rich.nb.a)

# Interactive model doesn't increase model fit acccording to anova
# transform coefficients for reporting
exp(coefficients(m_t_rich.nb.a))

# estimated marginal means plot
pred_rich_total <- ggpredict(
 m_t_rich.nb.a,
  terms = c("lidar_dsm_60 [0.02837:0.42837 by=0.1]",
            "soiltype")
)

pred_rich_total

ggplot(pred_rich_total, aes(x= x , y= predicted, color = group, fill = group)) +
 geom_line(linewidth = 1.2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha = 0.2, color = NA) +
  labs(
    x = "LiDAR DSM Values ",
    y = "Predicted Total Species Richness",
    color = "Soil Type",
    fill = "Soil Type"
  ) +
      scale_color_manual(values = c("Chamise" = "#B6DBFF",
                                "Shedd" = "#490092")) +
  scale_fill_manual(values = c("Chamise" = "#B6DBFF",
                               "Shedd" = "#490092")) +
                               theme_classic()

ggsave('Total_Richness_emmeans.png', plot = get_last_plot())

# # Great, only soil type is a significant predictor, let's make a violin plot to show the difference in total post-fire species richness between chamise and shedd soil types 
post_fire_data_clean %>%
ggplot(aes(x=soiltype, y= total_richness, fill = soiltype)) +
  geom_violin(width = 1.4) +
  geom_boxplot( width=0.1, color = "grey", alpha = 0.2) +
    theme_classic() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    labs(
    title ="Violin plot for post-fire seed bank richness between soil type.",
    x = "Soil Type",
    y = "Total Species Richness"
    )+
    scale_fill_manual(values = c("#B6DBFF", "#490092")) +
  annotate("segment", x = 1, xend = 2,
           y = 15, yend = 15, linewidth = 0.5) +


  annotate("segment", x = 1, xend = 1,
           y = 14.5, yend = 15, linewidth = 0.5) +
  annotate("segment", x = 2, xend = 2,
           y = 14.5, yend = 15, linewidth = 0.5) +
  annotate("text", x = 1.5, y = 15.5,
           label = "*", size = 6)
    

ggsave('Total_Richness_per_soil.png', plot = get_last_plot())

# predict function plot 
library(tidyverse)

library(tidyverse)

grid <- expand_grid(
  lidar_dsm_60 = seq(min(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     max(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     length.out = 100),
  soiltype = unique(post_fire_data_clean$soiltype)
)

grid$total_richness <- predict(m_t_rich.nb.a, newdata = grid, type = "response")



ggplot(post_fire_data_clean, aes(x = lidar_dsm_60, y = total_richness, fill = soiltype)) +
  geom_point(shape = 21, size = 2.5, alpha = 0.7, color = "black") +
  geom_line(data = grid, aes(x = lidar_dsm_60, y = total_richness, color = soiltype), linewidth = 1.5) +
  labs(
    x = "LiDAR DSM 60",
    y = "Total richness",
    fill = "Soil type",
    color = "Soil type"
  ) +
  scale_fill_manual(values = c("#B6DBFF", "#490092")) +
  scale_color_manual(values = c("#B6DBFF", "#490092")) +
  theme_classic()


    
```
--------------
TOTAL ABUNDANCE LM
--------------
```{R}
# post fire abundance, very positively skewed, let's try a poisson then a NB
library(AER)
library(MASS)
library(moments)

skewness(post_fire_data_clean$total_abundance)
hist(post_fire_data_clean$total_abundance)

qqnorm(post_fire_data_clean$total_abundance)
qqline((post_fire_data_clean$total_abundance))


ggplot(post_fire_data_clean, aes(x=lidar_dsm_60, y= log(total_abundance), shape = soiltype)) +
geom_point() 

poiss_t_abundance_a <- glm(total_abundance ~ lidar_dsm_60 + soiltype, data = post_fire_data_clean, family = poisson )

summary(poiss_t_abundance_a)
# if p-values >0.05 in dispersion test, strong evidence for overdispersion. My p-value is 0.011 so can go with poisson. fail to reject the null hypothesis 
dispersiontest(poiss_t_abundance_i)

poiss_t_abundance_i <-glm(total_abundance ~ lidar_dsm_60* soiltype, data = post_fire_data_clean, family = poisson)
summary(poiss_t_abundance_i)
### is interactive or additive model better
anova(poiss_t_abundance_a ,poiss_t_abundance_i, test = "Chisq")

AIC(poiss_t_abundance_a ,poiss_t_abundance_i)

### looks like the interactive model is worth the extra parameters and with a p-value of 2.2e-16, I will accept the interactive poisson model 


exp(coef(poiss_t_abundance_i))

#Interactive poisson model s best fit. in this model all predictors are significant 







# violin plot for total abundance
post_fire_data_clean %>%
ggplot(aes(x=soiltype, y= log(total_abundance), fill = soiltype)) +
  geom_violin(width = 1.4) +
  geom_boxplot( width=0.1, color = "grey", alpha = 0.2) +
    theme_classic() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    labs(
    title ="Violin plot for post-fire seed bank abundance between soil type.",
    x = "Soil Type",
    y = "Log Scale Total Species Abundance"
    )+
    scale_fill_manual(values = c("#B6DBFF", "#490092")) +
  annotate("segment", x = 1, xend = 2,
           y = 15, yend = 15, linewidth = 0.5) +

  annotate("segment", x = 1, xend = 1,
           y = 14.5, yend = 15, linewidth = 0.5) +
  annotate("segment", x = 2, xend = 2,
           y = 14.5, yend = 15, linewidth = 0.5) +

  annotate("text", x = 1.5, y = 15.5,
           label = "*", size = 6)


#
# scatter plot for total abundance
#

library(tidyverse)

grid <- expand_grid(
  lidar_dsm_60 = seq(min(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     max(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     length.out = 100),
  soiltype = unique(post_fire_data_clean$soiltype)
)

grid$total_abundance <- predict(poiss_t_abundance_i, newdata = grid, type = "response")



ggplot(post_fire_data_clean, aes(x = lidar_dsm_60, y = log(total_abundance), fill = soiltype)) +
  geom_point(shape = 21, size = 2.5, alpha = 0.7, color = "black") +
  geom_line(data = grid, aes(x = lidar_dsm_60, y = log(total_abundance), color = soiltype), linewidth = 1.5) +
  labs(
    x = "LiDAR DSM 60",
    y = "Log Total Abundance",
    fill = "Soil type",
    color = "Soil type"
  ) +
  scale_fill_manual(values = c("#B6DBFF", "#490092")) +
  scale_color_manual(values = c("#B6DBFF", "#490092")) +
  theme_classic()


```
--------------
NATIVE RICHNESS LM
--------------
```{r}

# native richness


ggplot(data=post_fire_data_clean,
  aes(x=lidar_dsm_60, y= native_richness, shape = soiltype)) +
geom_point()

skewness(post_fire_data_clean$native_richness)
qqnorm(post_fire_data_clean$native_richness)
qqline(post_fire_data_clean$native_richness)

p.native_richness <- glm(native_richness ~ lidar_dsm_60 + soiltype, data = post_fire_data_clean, family = poisson)

summary(p.native_richness)

dispersiontest(p.native_richness)




native_richness_a <- glm(native_richness ~ lidar_dsm_60 + soiltype, data = post_fire_data_clean, family = poisson)
summary(native_richness_a)

exp(coefficients(native_richness_a))

dispersiontest(native_richness_a) 
# Fail to reject the null hytpoehese of no overdispersion because p >0.05

native_richness_i <- glm.nb(native_richness ~ lidar_dsm_60*soiltype, data = post_fire_data_clean)
native_richness_a <- glm.nb(native_richness ~ lidar_dsm_60 + soiltype, data = post_fire_data_clean)
summary(native_richness_a)

anova(native_richness_a, native_richness_i)
# Anova test p=0.96, so the interactive model is definetely not better!



# violin plot for native richness
post_fire_data_clean %>%
ggplot(aes(x=soiltype, y= (native_richness), fill = soiltype)) +
  geom_violin(width = 1.4) +
  geom_boxplot( width=0.1, color = "grey", alpha = 0.2) +
    theme_classic() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    labs(
    title ="Violin plot for post-fire Native seed bank Richness between soil type.",
    x = "Soil Type",
    y = " Native Species Richness"
    )+
    scale_fill_manual(values = c("#B6DBFF", "#490092")) +
  annotate("segment", x = 1, xend = 2,
           y = 15, yend = 15, linewidth = 0.5) +

  annotate("segment", x = 1, xend = 1,
           y = 14.5, yend = 15, linewidth = 0.5) +
  annotate("segment", x = 2, xend = 2,
           y = 14.5, yend = 15, linewidth = 0.5) +

  annotate("text", x = 1.5, y = 15.5,
           label = "*", size = 6)

ggsave("native_richness_violin_post.png", plot= get_last_plot())


###
###
#scatter plot 
grid <- expand_grid(
  lidar_dsm_60 = seq(min(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     max(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     length.out = 100),
  soiltype = unique(post_fire_data_clean$soiltype)
)

grid$native_richness <- predict(native_richness_a, newdata = grid, type = "response")



ggplot(post_fire_data_clean, aes(x = lidar_dsm_60, y = native_richness, fill = soiltype)) +
  geom_point(shape = 21, size = 2.5, alpha = 0.7, color = "black") +
  geom_line(data = grid, aes(x = lidar_dsm_60, y = native_richness, color = soiltype), linewidth = 1.5) +
  labs(
    x = "LiDAR DSM 60",
    y = "Native Richness",
    fill = "Soil type",
    color = "Soil type"
  ) +
  scale_fill_manual(values = c("#B6DBFF", "#490092")) +
  scale_color_manual(values = c("#B6DBFF", "#490092")) +
  theme_classic()



```
--------------
NATIVE ABUNDANCE
--------------
```{r}
native_abundance <- glm(native_abundance ~ lidar_dsm_60 +soiltype, data = post_fire_data_clean, family = poisson)
summary(native_abundance)

dispersiontest(native_abundance)

# according to the dispersion test with p<0.05 we reject the null hypothesis of equidispersion and there is evidence ofor overdispersion. so nb would be a etter fit

native_abundance_a.nb <-glm.nb(native_abundance ~ lidar_dsm_60+soiltype, data = post_fire_data_clean)
native_abundance_I.nb <-glm.nb(native_abundance ~ lidar_dsm_60*soiltype, data = post_fire_data_clean)

anova(native_abundance_a.nb,native_abundance_I.nb)

summary(native_abundance_a.nb)
log(coefficients(native_abundance_a.nb))

# according to the anova test, the more complex model ( interactive) is not worth the extra df.
# according to the dispersion test w/a p-value less than 0.05 and ratio >1 so the poisson model is  overdispersed!
# marginal effects plot! Only soil type is significant here




# violin plot
post_fire_data_clean %>%
ggplot(aes(x=soiltype, y= (native_abundance), fill = soiltype)) +
  geom_violin(width = 1.4) +
  geom_boxplot( width=0.1, color = "grey", alpha = 0.2) +
    theme_classic() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    labs(
    title ="Violin plot for post-fire Native seed bank Abundance between soil type.",
    x = "Soil Type",
    y = " Native Seedling Abundance"
    )+
    scale_fill_manual(values = c("#B6DBFF", "#490092")) +
  annotate("segment", x = 1, xend = 2,
           y = 15, yend = 15, linewidth = 0.5) +

  annotate("segment", x = 1, xend = 1,
           y = 14.5, yend = 15, linewidth = 0.5) +
  annotate("segment", x = 2, xend = 2,
           y = 14.5, yend = 15, linewidth = 0.5) +

  annotate("text", x = 1.5, y = 15.5,
           label = "*", size = 6)

ggsave("native_abundance_violin_post.png", plot= get_last_plot())


# scatter plot 
grid <- expand_grid(
  lidar_dsm_60 = seq(min(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     max(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     length.out = 100),
  soiltype = unique(post_fire_data_clean$soiltype)
)

grid$native_abundance <- predict(native_abundance_a.nb, newdata = grid, type = "response")



ggplot(post_fire_data_clean, aes(x = lidar_dsm_60, y = log(native_abundance), fill = soiltype)) +
  geom_point(shape = 21, size = 2.5, alpha = 0.7, color = "black") +
  geom_line(data = grid, aes(x = lidar_dsm_60, y = log(native_abundance), color = soiltype), size = 1.5) +
  labs(
    x = "LiDAR DSM 60",
    y = "Log Native Abundance",
    fill = "Soil type",
    color = "Soil type"
  ) +
  scale_fill_manual(values = c("#B6DBFF", "#490092")) +
  scale_color_manual(values = c("#B6DBFF", "#490092")) +
  theme_classic()




```

--------------
NONNATIVE RICHNESS LM
--------------
```{r}
hist(post_fire_data_clean$nonnative_richness)
qqnorm(post_fire_data_clean$nonnative_richness)
qqline(post_fire_data_clean$nonnative_richness)

nonnative_richness_a <- glm(nonnative_richness ~ lidar_dsm_60 + soiltype, data = post_fire_data_clean, family = poisson)
summary(nonnative_richness)

dispersiontest(nonnative_richness_a)
# disperion test told me that the poisson model is not overdispersed
nonnative_richness_I<- glm(nonnative_richness ~ lidar_dsm_60*soiltype, data = post_fire_data_clean, family = poisson)
summary(nonnative_richness_I)

anova(nonnative_richness_a, nonnative_richness_I)
# anova w.a p?0.05 tells me that including the extra parameters in the interactive model isn't worth the df cost. 
summary(nonnative_richness_I)
# nothing is significant, there really just isn't enough data because non-native species richness is so low, it's either 1 or 2 or 0. 


--------------
Nonnative Abundance LM
--------------


qqnorm(post_fire_data_clean$nonnative_abundance)
qqline(post_fire_data_clean$nonnative_abundance)

nonnative_abundance_a <- glm(nonnative_abundance ~lidar_dsm_60 + soiltype, data = post_fire_data_clean, family = poisson)
summary(nonnative_abundance_a)

dispersiontest(nonnative_abundance_a)

# statisticla evidence that this model  not over or underdispersioned. p =0.07 fail to reject the null hypothesis of . because dispersion ratio is 36.9 data is not overdispersed.  
nonnative_abundance_i <- glm(nonnative_abundance ~lidar_dsm_60*soiltype, data = post_fire_data_clean, family = poisson)
anova(nonnative_abundance_a,nonnative_abundance_i)



# anova tells me that the interactive model does not fit the model better and adding the interactive parameters does not increse the model fit





# scatter plot 
grid <- expand_grid(
  lidar_dsm_60 = seq(min(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     max(post_fire_data_clean$lidar_dsm_60, na.rm = TRUE),
                     length.out = 100),
  soiltype = unique(post_fire_data_clean$soiltype)
)

grid$nonnative_abundance <- predict(nonnative_abundance_a, newdata = grid, type = "response")



ggplot(post_fire_data_clean, aes(x = lidar_dsm_60, y = log(nonnative_abundance), fill = soiltype)) +
  geom_point(shape = 21, size = 2.5, alpha = 0.7, color = "black") +
  geom_line(data = grid, aes(x = lidar_dsm_60, y =log(nonnative_abundance), color = soiltype), size = 1.5) +
  labs(
    x = "LiDAR DSM 60",
    y = "Log non-native Abundance",
    fill = "Soil type",
    color = "Soil type"
  ) +
  scale_fill_manual(values = c("#B6DBFF", "#490092")) +
  scale_color_manual(values = c("#B6DBFF", "#490092")) +
  theme_classic()



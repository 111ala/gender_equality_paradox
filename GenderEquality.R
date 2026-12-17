options(scipen = 999) 

library(readr)
library(dplyr)
library(ggplot2)
library(jsonlite)
library(cluster)    
library(factoextra)  

df <- read.csv("https://ourworldindata.org/grapher/share-graduates-stem-female.csv?v=1&csvType=filtered&useColumnShortNames=true&tab=table&country=DZA~TUN~SWE~NOR~NLD~DEU~ALB~FIN~OMN~BEN")

metadata <- jsonlite::fromJSON("https://ourworldindata.org/grapher/share-graduates-stem-female.metadata.json?v=1&csvType=filtered&useColumnShortNames=true&tab=table&country=DZA~TUN~SWE~NOR~NLD~DEU~ALB~FIN~OMN~BEN")

var_id <- names(metadata$variables)
real_name <- metadata$variables[[var_id]]$name

colnames(df)[4] <- "share_stem_female"

target_countries <- c("Sweden", "Norway", "Germany", "Algeria", "Finland", 
                      "Netherlands", "Tunisia", "Albania", "Oman", "Benin")

filtered_df2 <- df %>%
  filter(entity %in% target_countries) %>%

group_by(entity) %>%
  filter(year == max(year)) %>%
  ungroup() %>%
  rename(Entity = entity, Year = year)

library(readxl)

file_path <- "HDR25_Statistical_Annex_GII_Table.xlsx"
raw_excel_data <- read_excel(file_path, skip = 4)

colnames(raw_excel_data)[2] <- "Entity"
colnames(raw_excel_data)[3] <- "GII_Value" 

clean_excel_df <- raw_excel_data %>%
  filter(Entity %in% target_countries) %>%
  mutate(GII_Value = as.numeric(GII_Value)) %>%
  mutate(GII_Value = if_else(GII_Value > 1, GII_Value / 100, GII_Value)) %>%
  mutate(GII_Value = round(GII_Value, 3)) %>%
  select(Entity, GII_Value)

df_hdi <- read.csv("https://ourworldindata.org/grapher/human-development-index.csv?v=1&csvType=full&useColumnShortNames=false")

colnames(df_hdi)[4] <- "HDI_Value"

clean_hdi <- df_hdi %>%
  filter(Entity %in% target_countries) %>%
  group_by(Entity) %>%
  filter(Year == max(Year)) %>%
  ungroup() %>%
  select(Entity, HDI_Value)

df_fertility <- read.csv("https://ourworldindata.org/grapher/children-born-per-woman.csv?v=1&csvType=full&useColumnShortNames=false")
colnames(df_fertility)[4] <- "Fertility_Rate"

clean_fertility <- df_fertility %>%
  filter(Entity %in% target_countries) %>%
  group_by(Entity) %>%
  filter(Year == max(Year)) %>%
  ungroup() %>%
  select(Entity, Fertility_Rate)

df_gdp <- read.csv("https://ourworldindata.org/grapher/gdp-per-capita-worldbank.csv?v=1&csvType=full&useColumnShortNames=false")
colnames(df_gdp)[4] <- "GDP_per_Capita_LCU"
clean_gdp <- df_gdp %>%
  filter(Entity %in% target_countries) %>%
  group_by(Entity) %>% filter(Year == max(Year)) %>% ungroup() %>%
  select(Entity, GDP_per_Capita_LCU)

df_labor <- read.csv("https://ourworldindata.org/grapher/labor-participation-rate.csv?v=1&csvType=full&useColumnShortNames=false")
colnames(df_labor)[4] <- "Labor_Participation_Rate"
clean_labor <- df_labor %>%
  filter(Entity %in% target_countries) %>%
  group_by(Entity) %>% filter(Year == max(Year)) %>% ungroup() %>%
  select(Entity, Labor_Participation_Rate)

master_analysis_df <- inner_join(filtered_df2, clean_excel_df, by = "Entity") %>%
  inner_join(clean_hdi, by = "Entity") %>%
  inner_join(clean_gdp, by = "Entity") %>%
  inner_join(clean_labor, by = "Entity") %>%
  inner_join(clean_fertility, by = "Entity") %>% 
  select(Entity, Year, share_stem_female, GII_Value, HDI_Value, 
         GDP_per_Capita_LCU, Labor_Participation_Rate, Fertility_Rate)

print("--- MASTER DATASET FOR STATISTICAL TESTING ---")
print(as.data.frame(master_analysis_df))


correlation_results <- cor.test(master_analysis_df$share_stem_female, 
                                master_analysis_df$GII_Value, 
                                method = "pearson")

print("=================================================================")
print("                    PEARSON CORRELATION (R-TEST)                 ")
print("=================================================================")
print(correlation_results)


master_analysis_df <- master_analysis_df %>%
  mutate(Inequality_Group = if_else(GII_Value > median(GII_Value), "High GII", "Low GII"))

t_test_results <- t.test(share_stem_female ~ Inequality_Group, data = master_analysis_df)

print("=================================================================")
print("                           T-TEST RESULTS                        ")
print("=================================================================")
print(t_test_results)

r_val <- round(correlation_results$estimate, 3)
p_val <- round(correlation_results$p.value, 4)

scatter_plot <- ggplot(master_analysis_df, aes(x = GII_Value, y = share_stem_female)) +
  geom_smooth(method = "lm", formula = y ~ x, color = "darkgray", linetype = "dashed", se = FALSE) +
  geom_point(aes(color = Entity, shape = as.factor(Year)), size = 4, alpha = 0.8) +
  labs(
    title = "Gender Inequality Index (GII) vs. Female STEM Graduates",
    subtitle = paste0("Pearson correlation (r) = ", r_val, " | p-value = ", p_val),
    x = "Gender Inequality Index (GII)  [Lower = More Equal]",
    y = "Share of Tertiary STEM Graduates Who Are Female (%)",
    color = "Country",
    shape = "Year"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "darkslategray"),
    axis.title = element_text(size = 11)
  )

print(scatter_plot)
pca_numerical_data <- master_analysis_df %>% 
  select(share_stem_female, GII_Value, HDI_Value, 
         GDP_per_Capita_LCU, Labor_Participation_Rate, Fertility_Rate)

rownames(pca_numerical_data) <- master_analysis_df$Entity
pca_results <- prcomp(pca_numerical_data, center = TRUE, scale. = TRUE)

print("=================================================================")
print("                           T-TEST RESULTS                        ")
print("=================================================================")
print(t_test_results)

t_test_plot <- ggplot(master_analysis_df, aes(x = Inequality_Group, y = share_stem_female)) +
  geom_boxplot(width = 0.4, color = "dimgray", fill = "gray95", alpha = 0.6) + 
  geom_jitter(aes(color = Entity), width = 0.05, size = 4, alpha = 0.9) +
  labs(
    title = "Female STEM Share by Inequality Group",
    subtitle = "Showing mathematical boxplot limits & country distributions",
    x = "Inequality Group (Split by Median GII)",
    y = "Share of Female STEM Graduates (%)",
    color = "Country"
  ) +
  theme_bw()

print(t_test_plot)

print("=================================================================")
print("                   PCA VARIANCE EXPLANATION                      ")
print("=================================================================")
print(summary(pca_results))

print("=================================================================")
print("                   PCA LOADINGS (ROTATION MATRIX)                ")
print("=================================================================")
print(pca_results$rotation)

kmeans_scaled_data <- scale(pca_numerical_data)
rownames(kmeans_scaled_data) <- master_analysis_df$Entity

set.seed(42) 
kmeans_results <- kmeans(kmeans_scaled_data, centers = 2, nstart = 25)

master_analysis_df$KMeans_Cluster <- as.factor(kmeans_results$cluster)

print("=================================================================")
print("                     K-MEANS CLUSTER ASSIGNMENTS                 ")
print("=================================================================")
cluster_summary <- master_analysis_df %>% 
  select(Entity, KMeans_Cluster, share_stem_female, GII_Value, HDI_Value) %>%
  arrange(KMeans_Cluster)
print(as.data.frame(cluster_summary))

cluster_plot <- fviz_cluster(
  kmeans_results, 
  data = kmeans_scaled_data,
  geom = c("point", "text"),
  ellipse.type = "convex", 
  palette = c("darkred", "lightpink"),
  repel = TRUE,
  ggtheme = theme_bw(),
  main = "K-Means Clustering",
  subtitle = "Groups found based on STEM, GII, HDI, GDP, Labor, and Fertility Profiles"
)

print(cluster_plot)

print("=================================================================")
print("                   GENERATING MULTIVARIATE PCA BIPLOT            ")
print("=================================================================")

pca_biplot <- fviz_pca_biplot(
  pca_results,
  geom = c("point", "text"),  
  col.ind = "black",             
  repel = TRUE,                   
  geom.var = c("arrow", "text"), 
  col.var = "lightpink",            
  alpha.var = 0.8,
  ggtheme = theme_bw(),
  title = "PCA Biplot: The Gender-Equality Paradox Space",
  xlab = "PC1: The wealth-equality index",
  ylab = "PC2: The Workforce Engagement index"
)
print(pca_biplot)

print("=================================================================")
print("                    GENERATING PCA SCREE PLOT                     ")
print("=================================================================")

pca_scree_plot <- fviz_screeplot(
  pca_results, 
  addlabels = TRUE, 
  ylim = c(0, 100),
  barfill = "lightpink",
  barcolor = "lightpink",
  linecolor = "darkred",
  ggtheme = theme_bw(),
  title = "PCA Scree Plot: Variance Explained per Component",
  xlab = "Principal Components (PCs)",
  ylab = "Percentage of Explained Variance (%)"
)

print(pca_scree_plot)

print("=================================================================")
print("                    FINAL MASTER DATASET TABLE                   ")
print("=================================================================")
print(as.data.frame(master_analysis_df))
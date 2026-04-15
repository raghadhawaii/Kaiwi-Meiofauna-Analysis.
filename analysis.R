
#---
install.packages("readxl")
install.packages("dplyr")
install.packages("vegan")
install.packages("ggplot2")

library(readxl)
library(dplyr)
library(vegan)
library(ggplot2)


getwd()
list.files() 

data <- read_excel("desktop/Sec 4 Meiofauna Datasheet.xlsx")


colnames(data)
unique(data$`Site ID (Red_Mangrove)`)

diversity_by_site <- data %>%
  group_by(`Site ID (Red_Mangrove)`) %>%
  summarise(H = diversity(Count, index = "shannon"),
            richness = n_distinct(Phylum),
            total_count = sum(Count))

View(diversity_by_site)

contingency_table <- table(data$`Site ID (Red_Mangrove)`, data$Phylum)
chisq.test(contingency_table)

ggplot(data, aes(x = `Site ID (Red_Mangrove)`, y = Count)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter() +
  theme_minimal()

data$`Site ID (Red_Mangrove)` <- trimws(data$`Site ID (Red_Mangrove)`)
data$`Site ID (Red_Mangrove)` <- tools::toTitleCase(tolower(data$`Site ID (Red_Mangrove)`))

diversity_by_site <- data %>%
  filter(!is.na(Count)) %>%
  group_by(`Site ID (Red_Mangrove)`) %>%
  summarise(H = diversity(Count, index = "shannon"),
            richness = n_distinct(Phylum),
            total_count = sum(Count, na.rm = TRUE))

View(diversity_by_site)


data$`Site ID (Red_Mangrove)` <- trimws(data$`Site ID (Red_Mangrove)`)
data$`Site ID (Red_Mangrove)` <- tools::toTitleCase(tolower(data$`Site ID (Red_Mangrove)`))


clean_data <- data %>% 
  filter(!is.na(`Site ID (Red_Mangrove)`))

contingency_table <- table(clean_data$`Site ID (Red_Mangrove)`, clean_data$Phylum)

chisq.test(contingency_table)
chisq.test(contingency_table, simulate.p.value = TRUE)

citation("ggplot2")

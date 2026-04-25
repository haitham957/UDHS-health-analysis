#install packages once
install.packages("tidyverse")
install.packages("haven")  #for reading STATA files
install.packages("ggplot2") #for graphs
install.packages("scales")
install.packages("dplyr")

#load the above
library(tidyverse)
library(haven)
library(ggplot2)
library(scales)
library(dplyr)

#importing data for STATA format
data <- read_dta("D:/data/mine certificate/care/up/UGIR7BFL_FF/UGIR7BFL_FF.dta")
head(data)
data1 <- data[ ,c("v012", "v013", "v024", "v025", "v106", "v190", "v201", "v212",
          "v218", "v228", "v501",
          "Anxiety", "Depression",
          "Any_chronic_disease", "Examined_for_cancer",
          "Examined_breast", "Examined_cervix")]

#changing data into R form
data <- as_factor(data)
data1 <- as_factor(data1)

cat("Total respondents:", nrow(data1), "\n")
cat("Total respondents:", ncol(data1), "\n")
summary(data1)

# ============================================================
#  CHART 1 — Respondents by Region
# ============================================================
region_count <- data1 %>%
  count(v024) %>%
  arrange(desc(n)) %>%
  rename(Region = v024, Count = n)

chart1 <- ggplot(region_count, aes(x = reorder(Region, Count), y = Count)) +
  geom_bar(stat = "identity", fill = "#1F5C8B") +
  geom_text(aes(label = comma(Count)), hjust = -0.1, size = 3.5) +
  coord_flip() +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Number of Survey Respondents by Region",
    subtitle = "Uganda Demographic and Health Survey (UDHS 2022)",
    x = "Region",
    y = "Number of Respondents",
    caption = "Source: Uganda Bureau of Statistics (UBOS)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", colour = "#1F5C8B"))

print(chart1)
ggsave("chart1_respondents_by_region.png", chart1, width = 9, height = 6, dpi = 150)
cat("Chart 1 saved.\n")

# ============================================================
#  CHART 2 — Education Level of Women
# ============================================================
educ_count <- data1 %>%
  count(v106) %>%
  mutate(Percent = round(n / sum(n) * 100, 1)) %>%
  rename(Education = v106, Count = n)

chart2 <- ggplot(educ_count, aes(x = reorder(Education, Count), y = Count, fill = Education)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(Percent, "%")), hjust = -0.1, size = 3.5) +
  coord_flip() +
  scale_fill_manual(values = c(
    "0. No education" = "#E87722",
    "1. Primary"      = "#2E86AB",
    "2. Secondary"    = "#1F5C8B",
    "3. Higher"       = "#34A853"
  )) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Education Level of Women Respondents",
    subtitle = "Uganda Demographic and Health Survey (UDHS 2022)",
    x = "Highest Education Level",
    y = "Number of Respondents",
    caption = "Source: Uganda Bureau of Statistics (UBOS)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", colour = "#1F5C8B")
  )

print(chart2)
ggsave("chart2_education_level.png", chart2, width = 9, height = 5, dpi = 150)
cat("Chart 2 saved.\n")


# ============================================================
#  CHART 3 — Age Group Distribution
# ============================================================
age_count <- data1 %>%
  count(v013) %>%
  rename(AgeGroup = v013, Count = n)

chart3 <- ggplot(age_count, aes(x = AgeGroup, y = Count)) +
  geom_bar(stat = "identity", fill = "#2E86AB") +
  geom_text(aes(label = comma(Count)), vjust = -0.4, size = 3.5) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Age Distribution of Women Respondents",
    subtitle = "Uganda Demographic and Health Survey (UDHS 2022)",
    x = "Age Group (Years)",
    y = "Number of Respondents",
    caption = "Source: Uganda Bureau of Statistics (UBOS)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", colour = "#1F5C8B"))

print(chart3)
ggsave("chart3_age_distribution.png", chart3, width = 9, height = 5, dpi = 150)
cat("Chart 3 saved.\n")


# ============================================================
#  CHART 4 — Urban vs Rural Residence
# ============================================================
residence_count <- data1 %>%
  count(v025) %>%
  mutate(Percent = round(n / sum(n) * 100, 1)) %>%
  rename(Residence = v025, Count = n)

chart4 <- ggplot(residence_count, aes(x = Residence, y = Count, fill = Residence)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_text(aes(label = paste0(comma(Count), "\n(", Percent, "%)")),
            vjust = -0.3, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("1. Urban" = "#1F5C8B", "2. Rural" = "#E87722")) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Urban vs Rural Distribution of Respondents",
    subtitle = "Uganda Demographic and Health Survey (UDHS 2022)",
    x = "Residence Type",
    y = "Number of Respondents",
    caption = "Source: Uganda Bureau of Statistics (UBOS)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", colour = "#1F5C8B")
  )

print(chart4)
ggsave("chart4_urban_rural.png", chart4, width = 7, height = 5, dpi = 150)
cat("Chart 4 saved.\n")

# ============================================================
#  CHART 5 — Wealth Index Distribution
# ============================================================
wealth_count <- data1 %>%
  count(v190) %>%
  rename(Wealth = v190, Count = n) %>%
  mutate(Percent = round(Count / sum(Count) * 100, 1))

chart5 <- ggplot(wealth_count, aes(x = Wealth, y = Count)) +
  geom_bar(stat = "identity", fill = "#34A853") +
  geom_text(aes(label = paste0(Percent, "%")), vjust = -0.4, size = 3.5) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Wealth Index of Respondents",
    subtitle = "Uganda Demographic and Health Survey (UDHS 2022)",
    x = "Wealth Quintile",
    y = "Number of Respondents",
    caption = "Source: Uganda Bureau of Statistics (UBOS)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", colour = "#1F5C8B"))

print(chart5)
ggsave("chart5_wealth_index.png", chart5, width = 8, height = 5, dpi = 150)
cat("Chart 5 saved.\n")


# ============================================================
#  CHART 6 — Mental Health: Anxiety & Depression
# ============================================================
mental_health <- data1 %>%
  summarise(
    Anxiety    = sum(Anxiety == 1, na.rm = TRUE),
    Depression = sum(Depression == 1, na.rm = TRUE)
  ) %>%
  pivot_longer(cols = everything(), names_to = "Condition", values_to = "Count") %>%
  mutate(Percent = round(Count / nrow(data1) * 100, 1))

chart6 <- ggplot(mental_health, aes(x = Condition, y = Count, fill = Condition)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_text(aes(label = paste0(comma(Count), "\n(", Percent, "%)")),
            vjust = -0.3, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("Anxiety" = "#E87722", "Depression" = "#C0392B")) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Prevalence of Anxiety and Depression Among Women",
    subtitle = "Uganda Demographic and Health Survey (UDHS 2022)",
    x = "Mental Health Condition",
    y = "Number of Women Affected",
    caption = "Source: Uganda Bureau of Statistics (UBOS)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", colour = "#1F5C8B")
  )

print(chart6)
ggsave("chart6_mental_health.png", chart6, width = 7, height = 5, dpi = 150)
cat("Chart 6 saved.\n")

# ============================================================
#  CHART 7 — Cancer Screening Coverage
# ============================================================
screening <- data1 %>%
  summarise(
    Cervical  = sum(Examined_cervix == "1. Yes", na.rm = TRUE),
    Breast    = sum(Examined_breast == "1. Yes", na.rm = TRUE)
  ) %>%
  pivot_longer(cols = everything(), names_to = "Screening_Type", values_to = "Count") %>%
  mutate(Percent = round(Count / nrow(data1) * 100, 1))

chart7 <- ggplot(screening, aes(x = Screening_Type, y = Percent, fill = Screening_Type)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_text(aes(label = paste0(Percent, "%\n(n=", comma(Count), ")")),
            vjust = -0.3, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("Cervical" = "#1F5C8B", "Breast" = "#9B59B6")) +
  scale_y_continuous(limits = c(0, 25), expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Cancer Screening Coverage Among Women",
    subtitle = "Uganda Demographic and Health Survey (UDHS 2022)",
    x = "Type of Screening",
    y = "Percentage of Women (%)",
    caption = "Source: Uganda Bureau of Statistics (UBOS)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", colour = "#1F5C8B")
  )

print(chart7)
ggsave("chart7_cancer_screening.png", chart7, width = 7, height = 5, dpi = 150)
cat("Chart 7 saved.\n")


# ============================================================
#  SUMMARY STATISTICS (for your write-up)
# ============================================================
cat("\n====== NUMBERS FOR YOUR WRITE-UP ======\n")
cat("Total respondents:", nrow(data1), "\n")
cat("Urban respondents:", sum(data1$v025 == "1. Urban", na.rm=TRUE), "\n")
cat("Rural respondents:", sum(data1$v025 == "2. Rural", na.rm=TRUE), "\n")
cat("Primary education:", sum(data1$v106 == "1. Primary", na.rm=TRUE), "\n")
cat("No education:     ", sum(data1$v106 == "0. No education", na.rm=TRUE), "\n")
cat("Higher education: ", sum(data1$v106 == "3. Higher", na.rm=TRUE), "\n")
cat("With anxiety:     ", sum(data1$Anxiety == 1, na.rm=TRUE), "\n")
cat("With depression:  ", sum(data1$Depression == 1, na.rm=TRUE), "\n")
cat("Cervical screening:", sum(data1$Examined_cervix == "1. Yes", na.rm=TRUE), "\n")
cat("Breast screening:  ", sum(data1$Examined_breast == "1. Yes", na.rm=TRUE), "\n")
cat("Largest region:   ", names(sort(table(data1$v024), decreasing=TRUE))[1], "\n")
cat("Most common age group:", names(sort(table(data1$v013), decreasing=TRUE))[1], "\n")
cat("=======================================\n")

cat("\nAll charts saved! Now open your Word document and insert them.\n")

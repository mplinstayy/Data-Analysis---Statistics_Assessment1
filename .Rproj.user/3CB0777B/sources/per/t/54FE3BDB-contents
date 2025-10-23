install.packages("tidyr")
install.packages("ggplot2")
install.packages("readr")
install.packages("readxl")
library(tidyr)     # contains tools to tidy data
library(ggplot2)   # for plotting
library(readr)     # a package for parsing data
library(readxl)

#----CHANGE TO YOUR DIRECTORY TO FILES-----
my_data_enrol <- read_excel("C:/Users/polin/Documents/R Projects/Assessment1 - Data Analysis/ProviderBasedEnrollmentsPredominantFieldOfStudy.xlsx")
my_data_employm_indust <- read_excel("C:/Users/polin/Documents/R Projects/Assessment1 - Data Analysis/EducationEmployment2025.xlsx", sheet = "INDUST")
my_data_income <- read_excel("C:/Users/polin/Documents/R Projects/Assessment1 - Data Analysis/EducationIncomeAndEarnings2025.xlsx")

#TODO: compare enrolled students number to employed people number in the same field //agriculture, health, education
library(tidyverse)

#filling in 'NA' cells
employm_indust_red <- my_data_employm_indust %>%
  fill(Industry, .direction = "down")
print(employm_indust_red)

#select only the total amount of students enrolled
filtered_enrol <- my_data_enrol %>%
  filter(grepl("Total", Field_of_study))

#select columns containing "total"
filtered_enrol_col <- filtered_enrol %>%
  select(matches("Total|Field_of_study"))

#TODO: compare numbers in enrollment and employment in the same field (Agriculture, Education, Health)
library(scales)

#plotting bar graph of enrolment stats
ggplot(data = filtered_enrol_col, mapping = aes(x = Field_of_study, y = All_levels_Total)) + geom_bar(stat = "identity") + coord_flip() + labs(title = "Enrolment statistics in 2024", x = "Fields", y = "Students") + scale_y_continuous(labels = label_number(big.mark = ",")) + theme_minimal()

#plotting bar graph of employment in 2024
ggplot(data = employm_indust_red, mapping = aes(x = Industry, y = `2024`)) + geom_bar(stat = "identity") + coord_flip() + labs(title = "Employment statistics in 2024", x = "Industries", y = "Employees") + scale_y_continuous(labels = label_number(big.mark = ",")) + theme_minimal()

library(stringr)

#taking number of students - (clean data)
enrol_long <- filtered_enrol_col %>%
  pivot_longer(
    cols = -Field_of_study,
    names_to = "Qualification",
    values_to = "Count"
  ) %>%
  mutate(
    Qualification = str_replace_all(Qualification, "_", " "),
    Qualification = str_trim(Qualification)
  )

#taking number of employed people in 2024
employm_indust_2024 <- employm_indust_red %>%
  select(Industry, `Highest level of qualification`, `2024`) %>%
  rename(Qualification = `Highest level of qualification`, Count = `2024`)

#match industries and fields of study 
install.packages("fuzzyjoin")
library(fuzzyjoin)

matched_indust_enrol <- stringdist_left_join(
  enrol_long,
  employm_indust_2024,
  by = c("Field_of_study" = "Industry"),
  method = "jw",
  max_dist = 0.25,
  distance_col = "match_distance"
)

#mapping industries to the fields of study
field_industry_map <- tribble(
  ~Field_of_study, ~Industry,
  "Agriculture, Environmental and Related Studies: Total", "Agriculture, Forestry, Fishing, Mining and Utilities",
  "Education: Total", "Education and Training",
  "Health: Total", "Health Care and Social Assistance",
  "Food, Hospitality and Personal Services: Total", "Accommodation and Food Services",
  "Engineering and Related Technologies: Total", "Manufacturing",
  "Architecture and Building: Total", "Construction",
  "Management and Commerce: Total", "Other Business Services",
  "Society and Culture: Total", "Other Services",
)

#simplify - grouping qualification types
enrol_long_clean <- enrol_long %>%
  mutate(Qualification_Group = case_when(
    grepl("Doctorate|Masters|Honours|Graduate|Bachelors", Qualification, ignore.case = TRUE) ~ "Bachelors and above",
    grepl("Certificate|Diploma", Qualification, ignore.case = TRUE) ~ "Tertiary certificate or diploma",
    TRUE ~ "Other"
  ))

#summarise enrolment stats
enrol_summary <- enrol_long_clean %>%
  left_join(field_industry_map, by = "Field_of_study") %>%
  group_by(Industry, Qualification_Group) %>%
  summarise(Total_Enrolment = sum(Count, na.rm = TRUE), .groups = "drop")

#summarise employment stats
employment_summary <- employm_indust_2024 %>%
  rename(Qualification_Group = `Qualification`,
         Total_Employment = `Count`) %>%
  filter(Qualification_Group %in% c("Tertiary certificate or diploma", "Bachelors and above"))

#multiply by 100 because data set is in thousands
employment_summary <- employment_summary %>%
  mutate(Total_Employment = Total_Employment * 100)

#compare enrol and empl to see the number difference
compare_enr_empl <- enrol_summary %>%
  full_join(employment_summary, by = c("Industry", "Qualification_Group")) %>%
  mutate(Difference = Total_Enrolment - Total_Employment) %>%
  arrange(Industry, Qualification_Group)


#removing NA fields from industry
compare_enr_empl <- compare_enr_empl %>%
  filter(!is.na(Industry))

#plot difference
ggplot(compare_enr_empl, aes(x = Industry, y = Difference, fill = Qualification_Group)) + geom_bar(stat = "identity", position = "dodge") + coord_flip() + labs(title = "Difference between Enrolment and Employment (2024)", y = "Difference", x = "Industry") + theme_minimal()

#comparing
comparison_totals <- compare_enr_empl %>%
  group_by(Industry) %>%
  summarise(
    Total_Enrolment = sum(Total_Enrolment, na.rm = TRUE),
    Total_Employment = sum(Total_Employment, na.rm = TRUE)
  ) %>%
  pivot_longer(cols = c(Total_Enrolment, Total_Employment), names_to = "Type", values_to = "Count")

#removing NA fields from industry
comparison_clean <- comparison_totals %>%
  filter(!is.na(Industry))

#plotting
ggplot(comparison_clean, aes(x = Industry, y = Count, fill = Type)) + geom_col(position = "dodge") + theme_minimal() + theme(axis.text.x = element_text(angle = 45, hjust = 1)) + labs(title = "Total Enrolment vs Employment by Industry", y = "Count", x = "Industry") + scale_y_continuous(labels = label_number(big.mark = ","))

#----------------------------------------------------
#TODO: weekly income data analysis

#filling in NA fields
income_red <- my_data_income %>%
  fill(Gender, .direction = "down")

#tidy data as long format
income_long <- income_red %>%
  pivot_longer(cols = starts_with("20"), 
               names_to = "Year", 
               values_to = "Income") %>%
  mutate(Year = as.integer(Year))

#plotting based on qualification type and gender
ggplot(income_long, aes(x = Year, y = Income, color = Gender)) +
  geom_line() +
  facet_wrap(~ `Highest level of qualification`) +
  theme_minimal() +
  labs(title = "Income statistics by Gender and Qualification level",
       y = "Weekly Income",
       x = "Year")

#TODO: t test 

#data for t test - income by gender with bachelors and higher from 2010 to 2024
income_t_test_data <- income_long %>%
  filter(Gender %in% c("Female", "Male"), `Highest level of qualification` == "Bachelors degree or higher")

#getting rid of total numbers
income_t_test_data <- income_t_test_data %>%
  filter(Gender %in% c("Female", "Male"))

#t test result - mean (bachelors and higher)
t_test_result <- t.test(Income ~ Gender, data = income_t_test_data)
print("Bachelors and higher - Income")
print(t_test_result)

#------2------
income_t_test_data2 <- income_long %>%
  filter(Gender %in% c("Female", "Male"), `Highest level of qualification` == "No qualifications")

#getting rid of total numbers
income_t_test_data2 <- income_t_test_data2 %>%
  filter(Gender %in% c("Female", "Male"))

#t test result - mean (no qualification)
t_test_result2 <- t.test(Income ~ Gender, data = income_t_test_data2)
print("No qualification - Income")
print(t_test_result2)

#------3------
income_t_test_data3 <- income_long %>%
  filter(Gender %in% c("Female", "Male"), `Highest level of qualification` == "School qualification")

#getting rid of total numbers
income_t_test_data3 <- income_t_test_data3 %>%
  filter(Gender %in% c("Female", "Male"))

#t test result - mean (no qualification)
t_test_result3 <- t.test(Income ~ Gender, data = income_t_test_data3)
print("No qualification - Income")
print(t_test_result3)

#------4------
income_t_test_data4 <- income_long %>%
  filter(Gender %in% c("Female", "Male"), `Highest level of qualification` == "Level 1-3 tertiary certificate")

#getting rid of total numbers
income_t_test_data4 <- income_t_test_data4 %>%
  filter(Gender %in% c("Female", "Male"))

#t test result - mean (no qualification)
t_test_result4 <- t.test(Income ~ Gender, data = income_t_test_data4)
print("Level 1-3 tertiary certificate - Income")
print(t_test_result4)

#------5------
income_t_test_data5 <- income_long %>%
  filter(Gender %in% c("Female", "Male"), `Highest level of qualification` == "Level 4-6 tertiary certificate or diploma")

#getting rid of total numbers
income_t_test_data5 <- income_t_test_data5 %>%
  filter(Gender %in% c("Female", "Male"))

#t test result - mean (no qualification)
t_test_result5 <- t.test(Income ~ Gender, data = income_t_test_data5)
print("Level 4-6 tertiary certificate or diploma - Income")
print(t_test_result5)




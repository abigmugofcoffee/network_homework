library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)

rm(list = ls())
gc()

setwd("C:/Users/oibol/Documents/Social Data Science/Semester 1/Network/project")

df <- read_tsv(
  "soc_table.xls",
  locale = locale(encoding = "Windows-1250"),
  show_col_types = FALSE
)

background_vars <- c(
  paste0("q1_", 1:10),
  paste0("q2_", 1:3),
  paste0("q3_", 1:3)
)

background <- df %>%
  select(id, test_id, all_of(background_vars))

#no missing IDs or duplicate students in classes

class_sizes <- background %>%
  count(test_id, name = "n_students") %>%
  arrange(desc(n_students))

print(class_sizes)
summary(class_sizes$n_students)

hist(class_sizes$n_students)

#Missing

# Remove completely missing background questionnaires

background <- background %>%
  mutate(
    all_missing = if_all(all_of(background_vars), is.na)
  )

# Number of removed students by class
removed_students <- background %>%
  group_by(test_id) %>%
  summarise(
    n_original = n(),
    n_removed = sum(all_missing),
    pct_removed = round(100 * n_removed / n_original, 2),
    .groups = "drop"
  ) %>%
  filter(n_removed > 0) %>%
  arrange(desc(pct_removed))

print(removed_students, n = Inf)

# Total number of removed students
cat("Total students removed:", sum(removed_students$n_removed), "\n")

# Remove students with completely missing background data
background <- background %>%
  filter(!all_missing) %>%
  select(-all_missing)

missing_summary <- background %>%
  summarise(
    across(all_of(background_vars), ~ sum(is.na(.x)))
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  mutate(
    pct_missing = round(100 * n_missing / nrow(background), 2)
  ) %>%
  arrange(desc(n_missing))%>%
  filter(n_missing > 0)

print(missing_summary, n = Inf)

###Flagging classes with low response rate

rr = 0.80
class_coverage <- class_sizes %>%
  rename(n_original = n_students) %>%
  left_join(
    removed_students %>%
      select(test_id, n_removed),
    by = "test_id"
  ) %>%
  mutate(
    n_removed = replace_na(n_removed, 0L),
    n_remaining = n_original - n_removed,
    coverage = n_remaining / n_original,
    low_coverage = coverage < rr
  )
#Replace unrealistic value

background <- background %>%
  mutate(
    q2_3 = if_else(q2_3 == 67, 7, q2_3)
  )

###Transforming q3_1 

# Labels for the eight binary variables

q3_1_vars <- c(
  "own_room",
  "desk",
  "quiet_place",
  "novels",
  "poetry",
  "nonfiction",
  "comics",
  "dictionary"
)

# Split multiple responses into individual codes
q3_1_split <- strsplit(
  replace_na(as.character(background$q3_1), ""),
  split = "|",
  fixed = TRUE
)

q3_1_split <- lapply(q3_1_split, trimws)

# Create binary variables
for (i in seq_along(q3_1_vars)) {
  background[[q3_1_vars[i]]] <- vapply(
    q3_1_split,
    function(x) as.integer(as.character(i) %in% x),
    integer(1)
  )}

background_vars <- c(
  setdiff(background_vars, "q3_1"),
  q3_1_vars
)

#####Descriptives#####

# Variable labels

variable_labels <- c(
  q1_1 = "Mother's education",
  q1_2 = "Father's education",
  q1_3 = "Confidence - parental education",
  q1_4 = "Mother's employment",
  q1_5 = "Father's employment",
  q1_6 = "Mother's occupation",
  q1_7 = "Father's occupation",
  q1_8 = "Response confidence - second item",
  q1_9 = "Mother's reading frequency",
  q1_10 = "Father's reading frequency",
  q2_1 = "Device ownership",
  q2_2 = "Number of bathrooms",
  q2_3 = "Household size",
  q3_2 = "Family conversations about reading",
  q3_3 = "Number of books at home",
  own_room = "Own room",
  desk = "Desk",
  quiet_place = "Quiet place to study",
  novels = "Novels",
  poetry = "Poetry",
  nonfiction = "Nonfiction",
  comics = "Comics",
  dictionary = "Dictionary"
)


# Long-format background data

background_long <- background %>%
  select(id, test_id, all_of(background_vars)) %>%
  mutate(across(all_of(background_vars), as.character)) %>%
  pivot_longer(
    cols = all_of(background_vars),
    names_to = "variable",
    values_to = "response"
  )

# Frequency tables

response_distribution <- background_long %>%
  count(variable, response) %>%
  group_by(variable) %>%
  mutate(
    pct = round(100 * n / sum(n), 2)
  ) %>%
  ungroup() %>%
  mutate(
    label = unname(variable_labels[variable]),
    variable = factor(variable, levels = background_vars)
  ) %>%
  arrange(variable, response)

#Seperate tables for each variable
for (v in background_vars) {
  
  cat("\n", v, "-", variable_labels[v], "\n")
  
  response_distribution %>%
    filter(variable == v) %>%
    select(response, n, pct) %>%
    print()
}

###Visualization###
# Variable groups

education_vars <- c("q1_1", "q1_2")

employment_vars <- c("q1_4", "q1_5")

occupation_vars <- c("q1_6", "q1_7")

material_vars <- c(
  "q2_1", "q2_2", "q2_3",
  "own_room", "desk", "quiet_place"
)

reading_vars <- c(
  "q1_9", "q1_10", "q3_2", "q3_3"
)

book_vars <- c(
  "novels", "poetry", "nonfiction",
  "comics", "dictionary"
)

confidence_vars <- c("q1_3", "q1_8")

plot_distribution <- function(vars, plot_title, ncol = 3) {
  
  response_distribution %>%
    filter(variable %in% vars) %>%
    mutate(
      response = factor(
        response,
        levels = as.character(
          sort(unique(as.numeric(response)))
        )
      )
    ) %>%
    ggplot(aes(x = response, y = pct)) +
    geom_col(fill = "steelblue", width = 0.7) +
    geom_text(
      aes(label = paste0(round(pct, 1), "%")),
      vjust = -0.5,
      size = 3
    ) +
    facet_wrap(
      ~ variable,
      scales = "free_x",
      ncol = ncol,
      labeller = as_labeller(variable_labels)
    ) +
    scale_y_continuous(
      limits = c(0, 100),
      expand = expansion(mult = c(0, 0.1))
    ) +
    labs(
      title = plot_title,
      x = "Response category",
      y = "Students (%)"
    ) +
    theme_minimal()
}

# Parental education
plot_distribution(
  education_vars, "Parental education", ncol = 2
)

# Parental employment
plot_distribution(
  employment_vars, "Parental employment", ncol = 2
)

# Parental occupation
plot_distribution(
  occupation_vars, "Parental occupation", ncol = 2
)

# Material resources
plot_distribution(
  material_vars, "Material resources at home"
)

# Reading environment
plot_distribution(
  reading_vars, "Home reading environment", ncol = 2
)

# Book types
plot_distribution(
  book_vars, "Types of books available at home"
)


####Indices####


#Data preparation

index_input_vars <- c(
  "q1_1", "q1_2", "q1_4", "q1_5",
  "q1_9", "q1_10", "q2_1", "q2_2",
  "q3_2", "q3_3", q3_1_vars
)


# Min-max normalisation using theoretical bounds

normalise <- function(x, min_val, max_val) {
  x <- as.numeric(as.character(x))
  (x - min_val) / (max_val - min_val)
}

# Reverse min-max normalisation

reverse_normalise <- function(x, min_val, max_val) {
  x <- as.numeric(as.character(x))
  (max_val - x) / (max_val - min_val)
}

# Employment recoding
# Assumption: 1 = yes, 2 = no

recode_employment <- function(x) {
  case_when(
    as.character(x) == "1" ~ 1,
    as.character(x) == "2" ~ 0,
    TRUE ~ NA_real_
  )
}

background_indices <- background %>%
  mutate(
    # Parental education
    mother_edu = normalise(q1_1, 1, 5),
    father_edu = normalise(q1_2, 1, 5),
    
    # Parental employment
    mother_employed = recode_employment(q1_4),
    father_employed = recode_employment(q1_5),
    
    # Material resources
    device = as.numeric(as.character(q2_1)),
    bathrooms = normalise(q2_2, 0, 3),
    
    # Parental reading frequency
    mother_reading = reverse_normalise(q1_9, 1, 4),
    father_reading = reverse_normalise(q1_10, 1, 4),
    
    # Home reading environment
    books = normalise(q3_3, 1, 5),
    reading_conversations = reverse_normalise(q3_2, 1, 4)
  )

#Socioeconomic background index

background_indices <- background_indices %>%
  mutate(
    # Education domain
    education_domain = (mother_edu + father_edu) / 2,
    
    # Employment domain
    employment_domain = (mother_employed +
                           father_employed) / 2,
    
    # Study-space amenities
    study_amenities = (own_room + desk + quiet_place) / 3,
    
    # Material resources domain
    material_domain = (device + bathrooms +
                         study_amenities) / 3,
    
    # Final SES index
    SES_raw = (education_domain +
                 employment_domain +
                 material_domain) / 3
  )

# Home cultural and reading environment index

background_indices <- background_indices %>%
  mutate(
    # Parental reading domain
    parental_reading_domain = (mother_reading +
                                 father_reading) / 2,
    
    # Book quantity domain
    book_quantity_domain = books,
    
    # Book variety domain
    book_variety_domain = (novels + poetry +
                             nonfiction + comics +
                             dictionary) / 5,
    
    # Reading conversations domain
    conversation_domain = reading_conversations,
    
    # Final cultural index
    CULT_raw = (parental_reading_domain +
                  book_quantity_domain +
                  book_variety_domain +
                  conversation_domain) / 4
  )


domain_vars <- c(
  "education_domain",
  "employment_domain",
  "material_domain",
  "parental_reading_domain",
  "book_quantity_domain",
  "book_variety_domain",
  "conversation_domain"
)

index_vars <- c("SES_raw", "CULT_raw")

index_summary <- background_indices %>%
  select(all_of(c(domain_vars, index_vars))) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(variable) %>%
  summarise(
    min = min(value),
    q25 = quantile(value, 0.25),
    median = median(value),
    mean = mean(value),
    q75 = quantile(value, 0.75),
    max = max(value),
    sd = sd(value),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

print(index_summary, n = Inf)


background_indices %>%
  select(all_of(domain_vars)) %>%
  pivot_longer(
    everything(),
    names_to = "domain",
    values_to = "score"
  ) %>%
  ggplot(aes(x = score)) +
  geom_histogram(
    binwidth = 0.05,
    boundary = 0,
    fill = "steelblue",
    color = "white"
  ) +
  facet_wrap(~ domain, ncol = 3, scales = "free_y") +
  scale_x_continuous(
    breaks = seq(0, 1, 0.25),
    limits = c(0, 1)
  ) +
  labs(
    title = "Distribution of index domains",
    x = "Domain score",
    y = "Number of students"
  ) +
  theme_minimal()


background_indices %>%
  select(SES_raw, CULT_raw) %>%
  pivot_longer(
    everything(),
    names_to = "index",
    values_to = "score"
  ) %>%
  ggplot(aes(x = score, fill = index)) +
  geom_histogram(
    binwidth = 0.05,
    boundary = 0,
    color = "white"
  ) +
  facet_wrap(
    ~ index,
    ncol = 2,
    labeller = as_labeller(c(
      SES_raw = "Socioeconomic background",
      CULT_raw = "Cultural and reading environment"
    ))
  ) +
  scale_x_continuous(
    breaks = seq(0, 1, 0.25),
    limits = c(0, 1)
  ) +
  scale_fill_manual(
    values = c(
      SES_raw = "steelblue",
      CULT_raw = "darkseagreen4"
    )
  ) +
  labs(
    title = "Distribution of family-background indices",
    x = "Index score",
    y = "Number of students"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

background_indices %>%
  summarise(
    SES_zero = sum(SES_raw == 0),
    SES_one = sum(SES_raw == 1),
    CULT_zero = sum(CULT_raw == 0),
    CULT_one = sum(CULT_raw == 1)
  )


#Pooled standardisation

background_indices <- background_indices %>%
  ungroup() %>%
  mutate(
    SES_z = as.numeric(scale(SES_raw)),
    CULT_z = as.numeric(scale(CULT_raw))
  )

background_indices %>%
  summarise(
    SES_mean = mean(SES_z),
    SES_sd = sd(SES_z),
    CULT_mean = mean(CULT_z),
    CULT_sd = sd(CULT_z)
  )

#Saving neccesary datasets
saveRDS(
  background_indices,
  "background_indices_full.rds"
)

background_indices_clean <- background_indices %>%
  select(
    id,
    test_id,
    all_of(background_vars),
    SES_z,
    CULT_z
  )

saveRDS(
  background_indices_clean,
  "background_indices_clean.rds"
)

saveRDS(
  class_coverage,
  "class_coverage.rds"
)

# style guide: tidyverse
# lead author: Oscar Arroyo-Mejia
# reviewer:

library(tidyverse)

# data folder

data_dir <- "foodata"

# import data

food <- read_csv(file.path(data_dir, "food.csv"))

food_nutrient <- read_csv(
  file.path(data_dir, "food_nutrient.csv"),
  col_types = cols(footnote = col_character())
)

nutrient <- read_csv(file.path(data_dir, "nutrient.csv"))

food_category <- read_csv(file.path(data_dir, "food_category.csv"))

foundation_food <- read_csv(file.path(data_dir, "foundation_food.csv"))

food_attribute <- read_csv(file.path(data_dir, "food_attribute.csv"))

# filter foundation foods and join food categories

foods <- food |>
  filter(data_type == "foundation_food") |>
  semi_join(foundation_food, by = "fdc_id") |>
  select(fdc_id, food_name = description, food_category_id) |>
  left_join(
    food_category |>
      select(food_category_id = id, category = description),
    by = "food_category_id"
  )

# extract additional food descriptions

food_descriptions <- food_attribute |>
  filter(
    name == "FoodOn Ontology Name For FDC Item",
    !is.na(value)
  ) |>
  select(fdc_id, value) |>
  distinct() |>
  group_by(fdc_id) |>
  summarize(
    ontology_description = paste(sort(unique(value)), collapse = "; "),
    .groups = "drop"
  )

# join additional food descriptions

foods <- foods |>
  left_join(food_descriptions, by = "fdc_id")

# extract protein, calorie, and fat measurements

nutrient_values <- food_nutrient |>
  semi_join(foods, by = "fdc_id") |>
  inner_join(
    nutrient |>
      filter(
        (id %in% c(1003, 1004, 1257, 1258, 1292, 1293) &
           unit_name == "G") |
          (id == 2047 & unit_name == "KCAL")
      ) |>
      select(nutrient_id = id),
    by = "nutrient_id"
  ) |>
  select(fdc_id, nutrient_id, amount) |>
  mutate(
    nutrient_id = case_when(
      nutrient_id == 1003 ~ "protein_g",
      nutrient_id == 2047 ~ "calories_kcal",
      nutrient_id == 1004 ~ "total_fat_g",
      nutrient_id == 1257 ~ "trans_fat_g",
      nutrient_id == 1258 ~ "saturated_fat_g",
      nutrient_id == 1292 ~ "monounsaturated_fat_g",
      nutrient_id == 1293 ~ "polyunsaturated_fat_g"
    )
  )

# check for duplicate nutrient measurements

stopifnot(!anyDuplicated(
  nutrient_values[c("fdc_id", "nutrient_id")]
))

# separate nutrient measurements into individual columns

nutrient_wide <- nutrient_values |>
  pivot_wider(
    names_from = nutrient_id,
    values_from = amount
  )

# join data and remove missing or invalid protein and calorie measurements

protein_data <- foods |>
  left_join(nutrient_wide, by = "fdc_id") |>
  filter(
    !is.na(protein_g),
    !is.na(calories_kcal),
    protein_g >= 0,
    calories_kcal > 0
  ) |>
  mutate(
    protein_per_100_calories = protein_g / calories_kcal * 100,
    unsaturated_fat_g = monounsaturated_fat_g + polyunsaturated_fat_g
  ) |>
  select(
    fdc_id,
    food_name,
    category,
    ontology_description,
    protein_g,
    calories_kcal,
    protein_per_100_calories,
    total_fat_g,
    saturated_fat_g,
    trans_fat_g,
    monounsaturated_fat_g,
    polyunsaturated_fat_g,
    unsaturated_fat_g
  )

# establish daily fat reference values in grams

daily_total_fat <- 78
daily_saturated_fat <- 20

# calculate percentages of daily fat reference values

protein_data <- protein_data |>
  mutate(
    total_fat_dv = total_fat_g / daily_total_fat * 100,
    saturated_fat_dv = saturated_fat_g / daily_saturated_fat * 100,
    unsaturated_fat_total_dv = unsaturated_fat_g / daily_total_fat * 100,
    trans_fat_total_dv = trans_fat_g / daily_total_fat * 100
  )

# combine available food descriptions

protein_data <- protein_data |>
  mutate(
    preparation_description = str_to_lower(
      paste(food_name, coalesce(ontology_description, ""))
    )
  )

# identify preparation descriptors

protein_data <- protein_data |>
  mutate(
    raw = str_detect(
      preparation_description,
      "\\b(raw|uncooked)\\b"
    ),
    cooked = str_detect(
      preparation_description,
      "\\b(cooked|boiled|roasted|baked|fried|grilled|steamed|broiled|poached|simmered|braised)\\b"
    ),
    dried = str_detect(
      preparation_description,
      "\\b(dried|dehydrated)\\b"
    ),
    unheated = str_detect(
      preparation_description,
      "\\bunheated\\b"
    ),
    processed = str_detect(
      preparation_description,
      "\\b(canned|pasteurized|puffed|frozen|freeze-dried|smoked|cured|fermented|pickled)\\b"
    )
  )

# classify available preparation descriptions

protein_data <- protein_data |>
  mutate(
    preparation = case_when(
      raw + cooked + dried + unheated > 1 ~ "multiple descriptors",
      raw ~ "raw or uncooked",
      cooked ~ "cooked",
      dried ~ "dried",
      unheated ~ "unheated",
      processed ~ "other processing specified",
      TRUE ~ "unspecified"
    )
  ) |>
  select(
    -preparation_description,
    -raw,
    -cooked,
    -dried,
    -unheated,
    -processed
  )

# identify availability of fat measurements

protein_data <- protein_data |>
  mutate(
    fat_measurements = case_when(
      !is.na(total_fat_g) &
        !is.na(saturated_fat_g) &
        !is.na(unsaturated_fat_g) &
        !is.na(trans_fat_g) ~ "complete",
      !is.na(total_fat_g) &
        is.na(saturated_fat_g) &
        is.na(monounsaturated_fat_g) &
        is.na(polyunsaturated_fat_g) &
        is.na(trans_fat_g) ~ "total fat only",
      TRUE ~ "incomplete"
    )
  )

# summarize preparation methods

preparation_summary <- protein_data |>
  count(preparation) |>
  mutate(percentage = n / sum(n) * 100)

print(preparation_summary)

# summarize preparation methods by food category

category_preparation <- protein_data |>
  count(category, preparation)

print(category_preparation, n = Inf)

# investigate the effect of excluding raw foods

raw_summary <- protein_data |>
  group_by(category) |>
  summarize(
    total_foods = n(),
    raw_foods = sum(preparation == "raw or uncooked"),
    remaining_foods = total_foods - raw_foods,
    percent_excluded = raw_foods / total_foods * 100,
    .groups = "drop"
  )

print(raw_summary, n = Inf)

# summarize availability of fat measurements

fat_availability <- protein_data |>
  count(fat_measurements) |>
  mutate(percentage = n / sum(n) * 100)

print(fat_availability)

# summarize fat measurement availability by food category

category_fat_availability <- protein_data |>
  group_by(category) |>
  summarize(
    total_foods = n(),
    total_fat_available = sum(!is.na(total_fat_g)),
    saturated_fat_available = sum(!is.na(saturated_fat_g)),
    unsaturated_fat_available = sum(!is.na(unsaturated_fat_g)),
    trans_fat_available = sum(!is.na(trans_fat_g)),
    complete_measurements = sum(fat_measurements == "complete"),
    percent_complete = complete_measurements / total_foods * 100,
    .groups = "drop"
  )

print(category_fat_availability, n = Inf, width = Inf)

# check cleaned data

print(head(protein_data))

print(nrow(foods))

print(nrow(protein_data))

print(nrow(foods) - nrow(protein_data))

# check missing values and duplicate foods

print(colSums(is.na(protein_data)))

stopifnot(!anyDuplicated(protein_data$fdc_id))

# check missing fat measurements

fat_summary <- protein_data |>
  summarize(
    missing_total_fat = sum(is.na(total_fat_g)),
    missing_saturated_fat = sum(is.na(saturated_fat_g)),
    missing_unsaturated_fat = sum(is.na(unsaturated_fat_g)),
    missing_trans_fat = sum(is.na(trans_fat_g))
  )

print(fat_summary)

# identify excluded foods

excluded_foods <- foods |>
  anti_join(protein_data, by = "fdc_id") |>
  left_join(nutrient_wide, by = "fdc_id")

# investigate reasons for exclusion

excluded_summary <- excluded_foods |>
  summarize(
    missing_protein = sum(is.na(protein_g)),
    missing_calories = sum(is.na(calories_kcal)),
    zero_calories = sum(calories_kcal == 0, na.rm = TRUE),
    negative_protein = sum(protein_g < 0, na.rm = TRUE),
    negative_calories = sum(calories_kcal < 0, na.rm = TRUE)
  )

print(excluded_summary)

# export cleaned data

write_csv(
  protein_data,
  file.path(data_dir, "protein_data.csv")
)
# style guide: tidyverse
# lead author: Oscar Arroyo-Mejia
# reviewer:

library(tidyverse)

# locate data folder

data_dir <- if (dir.exists("foodata")) "foodata" else "../foodata"

# import data

food <- read_csv(file.path(data_dir, "food.csv"))

food_nutrient <- read_csv(
  file.path(data_dir, "food_nutrient.csv"),
  col_types = cols(footnote = col_character())
)

nutrient <- read_csv(file.path(data_dir, "nutrient.csv"))

food_category <- read_csv(file.path(data_dir, "food_category.csv"))

foundation_food <- read_csv(file.path(data_dir, "foundation_food.csv"))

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

# extract protein and calorie measurements

nutrient_values <- food_nutrient |>
  semi_join(foods, by = "fdc_id") |>
  inner_join(
    nutrient |>
      filter(
        (id == 1003 & unit_name == "G") |
          (id == 2047 & unit_name == "KCAL")
      ) |>
      select(nutrient_id = id),
    by = "nutrient_id"
  ) |>
  select(fdc_id, nutrient_id, amount) |>
  mutate(
    nutrient_id = if_else(
      nutrient_id == 1003, "protein_g", "calories_kcal"
    )
  )

# check for duplicate nutrient measurements

stopifnot(!anyDuplicated(
  nutrient_values[c("fdc_id", "nutrient_id")]
))

# separate protein and calories into individual columns

nutrient_wide <- nutrient_values |>
  pivot_wider(
    names_from = nutrient_id,
    values_from = amount
  )

# join data and remove missing or invalid measurements

protein_data <- foods |>
  left_join(nutrient_wide, by = "fdc_id") |>
  filter(
    !is.na(protein_g),
    !is.na(calories_kcal),
    protein_g >= 0,
    calories_kcal > 0
  ) |>
  mutate(
    protein_per_100_calories = protein_g / calories_kcal * 100
  ) |>
  select(
    fdc_id,
    food_name,
    category,
    protein_g,
    calories_kcal,
    protein_per_100_calories
  )

# check cleaned data

print(head(protein_data))

print(nrow(foods))

print(nrow(protein_data))

print(nrow(foods) - nrow(protein_data))

# check missing values and duplicate foods

print(colSums(is.na(protein_data)))

print(sum(duplicated(protein_data$fdc_id)))

# summarize protein density

print(summary(protein_data$protein_per_100_calories))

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

# check foods with highest protein density

highest_protein <- protein_data |>
  arrange(desc(protein_per_100_calories)) |>
  head(10)

print(highest_protein)

# check foods with lowest protein density

lowest_protein <- protein_data |>
  arrange(protein_per_100_calories) |>
  head(10)

print(lowest_protein)

# investigate unusually high protein density

unusual_ratios <- protein_data |>
  filter(protein_per_100_calories > 25)

print(unusual_ratios)

# export cleaned data

write_csv(
  protein_data,
  file.path(data_dir, "protein_data.csv")
)
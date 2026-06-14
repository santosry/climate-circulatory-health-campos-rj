# ==============================================================================
# _population.R
# Fixed population denominators used for rate calculations
# ==============================================================================

population_total <- 483540

population_sex <- tibble(
  sex = c("Male", "Female"),
  population = c(230456, 253084)
)

population_race <- tibble(
  race_color = c("White", "Black", "Mixed race", "Asian", "Indigenous"),
  population = c(203487, 85408, 193892, 360, 363)
)

population_age <- tibble(
  age_grupo = c("0-14", "15-59", "60+"),
  population = c(
    95107,
    population_total - (95107 + 82566),
    82566
  )
)

p_values <- numeric(0)
registro_testes_chi_square <- tibble()



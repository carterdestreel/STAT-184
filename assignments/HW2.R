


library(dplyr)
library(tidyr)
library(tibble)
library(readr)
library(stringr)
library(forcats)
library(purrr)

# problem 1

sales_raw <- tibble(
    sale_id = 1:8,
    customer_id = c("C1", "C2", "C1", 'C3', "C2", "C4", "C5", "C2"),
    item_raw = c(" Pen", "PEN ", "Notebook", " pen ", 
                 "FOLDER", "Folder ", " ERASER ", "pen"),
    amount_raw = c("$10.00", "$20.00", NA, "$15.00", 
                   "$30.00", "$25.00", NA, "$20.00"),
    discount_raw = c("0%", "10%", "5%", "0%", "20%", "10%", "0%", "0%"),
    code_raw = c("ST-101", "ON-102", "ST-103", "ON-104", 
                 "bad", "ST-106", "ON-107X", "on-108"),
    tags = c("gift;urgent", "online", "gift", "member", 
             "online;member", "gift", "member", "gift;member")
)

head(sales_raw)


# part a
sales_clean <- sales_raw |>
  mutate(
    item_clean = str_to_lower(str_squish(item_raw)),
    amount = parse_number(amount_raw),
    discount_rate = parse_number(discount_raw) / 100,
    net_amount = amount * (1 - discount_rate),
    size = case_when(
      is.na(net_amount) ~ "unrecorded",
      net_amount >= 20 ~ "large",
      TRUE ~ "small"
    )
  )

print(sales_clean |>
        select(sale_id, item_clean, amount, discount_rate, net_amount, size))



# part b
sales_codes <- sales_clean |>
  mutate(
    code_clean = str_to_upper(str_trim(code_raw)),
    valid_code = str_detect(code_clean, "^(ST|ON)-[0-9]{3}$")
  )

invalid_codes <- sales_codes |>
  filter(!valid_code) |>
  select(sale_id, code_raw, code_clean)

print(invalid_codes)

valid_code_parts <- sales_codes |>
  filter(valid_code) |>
  separate_wider_delim(code_clean, delim = "-", names = c("channel", "number"))

print(valid_code_parts |>
        mutate(code_clean = str_to_upper(str_trim(code_raw))) |>
        select(sale_id, code_clean, channel, number))

sale_tags <- sales_clean |>
  select(sale_id, tags) |>
  separate_longer_delim(tags, delim = ';')

print(sale_tags)

# separate_wider_delim makes columns go right and separate_longer_delim splits it into multiple rows downwards


# part c
customer_summary <- sales_clean |>
  summarise(
    sales_n = n(),
    known_n = sum(!is.na(net_amount)),
    large_n = sum(!is.na(net_amount) & net_amount >= 20),
    large_share = if (sum(!is.na(net_amount)) == 0) NA_real_
                  else sum(!is.na(net_amount) & net_amount >= 20) /
                       sum(!is.na(net_amount)), .by = customer_id
  ) |>
  ungroup() |>
  arrange(customer_id)

print(customer_summary)

# c1 large_share is 0/1 = 0 because only 1 sale had a known amount and it was under 20

sales_factors <- sales_clean |>
  mutate(
    item_factor = fct_infreq(factor(item_clean)),
    item_group = fct_lump_n(factor(item_clean), n = 2, other_level = "Other")
  )

print(levels(sales_factors$item_factor))
print(table(sales_factors$item_factor))
print(levels(sales_factors$item_group))
print(table(sales_factors$item_group))

# fct_infreq) sorts by frequency without combining anything while fct_lump_n() puts smaller ones into other

# problem 2

reports_raw <- tibble(
    form = c("A", "A", "A", "B", "B", "B"),
    line = c(1, 2, 3, 1, 2, 3),
    customer_id = c("C1", NA, "C2", "C3", NA, "C4"),
    round = c(1, 3, 1, 1, 2, 1),
    primary_amount = c(10, -999, 20, NA, 0, 30),
    backup_amount = c(NA, 15, 25, NA, 99, NA)
)

customers <- tibble(
    customer_id = c("C1", "C2", "C3", "C5"),
    region = c("North", "South", NA, "West")
)

#summary(reports_raw)


# part a
reports_labeled <- reports_raw |>
  arrange(form, line) |>
  group_by(form) |>
  fill(customer_id, .direction = "down") |>
  ungroup()

reports_clean <- reports_labeled |>
  mutate(
    primary_clean = na_if(primary_amount, -999),
    amount = coalesce(primary_clean, backup_amount)
  )

print(reports_clean |>
        select(form, lne, customer_id, round,
               primary_amount, backup_amount, amount))

# coalesce checks primary first and uses backup if primary is NA. We keep 0 is kept becasue its not missing

reports_complete <- reports_clean |>
  select(customer_id, round, amount) |>
  mutate(recorded_row = TRUE) |>
  complete(nesting(customer_id), round = 1:3,
           fill = list(recorded_row = FALSE))

print(reports_complete)

completon_counts <- tibble(
    original_rows = nrow(reports_clean),
    added_rows = nrow(reports_complete) - nrow(reports_clean),
    missing_amounts_before = sum(is.na(reports_clean$amount)),
    missing_amounts_after = sum(is.na(reports_complete$amount))
)

print(completon_counts)

# explicit missing is c3 round 1 having NA, implicit missing row is c1 while round 2 not being submitted at all


# part b
customerid_checker <- customers |>
  summarise(
    missing_ids = sum(is.na(customer_id)),
    duplicated_ids = sum(duplicated(customer_id))
  )

print(customerid_checker)
print(customers |> count(customer_id) |> filter(is.na(customer_id) | n > 1))

report_key_duplicates <- reports_clean |>
  count(customer_id, round) |>
  filter(n > 1)

print(report_key_duplicates)

customers_marked <- customers |>
  mutate(customer_found = TRUE)

reports_joined <- reports_clean |>
  left_join(customers_marked,
            by = join_by(customer_id),
            relationship = "many-to-one",
            na_matches = "never") |>
  mutate(customer_found = coalesce(customer_found, FALSE))

print(reports_joined |>
        select(customer_id, round, amount, region, customer_found))

only_in_reports <- reports_clean |>
  distinct(customer_id) |>
  anti_join(customers |> distinct(customer_id),
            by = join_by(customer_id), na_matches = "never")

only_in_customers <- customers |>
  distinct(customer_id) |>
  anti_join(reports_clean |> distinct(customer_id),
            by = join_by(customer_id), na_matches = "never")

print(only_in_reports)
print(only_in_customers)

# c3 has customer_found true but region is NA so metadata row exists but region is blank, c4 has customer_found false so not there


# part c
reports_duplicated <- reports_clean |>
  left_join(customers_bad,
            by = join_by(customer_id),
            relationship = "many-to-many",
            na_matches = "never")

join_comparison <- tibble(
  version = c("before", "after"),
  rows = c(nrow(reports_clean), nrow(reports_duplicated)),
  total_amount = c(sum(reports_clean$amount, na.rm = TRUE),
                   sum(reports_duplicated$amount, na.rm = TRUE))
)

print(join_comparison)
print(reports_duplicated |>
        count(customer_id, round) |>
        filter(n > 1))

# many to many duplicates rows and brings up the total amount. While many to one errors out.

reports_wide <- reports_complete |>
  select(customer_id, round, amount) |>
  pivot_wider(names_from = round, values_from = amount,
              names_prefix = "round_") |>
  arrange(customer_id)

print(reports_wide)

back_to_long <- reports_wide |>
  pivot_longer(cols = starts_with("round_"),
               names_to = "round", values_to = "amount",
               values_drop_na = TRUE)

print(nrow(back_to_long))

# dropping missing values just gets rid of the NA's, it doesnt bring back the actual missing data

# problem 3

# part a
two_sample_t <- function(x, y, equal_var = FALSE, alpha = 0.05) {
  nx <- length(x)
  ny <- length(y)
  mean_x <- mean(x)
  mean_y <- mean(y)
  var_x <- var(x)
  var_y <- var(y)

  if (equal_var) {
    pooled_var <- ((nx - 1) * var_x + (ny - 1) * var_y) / (nx + ny - 2)
    se <- sqrt(pooled_var * (1 / nx + 1 / ny))
    df <- nx + ny - 2
    method = 'Pooled'
  } else {
    se <- sqrt(var_x / nx + var_y / ny)
    df <- (var_x / nx + var_y / ny)^2 /
      ((var_x / nx)^2 / (nx - 1) + (var_y / ny)^2 / (ny - 1))
    method = "Welch"
  }

  t_stat <- (mean_x - mean_y) / se
  p_value <- 2 * pt(abs(t_stat), df = df, lower.tail = FALSE)
  
  list(
    method = method, 
    t_stat = t_stat, 
    df = df,
    p_value = p_value, 
    reject = (p_value < alpha)
  )
}

x_check <- c(12, 15, 14, 10, 13)
y_check <- c(9, 11, 8, 10, 7, 12, 9, 8)

welch_result <- two_sample_t(x_check, y_check)
pooled_result <- two_sample_t(x_check, y_check, equal_var = TRUE)

print(welch_result)
print(pooled_result)

welch_reference <- t.test(x_check, y_check, var.equal = FALSE)
pooled_reference <- t.test(x_check, y_check, var.equal = TRUE)

verification <- tibble(
  method = c("Welch", "Pooled"),
  t_difference = c(abs(welch_result$t_stat - unname(welch_reference$statistic)),
                   abs(pooled_result$t_stat - unname(pooled_reference$statistic))),
  df_difference = c(abs(welch_result$df - unname(welch_reference$parameter)),
                    abs(pooled_result$df - unname(pooled_reference$parameter))),
  p_difference = c(abs(welch_result$p_value - welch_reference$p.value),
                   abs(pooled_result$p_value - pooled_reference$p.value))
) |>
  mutate(all_below_1e8 = t_difference < 1e-8 &
           df_difference < 1e-8 & p_difference < 1e-8)

print(verification)



# part b
B <- 1000
n_x <- 20
n_y <- 40
alpha <- 0.05

scenarios <- data.frame(
    scenario = c("equal_null", "unequal_null", 'equal_shift', "unequal_shift"),
    mean_x = c(0, 0, 0, 0),
    mean_y = c(0, 0, 1, 1),
    sd_x = c(1, 3, 1, 3),
    sd_y = c(1, 1, 1, 1)
)

set.seed(2026)

simulation_rows <- vector("list", nrow(scenarios) * B * 2)
k <- 1L

for (i in seq_len(nrow(scenarios))) {
  for (b in seq_len(B)) {
    x <- rnorm(n_x, mean = scenarios$mean_x[i], sd = scenarios$sd_x[i])
    y <- rnorm(n_y, mean = scenarios$mean_y[i], sd = scenarios$sd_y[i])

    for (assume_equal in c(FALSE, TRUE)) {
      result <- two_sample_t(x, y, equal_var = assume_equal, alpha = alpha)
      simulation_rows[[k]] <- tibble(
        scenario = scenarios$scenario[i], 
        replicate = b,
        method = result$method, 
        t_stat = result$t_stat,
        df = result$df, 
        p_value = result$p_value, 
        reject = result$reject
      )
      k <- k + 1L
    }
  }
}

simulation_results <- bind_rows(simulation_rows)

print(head(simulation_results, 6))
print(nrow(simulation_results))

simulation_summary <- simulation_results |>
  group_by(scenario, method) |>
  summarise(
    mean_t = mean(t_stat), 
    sd_t = sd(t_stat),
    rejection_rate = mean(reject),
    .groups = "drop"
  ) |>
  arrange(scenario, method)

print(simulation_summary |>
        mutate(across(c(mean_t, sd_t, rejection_rate), ~ round(.x, 3))))

# Report:
# Both tests reject around 5% under null which is type 1 error. 
# Pooled test rejects too much when variance is differnt while welch handles it better. 
# Power goes up when means are different. So the higher power isnt always better if type 1 error is messed up.
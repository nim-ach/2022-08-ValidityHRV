# Cargamos los paquetes ---------------------------------------------------

library(data.table)
library(gtsummary)
library(gt)

# Cargamos los datos
data("sft_protocol")
sft_protocol <- as.data.table(sft_protocol)


# Generamos tabla con descriptivos ----------------------------------------

table_data <- sft_protocol[, list(sex, age, f1_weight,
                    f1_height, f1_fat_total,
                    f1_body_water, f1_bone_mass,
                    f1_muscle_total)]

table_data[, sex := `levels<-`(sex, c("Female", "Male"))]

names(table_data) <- c("sex", "Age", "Weight",
                       "Height", "Body fat",
                       "Body water",  "Bone mass",
                       "Muscle mass")

gt_tbl <- tbl_summary(table_data,
                    by = sex,
                    missing = "no",
                    statistic = all_continuous() ~ "{mean} ± {sd}") |>
  add_overall() |>
  add_difference(test = all_continuous() ~ "smd")

tbl <- as_gt(x = gt_tbl) |>
  gt::tab_spanner(label = md("**Sex**"), columns = 8:9) |>
  gt::tab_spanner(label = md("**Comparison**"), columns = 10:13)

print(tbl)

saveRDS(tbl, "manuscript/tables/table-1.RDS")
gtsave(tbl, filename = "manuscript/tables/table-1.pdf")
gtsave(tbl, filename = "manuscript/tables/table-1.html")

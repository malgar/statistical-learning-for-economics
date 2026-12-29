# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
#
# Creates data/motor_insurance.csv, the file used in the labs of Units 4, 6 and 7.
#
# The data are not included with this material. They are downloaded from their source,
# the R package CASdatasets (Dutang and Charpentier, licence GPL >= 2):
# objects pg17trainpol (policies) and pg17trainclaim (claims), a French motor portfolio.
# Base R only. Run it once, from the folder that contains data/.

base_url <- "https://raw.githubusercontent.com/dutangc/CASdatasets/master/data/"
dir.create("data", showWarnings = FALSE)
for (f in c("pg17trainpol.rda", "pg17trainclaim.rda")) {
  path <- file.path(tempdir(), f)
  download.file(paste0(base_url, f), path, mode = "wb", quiet = TRUE)
  load(path)
}

# 1. Policies: keep the columns we use and give them readable names --------------
new_names <- c(
  id_client = "client_id", id_vehicle = "vehicle_id", pol_bonus = "bonus_malus",
  pol_coverage = "coverage", pol_duration = "policy_years",
  pol_sit_duration = "years_since_change", pol_pay_freq = "payment_frequency",
  pol_payd = "pay_as_you_drive", pol_usage = "vehicle_use",
  drv_drv2 = "has_second_driver", drv_age1 = "driver_age", drv_sex1 = "driver_sex",
  drv_age_lic1 = "licence_years", drv_age2 = "driver2_age", drv_sex2 = "driver2_sex",
  drv_age_lic2 = "licence_years2", vh_age = "vehicle_age", vh_make = "make",
  vh_fuel = "fuel", vh_type = "vehicle_type", vh_cyl = "engine_cc",
  vh_din = "engine_power_hp", vh_speed = "max_speed_kmh",
  vh_value = "vehicle_value_eur", vh_weight = "vehicle_weight_kg"
)
policies <- pg17trainpol[, names(new_names)]
names(policies) <- new_names
is_label <- sapply(policies, is.factor)
policies[is_label] <- lapply(policies[is_label], as.character)

# 2. Repairs ----------------------------------------------------------------------
# No second driver: age 0 and blank sex mean "does not apply"
no_second <- policies$has_second_driver == "No"
policies[no_second, c("driver2_age", "driver2_sex", "licence_years2")] <- NA
policies$driver2_sex[policies$driver2_sex %in% ""] <- NA
# A licence cannot be older than the driver's 17th birthday
policies$licence_years[which(policies$licence_years > policies$driver_age - 17)] <- NA
# Zero is not a price and not an engine size
policies$vehicle_value_eur[which(policies$vehicle_value_eur <= 0)] <- NA
policies$engine_cc[which(policies$engine_cc <= 0)] <- NA
# One policy has no vehicle age
policies <- policies[!is.na(policies$vehicle_age), ]
# vehicle_weight_kg keeps its zeros: they mean "not recorded"

# 3. Claims: one row per policy ---------------------------------------------------
policy_key <- paste(policies$client_id, policies$vehicle_id)
claim_key <- factor(paste(pg17trainclaim$id_client, pg17trainclaim$id_vehicle),
                    levels = policy_key)
amount <- pg17trainclaim$claim_amount
policies$n_claims <- as.integer(table(claim_key))
total <- tapply(amount, claim_key, sum)
paid <- tapply(pmax(amount, 0), claim_key, sum)
policies$claim_total_eur <- as.numeric(ifelse(is.na(total), 0, total))
policies$claim_paid_eur <- as.numeric(ifelse(is.na(paid), 0, paid))
policies$had_claim <- as.integer(policies$n_claims > 0)

# 4. Save --------------------------------------------------------------------------
policies <- policies[order(policies$client_id, policies$vehicle_id, method = "radix"), ]
write.csv(policies, "data/motor_insurance.csv", row.names = FALSE, na = "")
cat("data/motor_insurance.csv:", nrow(policies), "policies,", ncol(policies), "columns\n")

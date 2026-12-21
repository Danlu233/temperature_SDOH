library(here)
library(dplyr)
library(tidyr)
library(ggplot2)

#### exposure response curves ####

dat = read.csv(here("results","curves.csv")) %>%
  mutate(x = x * 100)

p <- ggplot(data = dat) + geom_hline(aes(yintercept = 1), lty = 2) + 
  geom_line(aes(x = x, y = OR, color = type), lwd = 1) +
  geom_ribbon(aes(x = x, ymin = low, ymax = high, fill = type), alpha=0.2) +
  geom_line(aes(x = x, y = OR, color = type), lwd = 1) +
  geom_ribbon(aes(x = x, ymin = low, ymax = high, fill = type), alpha=0.2) +
  scale_color_manual(values = c("Z-code" = 2, "No Z-code" = 4), ) +
  scale_fill_manual(values = c("Z-code" = 2, "No Z-code" = 4)) + 
  labs(x = "Percentile of average temperature", y = "Cumulative odds ratio", color = NULL, fill = NULL) +
  xlim(0, 100) +
  theme(text = element_text(size = 22))

png(here("figures_table","curves.png"), width = 720)
p
dev.off()


#### summary table for contrast ####

result_95 <- read.csv(here("results", "TAvg_q_95vs50_summary.csv")) %>%
  mutate(
    OR_CI = sprintf(
      "%.2f (%.2f, %.2f)",
      exp(cumfitlag2),
      exp(cumfitlag2 - 1.96 * cumselag2),
      exp(cumfitlag2 + 1.96 * cumselag2)
    )
  ) %>%
  select(disease, zcode, z, cumfitlag2, cumselag2, OR_CI) %>%
  pivot_wider(
    names_from = z,
    values_from = c(cumfitlag2, cumselag2, OR_CI),
    names_sep = "_"
  ) %>%
  mutate(
    log_ROR = `cumfitlag2_Z-code` - `cumfitlag2_No Z-code`,
    se_log_ROR = sqrt(`cumselag2_Z-code`^2 + `cumselag2_No Z-code`^2),  # assumes independent estimates
    ROR = sprintf(
      "%.2f (%.2f, %.2f)",
      exp(log_ROR),
      exp(log_ROR - 1.96 * se_log_ROR),
      exp(log_ROR + 1.96 * se_log_ROR)
    )
  ) %>%
  transmute(
    disease,
    zcode,
    `95vs50 OR (Z)` = `OR_CI_Z-code`,
    `95vs50 OR (N)` = `OR_CI_No Z-code`,
    `95vs50 ROR` = ROR
  )


result_75 <- read.csv(here("results", "TAvg_q_75vs25_summary.csv")) %>%
  mutate(
    OR_CI = sprintf(
      "%.2f (%.2f, %.2f)",
      exp(cumfitlag2),
      exp(cumfitlag2 - 1.96 * cumselag2),
      exp(cumfitlag2 + 1.96 * cumselag2)
    )
  ) %>%
  select(disease, zcode, z, cumfitlag2, cumselag2, OR_CI) %>%
  pivot_wider(
    names_from = z,
    values_from = c(cumfitlag2, cumselag2, OR_CI),
    names_sep = "_"
  ) %>%
  mutate(
    log_ROR = `cumfitlag2_Z-code` - `cumfitlag2_No Z-code`,
    se_log_ROR = sqrt(`cumselag2_Z-code`^2 + `cumselag2_No Z-code`^2),  # assumes independent estimates
    ROR = sprintf(
      "%.2f (%.2f, %.2f)",
      exp(log_ROR),
      exp(log_ROR - 1.96 * se_log_ROR),
      exp(log_ROR + 1.96 * se_log_ROR)
    )
  ) %>%
  transmute(
    disease,
    zcode,
    `75vs25 OR (Z)` = `OR_CI_Z-code`,
    `75vs25 OR (N)` = `OR_CI_No Z-code`,
    `75vs25 ROR` = ROR
  )


output = merge(result_95,result_75, by = c("disease", "zcode")) %>%
  mutate(disease = factor(disease,
                          levels = c("overall", "RESP","CVD","FEI","AKI","MENTAL_PSYCHIATRIC")),
         zcode = factor(zcode, 
                        levels = c("HOMELESS","POVERTY","ALONE","SOCIAL_ENV","INSTITUTION","any"))) %>%
  arrange(disease, zcode)


write.csv(output, file = here("figures_tables", "TableS3_sample.csv"), row.names = F)

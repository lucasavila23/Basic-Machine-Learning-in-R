# 01_EDA.R - Exploratory data analysis of the credit data
# Run from the 10_Final_Project folder. Graphs go to graphs/EDA/

library(readxl)
source("00_Graph_theme.R")

data = read_excel("group_project 2026.xlsx")

#structure----

str(data)
summary(data)

# The first column is just a row index (0..946), not a variable
# Column names have typos: credit_ammount, credit_drations
# Missing values are stored as the text "NA", so is.na() finds nothing
colSums(is.na(data))
colSums(data == "NA")
sum(duplicated(data[, -1]))  # 0 duplicates

# Copy with readable names/levels, used only for the graphs
plot_data = data
names(plot_data)[names(plot_data) == "credit_ammount"] = "credit_amount"
names(plot_data)[names(plot_data) == "credit_drations"] = "credit_duration"
plot_data$credit_risk = factor(plot_data$credit_risk, levels = c("bad", "good"))
plot_data$saving_accounts[plot_data$saving_accounts == "NA"] = "no account"
plot_data$current_account[plot_data$current_account == "NA"] = "no account"
plot_data$saving_accounts = factor(plot_data$saving_accounts,
                                   levels = c("no account", "low", "moderate", "high", "very high"))
plot_data$current_account = factor(plot_data$current_account,
                                   levels = c("no account", "low", "moderate", "very high"))
plot_data$job_status = factor(plot_data$job_status, levels = 0:3,
                              labels = c("0 unskilled non-resident", "1 unskilled resident",
                                         "2 skilled", "3 highly skilled"))

overall_bad = mean(plot_data$credit_risk == "bad")
source_note = "Source: group_project 2026.xlsx, 947 applicants"

#target----

# Proportion of bad applicants: ~31% bad, ~69% good -> imbalanced
table(data$credit_risk)
prop.table(table(data$credit_risk))

target = as.data.frame(table(credit_risk = plot_data$credit_risk))
target$label = paste0(target$Freq, " (", percent(target$Freq / sum(target$Freq), 0.1), ")")

p = ggplot(target, aes(x = credit_risk, y = Freq, fill = credit_risk)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = label), vjust = -0.5, size = 4, fontface = "bold") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  fill_risk() +
  labs(title = "Class balance: about 1 in 3 applicants is a bad credit risk",
       subtitle = "Number of applicants by credit risk",
       x = "Credit risk", y = "Number of applicants", caption = source_note) +
  theme_project() + theme(legend.position = "none")
print(p)
save_graph(p, "EDA", "01_class_balance_good_vs_bad", width = 7)

#numeric variables----

num_vars = c("age", "credit_amount", "credit_duration")
num_labels = c(age = "Age (years)", credit_amount = "Credit amount",
               credit_duration = "Credit duration (months)")
summary(plot_data[, num_vars])

# Means by risk group: bad applicants take larger and longer credits
aggregate(cbind(age, credit_amount, credit_duration) ~ credit_risk, data = plot_data, FUN = mean)

# Long format so all three variables share one faceted graph
num_long = data.frame(
  variable = rep(num_vars, each = nrow(plot_data)),
  value = unlist(plot_data[, num_vars], use.names = FALSE),
  credit_risk = rep(plot_data$credit_risk, length(num_vars))
)

# Distributions (credit amount and duration are right-skewed)
p = ggplot(num_long, aes(x = value, fill = credit_risk)) +
  geom_histogram(bins = 25, colour = "#d5e4eb", linewidth = 0.2) +
  facet_wrap(~ variable, scales = "free", labeller = as_labeller(num_labels)) +
  scale_x_continuous(labels = label_comma()) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  fill_risk() +
  labs(title = "Distribution of the numeric variables",
       subtitle = "Stacked histograms; credit amount and duration are right-skewed",
       x = "Value", y = "Number of applicants", caption = source_note) +
  theme_project()
print(p)
save_graph(p, "EDA", "02_numeric_distributions_histograms", width = 10)

p = ggplot(num_long, aes(x = credit_risk, y = value, fill = credit_risk)) +
  geom_boxplot(width = 0.6, outlier.size = 1, outlier.alpha = 0.5) +
  facet_wrap(~ variable, scales = "free_y", labeller = as_labeller(num_labels)) +
  scale_y_continuous(labels = label_comma()) +
  fill_risk() +
  labs(title = "Bad applicants ask for larger and longer credits",
       subtitle = "Boxplots of the numeric variables by credit risk",
       x = "Credit risk", y = "Value", caption = source_note) +
  theme_project()
print(p)
save_graph(p, "EDA", "03_numeric_by_risk_boxplots", width = 10)

p = ggplot(plot_data, aes(x = credit_duration, y = credit_amount, colour = credit_risk)) +
  geom_point(size = 2, alpha = 0.6) +
  scale_y_continuous(labels = label_comma()) +
  color_risk() +
  labs(title = "Credit amount rises with duration (correlation 0.63)",
       subtitle = "Each point is one applicant",
       x = "Credit duration (months)", y = "Credit amount", caption = source_note) +
  theme_project()
print(p)
save_graph(p, "EDA", "04_amount_vs_duration_scatter")

# Correlation: amount and duration are strongly correlated (~0.63)
corr = cor(plot_data[, c(num_vars, "job_status")] |> transform(job_status = as.numeric(job_status)))
corr
corr_long = as.data.frame(as.table(corr))
p = ggplot(corr_long, aes(x = Var1, y = Var2, fill = Freq)) +
  geom_tile(colour = "#d5e4eb", linewidth = 1) +
  geom_text(aes(label = sprintf("%.2f", Freq), colour = abs(Freq) > 0.5), size = 4, fontface = "bold") +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black"), guide = "none") +
  scale_x_discrete(labels = c(num_labels, job_status = "Job status")) +
  scale_y_discrete(labels = c(num_labels, job_status = "Job status")) +
  scale_fill_gradient2("Correlation", low = "#a18376", mid = "white", high = "#014d64",
                       limits = c(-1, 1)) +
  labs(title = "Correlation between the numeric variables",
       subtitle = "Pearson correlation; job status taken as its 0-3 code",
       x = NULL, y = NULL, caption = source_note) +
  theme_project() +
  theme(legend.key.width = unit(1.5, "cm"), panel.grid.major = element_blank())
print(p)
save_graph(p, "EDA", "05_correlation_heatmap", width = 7, height = 6)

#categorical variables----

cat_vars = c("gender", "job_status", "housing_status", "saving_accounts",
             "current_account", "purpose")
cat_labels = c(gender = "Gender", job_status = "Job status", housing_status = "Housing status",
               saving_accounts = "Saving accounts", current_account = "Current account",
               purpose = "Purpose")

# Bad rate per category + chi-square test of independence with credit_risk
for (v in cat_vars) {
  cat("\n====", v, "====\n")
  tab = table(plot_data[[v]], plot_data$credit_risk)
  print(round(prop.table(tab, 1), 2))
  print(chisq.test(tab))
  p_value = chisq.test(tab)$p.value

  # Counts per category, split by risk, bad rate written at the end of each bar
  counts = as.data.frame(tab)
  if (v == "purpose") counts$Var1 = reorder(counts$Var1, counts$Freq, sum)
  else counts$Var1 = factor(counts$Var1, levels = rev(levels(counts$Var1)))
  names(counts) = c("category", "credit_risk", "n")
  totals = aggregate(n ~ category, counts, sum)
  rate = prop.table(tab, 1)[, "bad"]
  totals$bad_rate = as.vector(rate[as.character(totals$category)])

  p = ggplot(counts, aes(x = category, y = n, fill = credit_risk)) +
    geom_col(width = 0.7, colour = "#d5e4eb", linewidth = 0.3) +
    geom_text(data = totals, aes(x = category, y = n, label = paste0(percent(bad_rate, 1), " bad")),
              inherit.aes = FALSE, hjust = -0.15, size = 3.5, fontface = "bold") +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    fill_risk() +
    labs(title = paste(cat_labels[v], "and credit risk"),
         subtitle = paste0("Applicants per category; label = share of bad applicants ",
                           "(overall ", percent(overall_bad, 1), ", chi-square p = ",
                           format.pval(p_value, digits = 2), ")"),
         x = NULL, y = "Number of applicants", caption = source_note) +
    theme_project()
  print(p)
  save_graph(p, "EDA", paste0("06_", v, "_counts_and_bad_rate"))
}

# One summary graph: bad rate of every category vs the overall bad rate
rates = do.call(rbind, lapply(cat_vars, function(v) {
  tab = prop.table(table(plot_data[[v]], plot_data$credit_risk), 1)
  data.frame(variable = unname(cat_labels[v]), category = rownames(tab), bad_rate = tab[, "bad"])
}))
p = ggplot(rates, aes(x = reorder(category, bad_rate), y = bad_rate)) +
  geom_hline(aes(yintercept = overall_bad, linetype = "Overall bad rate (31%)"), colour = "black") +
  geom_col(width = 0.7, fill = risk_colors["bad"]) +
  geom_text(aes(label = percent(bad_rate, 1)), hjust = 1.15, size = 3.2,
            colour = "white", fontface = "bold") +
  coord_flip() +
  facet_wrap(~ variable, scales = "free_y", ncol = 2) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.2))) +
  scale_linetype_manual(NULL, values = "dashed") +
  labs(title = "Which categories default more often?",
       subtitle = "Share of bad applicants per category; current account is the strongest signal",
       x = NULL, y = "Share of bad applicants", caption = source_note) +
  theme_project() +
  theme(panel.spacing = unit(1.5, "lines"),
        strip.background = element_rect(fill = "#d5e4eb", colour = NA))
print(p)
save_graph(p, "EDA", "07_bad_rate_all_categories", width = 10, height = 10)

# Notes for the report:
# - current_account is the strongest signal: "low" 51% bad vs "NA" (no account) 12% bad
# - saving_accounts: "low"/"moderate" ~36% bad vs "high"/"very high"/"NA" <20%
# - housing: own 28% bad vs rent/free 41%; gender: female 37% vs male 29%
# - job_status (p=0.56) and purpose (p=0.09) are not significant on their own
# - purpose: a few categories are tiny (domestic appliances 12, vacation/others 12, repairs 20)
# - bad applicants have longer (24.7 vs 19.2 months) and larger (3928 vs 3003) credits
# - amount and duration correlate at 0.63

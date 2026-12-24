################################################################################
# MACHINE LEARNING IN FINANCE - GROUP PROJECT, AUTUMN 2026
# Predicting corporate credit events (default / bankruptcy) with a random forest
#
# PART 1: data preparation (from the raw files)
# PART 2: Task 2 - random forest (default RF, tuning with 10-fold CV and LOOCV,
#         out-of-time test, permutation importance)
#
# The explanations (problem -> fix -> why for every data decision) are in
# Task2_RandomForest_workflow.Rmd. This script contains the same code.
#
# HOW TO RUN
# Set the working directory to the folder of this script, with a sub-folder
# data/ containing:
#   RAW-Stock Data.csv            (Compustat financials)
#   RAW-Backrupcy Data.csv        (Capital IQ credit events)
#   TRAINING DATA - CLEAN.xlsx    (only for the cross-check in Step 3)
# Then run the whole script. Outputs:
#   credit_events_model_sample.xlsx  the modelling dataset (submission)
#   ML_Project_plots.pdf             all plots
#   tuning_results.rds               saved tuning results (see RUN_TUNING)
# Runtime: about 2-3 hours, almost all of it LOOCV (step 2c).
################################################################################

################################################################################
# SETTINGS
################################################################################
#Install the packages if needed (this needs an internet connection, once).
options(install.packages.check.source = "no")
for (pkg in c("randomForest", "caret", "doParallel", "ggplot2", "pROC",
              "readxl", "writexl")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
library(randomForest)
library(caret)
library(doParallel)
library(ggplot2)

SEED     <- 2026      # one seed for the whole project -> replicable results
DATA_DIR <- "data"    # folder with the raw files

#Study-design switches
HORIZON         <- 1     # 1 = credit event in year t+1; 2 = in t+1 or t+2
LAG_STATEMENTS  <- FALSE # TRUE = use the previous year's statements (timing check)
NEG_PER_DEFAULT <- 3     # non-defaulting firms sampled per defaulting firm
TEST_FROM_YEAR  <- 2019  # out-of-time split: statements from this fyear on = test set
CHECK_AGAINST_EXCEL <- TRUE  # compare our labels with the Excel file (slower)
RUN_TUNING      <- TRUE  # FALSE = reuse tuning_results.rds instead of re-running
                         # the 2-3 hour tuning (only if nothing above changed)

#All plots go into one pdf file.
pdf("ML_Project_plots.pdf", width = 9, height = 6)


################################################################################
# PART 1 - DATA PREPARATION
################################################################################

################################################################################
#Step 1 - Read the raw financials
################################################################################
#Problem: in the Excel work NUMBERVALUE("") turned blank inputs into 0.
#Fix: read empty cells as missing (NA). Rows with missing inputs are dropped in
#Step 6. Why: a ratio built on an invented 0 is wrong data.
fin <- read.csv(file.path(DATA_DIR, "RAW-Stock Data.csv"),
                colClasses = "character", na.strings = "")
num_cols <- c("act", "at", "ceq", "che", "lct", "lt", "re", "wcap", "ebit", "ni",
              "sale", "xint", "capx", "oancf", "dt", "mkvalt", "prcc_f")
for (v in num_cols) fin[[v]] <- as.numeric(fin[[v]])
fin$fyear <- as.integer(fin$fyear)
fin$sic   <- as.integer(fin$sic)
nrow(fin)

################################################################################
#Step 2 - Remove duplicated firm-years (12 gvkey-fyear pairs appear twice)
################################################################################
fin <- fin[!duplicated(fin[, c("gvkey", "fyear")]), ]
nrow(fin)

################################################################################
#Step 3 - Build the credit-event label
################################################################################
#Problem: the raw event file is badly exported (lines wrapped in quotes, ";;;;"
#at the end), so read.csv fails. Fix: extract the needed fields (CUSIP,
#announcement date, gvkey) with a pattern match.
L <- readLines(file.path(DATA_DIR, "RAW-Backrupcy Data.csv"),
               encoding = "UTF-8", warn = FALSE)[-1]          # drop the header
#fields: cusip, start, end, announce date (dd/mm/yyyy), companyid, name, gvkey, ...
pat <- paste0('^"?([^,]*),[^,]*,[^,]*,(\\d\\d)/(\\d\\d)/(\\d{4}),\\d+,',
              '(?:""(?:[^"]|"")*?""|[^,]*),(\\d*),\\d+,')
m  <- regmatches(L, regexec(pat, L, perl = TRUE))
ok <- lengths(m) > 0
c(lines = length(L), parsed = sum(ok))

ev <- data.frame(cusip = sapply(m[ok], `[`, 2),
                 year  = as.integer(sapply(m[ok], `[`, 5)),
                 gvkey = sapply(m[ok], `[`, 6))

#Firm-year t is labelled 1 if a default or bankruptcy is announced in year t+1
#(or t+1 / t+2 when HORIZON = 2), matched by gvkey or by CUSIP.
ev_gvkey <- unique(paste(ev$gvkey, ev$year)[ev$gvkey != ""])
ev_cusip <- unique(paste(ev$cusip, ev$year)[ev$cusip != ""])
event_in <- function(h) paste(fin$gvkey, fin$fyear + h) %in% ev_gvkey |
                        paste(fin$cusip, fin$fyear + h) %in% ev_cusip
fin$CreditEvent <- as.integer(Reduce(`|`, lapply(seq_len(HORIZON), event_in)))

#Firms with a credit event at ANY time (used to pick clean controls in Step 8)
fin$ever_event <- fin$gvkey %in% ev$gvkey[ev$gvkey != ""] |
                  fin$cusip %in% ev$cusip[ev$cusip != ""]
sum(fin$CreditEvent)

#Cross-check against the Excel work. The Excel sheet ends with two summary rows
#(0.315 and 1106 plus text labels); keeping only rows with a gvkey drops them.
if (CHECK_AGAINST_EXCEL) {
  xl <- readxl::read_excel(file.path(DATA_DIR, "TRAINING DATA - CLEAN.xlsx"),
                           skip = 1, col_types = "text")   # skip the group-label row
  xl <- xl[!is.na(xl$gvkey), ]                             # drops the summary rows
  xl <- xl[!duplicated(xl[, c("gvkey", "fyear")]), ]
  chk <- merge(fin[, c("gvkey", "fyear", "CreditEvent")],
               data.frame(gvkey = xl$gvkey, fyear = as.integer(xl$fyear),
                          excel_event = as.integer(xl$CreditEvent)))
  print(c(rows_matched = nrow(chk),
          labels_identical = all(chk$CreditEvent == chk$excel_event)))
}

################################################################################
#Step 4 - Exclude financial firms and years that cannot be labelled
################################################################################
#Financial firms (SIC 6000-6999): balance sheets not comparable (standard in the
#literature). Statements after 2024: their "next year" is not fully observed
#(event data end in September 2026). 2025 EVENTS are still used: they label the
#fyear 2024 rows.
fin <- fin[!is.na(fin$sic) & !(fin$sic >= 6000 & fin$sic <= 6999), ]
fin <- fin[fin$fyear <= 2024 - (HORIZON - 1), ]
nrow(fin)

################################################################################
#Step 5 - Build the predictors
################################################################################
#Changes to the Excel predictors:
# - "NI / Book Value" was identical to ROE -> duplicate removed; ROE dropped too.
# - Negative equity flipped the sign of ROE and Market/Book (loss / negative
#   equity = positive ROE) -> Book/Market (BM) instead, plus a NEG_EQUITY dummy.
# - No debt / no interest expense (division by 0) excluded ~22,000 mostly safe
#   firms -> coverage set to its maximum, plus a NO_DEBT dummy.
# - Added: size, RE/TA, EBIT/TA, Sales/TA (Altman, 1968), share price
#   (Shumway, 2001), industry and country.
X <- with(fin, data.frame(
  gvkey, fyear, conm, fic, sic, CreditEvent, ever_event,
  NI_TA    = ni / at,
  TL_TA    = lt / at,
  TL_MC    = lt / mkvalt,
  CASH_TA  = che / at,
  WC_TA    = wcap / at,
  BM       = ceq / mkvalt,
  FCF_DEBT = (oancf - capx) / dt,
  CFO_CL   = oancf / lct,
  CL_CA    = lct / act,
  EBIT_INT = ebit / xint,
  NEG_EQUITY = as.integer(ceq < 0),
  NO_DEBT    = as.integer(dt == 0),
  LOG_TA   = log(at),
  RE_TA    = re / at,
  EBIT_TA  = ebit / at,
  SALES_TA = sale / at,
  LOG_PRICE = log(prcc_f),
  INDUSTRY = factor(substr(sprintf("%04d", sic), 1, 1)),
  COUNTRY  = factor(ifelse(fic %in% c("USA", "CAN"), fic, "Other"),
                    levels = c("USA", "CAN", "Other"))
))

#No interest expense / no debt = best possible coverage (set to the maximum).
#A random forest only uses the order of values, so this means "at least as good
#as the best firm with debt".
X$EBIT_INT[which(fin$xint == 0)] <- NA
X$FCF_DEBT[which(fin$dt == 0)]   <- NA
X$EBIT_INT[which(fin$xint == 0 & !is.na(fin$ebit))] <- max(X$EBIT_INT, na.rm = TRUE)
X$FCF_DEBT[which(fin$dt == 0 & !is.na(fin$oancf) & !is.na(fin$capx))] <-
  max(X$FCF_DEBT[is.finite(X$FCF_DEBT)], na.rm = TRUE)

PREDICTORS <- c("NI_TA", "TL_TA", "TL_MC", "CASH_TA", "WC_TA", "BM", "FCF_DEBT",
                "CFO_CL", "CL_CA", "EBIT_INT", "NEG_EQUITY", "NO_DEBT", "LOG_TA",
                "RE_TA", "EBIT_TA", "SALES_TA", "LOG_PRICE", "INDUSTRY", "COUNTRY")
length(PREDICTORS)

################################################################################
#Step 6 - Missing values and data errors
################################################################################
#Keep rows where every predictor is a finite number (randomForest stops on NA;
#imputing financial statements would invent data). Negative cash is a data error.
num_ok <- sapply(X[, PREDICTORS[sapply(X[, PREDICTORS], is.numeric)]], is.finite)
X <- X[rowSums(!num_ok) == 0, ]
X <- X[X$CASH_TA >= 0, ]
c(firm_years = nrow(X), events = sum(X$CreditEvent))

################################################################################
#Step 7 - Timing of the statements vs the credit event (open, being checked)
################################################################################
#If a default can come before the statements were published (look-ahead bias),
#set LAG_STATEMENTS <- TRUE: each label is then paired with the previous year's
#statements.
if (LAG_STATEMENTS) {
  labels   <- X[, c("gvkey", "fyear", "CreditEvent")]
  features <- X[, setdiff(names(X), "CreditEvent")]
  features$fyear <- features$fyear + 1            # statements of t-1 -> row t
  X <- merge(features, labels, by = c("gvkey", "fyear"))
}
c(firm_years = nrow(X), events = sum(X$CreditEvent),
  defaulting_firms = length(unique(X$gvkey[X$CreditEvent == 1])),
  never_defaulting_firms = length(unique(X$gvkey[!X$ever_event])))

################################################################################
#Step 8 - One row per firm: all defaulters + year-matched controls
################################################################################
#One row per firm: a cross-section of independent firms (no time series, no
#leakage of a firm between train and test). All defaulters are kept; 3 controls
#per defaulter (makes LOOCV feasible, reduces the imbalance from 1:88 to 1:3).
#Controls come from the SAME year as their defaulter: both face the same economy,
#and every year (so both the training and the test period) keeps the 1:3 ratio.
set.seed(SEED)
#Defaulters: the (first) labelled row of each defaulting firm
pos <- X[X$CreditEvent == 1, ]
pos <- pos[order(pos$gvkey, pos$fyear), ]
pos <- pos[!duplicated(pos$gvkey), ]

#Controls: firms that never have a credit event, matched on the fiscal year,
#never reusing a firm.
ctrl_pool <- X[!X$ever_event, ]
used <- character(0)
neg  <- NULL
for (y in sort(unique(pos$fyear))) {
  n_y  <- NEG_PER_DEFAULT * sum(pos$fyear == y)
  cand <- ctrl_pool[ctrl_pool$fyear == y & !(ctrl_pool$gvkey %in% used), ]
  pick <- cand[sample(nrow(cand), min(n_y, nrow(cand))), ]
  used <- c(used, pick$gvkey)
  neg  <- rbind(neg, pick)
}

sample_df <- rbind(pos, neg)
sample_df <- sample_df[order(sample_df$fyear, sample_df$gvkey), ]
c(firms = nrow(sample_df), defaults = sum(sample_df$CreditEvent),
  one_row_per_firm = !any(duplicated(sample_df$gvkey)))

#Check: 3 controls per defaulter in every year
table(fyear = sample_df$fyear, CreditEvent = sample_df$CreditEvent)

################################################################################
#Step 9 - Save the dataset to Excel (submission)
################################################################################
dataset_out <- sample_df[, c("gvkey", "conm", "fyear", "fic", "sic", "CreditEvent",
                             PREDICTORS)]
writexl::write_xlsx(dataset_out, "credit_events_model_sample.xlsx")

#Medians of the numeric predictors by class (starting point for Task 1d)
aggregate(sample_df[, PREDICTORS[1:17]], by = list(CreditEvent = sample_df$CreditEvent),
          FUN = median)

################################################################################
#Step 10 - Exploratory data analysis (Task 1d/1f)
################################################################################
#Read-only: works on copies (eda_*), uses no random numbers and prints nothing, so
#the modelling results and ML_Project_output.txt are unchanged. Plots are saved as
#separate PNG files in figures/ (ggsave restores the open pdf device afterwards),
#tables as CSV files.
dir.create("figures", showWarnings = FALSE)
eda <- sample_df
eda$Class <- factor(ifelse(eda$CreditEvent == 1, "Credit event", "No credit event"),
                    levels = c("Credit event", "No credit event"))
eda$Period <- ifelse(eda$fyear >= TEST_FROM_YEAR, "Test (2019-2024)", "Training (2004-2018)")
eda_num <- PREDICTORS[1:17]   # numeric predictors (without INDUSTRY, COUNTRY)

#(1) Defaulting firms per statement year, and the event rate in the full pool
eda_year <- aggregate(CreditEvent ~ fyear + Period, data = eda[eda$CreditEvent == 1, ],
                      FUN = length)
eda_plot1 <- ggplot(eda_year, aes(fyear, CreditEvent, fill = Period)) +
  geom_col() +
  geom_vline(xintercept = TEST_FROM_YEAR - 0.5, linetype = "dashed") +
  scale_fill_manual(values = c("grey35", "grey70"),
                    breaks = c("Training (2004-2018)", "Test (2019-2024)")) +
  scale_x_continuous(breaks = seq(2004, 2024, 2)) +
  labs(x = "Fiscal year of the statements", y = "Defaulting firms in the sample",
       fill = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
ggsave("figures/eda1_events_by_year.png", eda_plot1, width = 6.5, height = 3.5, dpi = 300)
eda_rate <- aggregate(CreditEvent ~ fyear, data = X, FUN = mean)   # full pool, 82,300 rows
write.csv(merge(setNames(eda_year[, c("fyear", "CreditEvent")], c("fyear", "defaulting_firms")),
                setNames(eda_rate, c("fyear", "pool_event_rate"))),
          "figures/eda_events_by_year.csv", row.names = FALSE)

#(2) Distributions of six key predictors by class. Ratios have extreme values, so for
#display only each variable is clipped at its 2nd and 98th percentile. EBIT_INT is left
#out: the maximum substituted for firms without interest expense dominates its scale.
eda_key <- c("TL_MC", "TL_TA", "LOG_PRICE", "NI_TA", "EBIT_TA", "CFO_CL")
eda_long <- do.call(rbind, lapply(eda_key, function(v) {
  q <- quantile(eda[[v]], c(0.02, 0.98))
  data.frame(Predictor = v, Class = eda$Class, value = pmin(pmax(eda[[v]], q[1]), q[2]))
}))
eda_long$Predictor <- factor(eda_long$Predictor, levels = eda_key)
eda_plot2 <- ggplot(eda_long, aes(Class, value, fill = Class)) +
  geom_boxplot(outlier.size = 0.4, width = 0.6) +
  facet_wrap(~ Predictor, scales = "free_y", nrow = 2) +
  scale_fill_manual(values = c("grey45", "white")) +
  labs(x = NULL, y = "Value (clipped at 2nd/98th percentile)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none", axis.text.x = element_text(size = 8))
ggsave("figures/eda2_boxplots_by_class.png", eda_plot2, width = 6.5, height = 5, dpi = 300)

#(3) Rank (Spearman) correlations between the numeric predictors
eda_cor <- cor(eda[, eda_num], method = "spearman")
eda_cor_long <- data.frame(x = factor(rep(eda_num, each = length(eda_num)), levels = eda_num),
                           y = factor(rep(eda_num, times = length(eda_num)), levels = rev(eda_num)),
                           r = as.vector(eda_cor))
eda_plot3 <- ggplot(eda_cor_long, aes(x, y, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.1f", r)), size = 2.2) +
  scale_fill_gradient2(low = "#3b6ea8", mid = "white", high = "#b8433a", limits = c(-1, 1)) +
  labs(x = NULL, y = NULL, fill = "Spearman") +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
ggsave("figures/eda3_correlations.png", eda_plot3, width = 6.5, height = 5.8, dpi = 300)

#(4) Summary statistics by class (median, 1st and 3rd quartile) and category counts
eda_stats <- do.call(rbind, lapply(eda_num, function(v) {
  s <- tapply(eda[[v]], eda$Class, quantile, probs = c(0.25, 0.5, 0.75))
  data.frame(Predictor = v,
             Event_Q1 = s[[1]][1], Event_median = s[[1]][2], Event_Q3 = s[[1]][3],
             NoEvent_Q1 = s[[2]][1], NoEvent_median = s[[2]][2], NoEvent_Q3 = s[[2]][3])
}))
write.csv(eda_stats, "figures/eda_summary_by_class.csv", row.names = FALSE)
write.csv(rbind(data.frame(Variable = "INDUSTRY", as.data.frame(table(Level = eda$INDUSTRY, Class = eda$Class))),
                data.frame(Variable = "COUNTRY",  as.data.frame(table(Level = eda$COUNTRY,  Class = eda$Class))),
                data.frame(Variable = "NEG_EQUITY", as.data.frame(table(Level = eda$NEG_EQUITY, Class = eda$Class))),
                data.frame(Variable = "NO_DEBT",  as.data.frame(table(Level = eda$NO_DEBT,  Class = eda$Class)))),
          "figures/eda_category_counts.csv", row.names = FALSE)
rm(list = ls(pattern = "^eda"))   # leave the workspace exactly as before


################################################################################
# PART 2 - TASK 2: RANDOM FOREST
################################################################################

################################################################################
#Data for modelling
################################################################################
TARGET <- "CreditEvent"
df <- sample_df[, c(PREDICTORS, TARGET)]
#caret needs class names that are valid R names, and treats the FIRST level as
#the event of interest (for sensitivity, precision and ROC).
df[[TARGET]] <- factor(ifelse(df[[TARGET]] == 1, "Default", "NoDefault"),
                       levels = c("Default", "NoDefault"))
predictors <- PREDICTORS
p <- length(predictors)
table(df[[TARGET]])

################################################################################
#Train/test split: out-of-time evaluation
################################################################################
#Train on statements 2004-2018 (events 2005-2019), test on 2019-2024 (events
#2020-2025). The model only knows the past and is judged on a later, unseen
#period (including COVID and the 2022-23 rate shock). Tuning (CV, LOOCV) happens
#inside the training years only; the test years are used once, in step 2d.
#Task 3 must use the same train and test objects.
is_test <- sample_df$fyear >= TEST_FROM_YEAR
train <- df[!is_test, ]
test  <- df[is_test, ]
rbind(train = table(train[[TARGET]]), test = table(test[[TARGET]]))

################################################################################
#Class imbalance: class weights
################################################################################
#Defaults are rare, so the forest has little incentive to learn them. classwt
#makes an error on a default more expensive (weighted random forest, Chen, Liaw
#& Breiman, 2004). Weight = inverse class frequency (about 3 after 1:3 sampling).
freq    <- table(train[[TARGET]])
CLASSWT <- c(Default = freq[["NoDefault"]] / freq[["Default"]], NoDefault = 1)
CLASSWT <- CLASSWT[levels(train[[TARGET]])]   # same order as the factor levels
CLASSWT

################################################################################
#2b. Default random forest (no tuning, no class weights) = baseline
################################################################################
set.seed(SEED)
rf_default <- randomForest(x = train[, predictors], y = train[[TARGET]],
                           importance = TRUE)
print(rf_default)
#The printout shows the OOB error rate and the OOB confusion matrix.

#Plot 1: OOB error as a function of the number of trees. It flattens after a few
#hundred trees: more trees do not overfit, they only cost time.
plot(rf_default, main = "OOB error vs number of trees (default RF)")
legend("topright", legend = colnames(rf_default$err.rate),
       col = 1:ncol(rf_default$err.rate), lty = 1:ncol(rf_default$err.rate), cex = 0.8)

################################################################################
#2c. Hyperparameter tuning with caret: ntree x mtry, 10-fold CV and LOOCV
################################################################################
#caret's method "rf" only tunes mtry, so we loop over ntree and run a grid search
#over mtry for each value. Models are compared on AUC (ROC); the class weights
#are passed through caret to randomForest.
NTREES    <- c(100, 300, 500)
MTRY_GRID <- expand.grid(mtry = unique(round(seq(1, p, length.out = 6))))
MTRY_GRID$mtry

#AUC (ROC), sensitivity and specificity need class probabilities.
make_ctrl <- function(method, ...) {
  trainControl(method = method, classProbs = TRUE,
               summaryFunction = twoClassSummary, ...)
}

#Runs one caret grid search over mtry for each ntree and stacks the results.
#set.seed() before train() makes the folds, and the seeds caret gives each
#resample, the same on every run, also in parallel.
tune_rf <- function(ctrl) {
  do.call(rbind, lapply(NTREES, function(nt) {
    set.seed(SEED)
    fit <- train(x = train[, predictors], y = train[[TARGET]],
                 method = "rf", metric = "ROC",
                 tuneGrid = MTRY_GRID, trControl = ctrl,
                 ntree = nt, classwt = CLASSWT)
    cbind(ntree = nt, fit$results)
  }))
}

if (RUN_TUNING) {
  #Use all cores but one: LOOCV fits many forests.
  cl <- makePSOCKcluster(max(1, parallel::detectCores() - 1))
  registerDoParallel(cl)

  #10-fold cross validation (folds keep the share of defaults)
  res_cv <- tune_rf(make_ctrl("cv", number = 10))

  #Leave-one-out cross validation: n x 6 x 3 forests, this takes 2-3 hours.
  res_loo <- tune_rf(make_ctrl("LOOCV"))

  stopCluster(cl)
  registerDoSEQ()
  saveRDS(list(res_cv = res_cv, res_loo = res_loo), "tuning_results.rds")
} else {
  tuning  <- readRDS("tuning_results.rds")
  res_cv  <- tuning$res_cv
  res_loo <- tuning$res_loo
}

res_cv[, c("ntree", "mtry", "ROC", "Sens", "Spec")]
res_loo[, c("ntree", "mtry", "ROC", "Sens", "Spec")]

#Plot 2: tuning results of both resampling methods
res_all <- rbind(
  cbind(method = "10-fold CV", res_cv[, c("ntree", "mtry", "ROC")]),
  cbind(method = "LOOCV",      res_loo[, c("ntree", "mtry", "ROC")])
)
print(
  ggplot(res_all, aes(x = mtry, y = ROC, colour = factor(ntree))) +
    geom_line() + geom_point() +
    facet_wrap(~ method) +
    labs(colour = "ntree", y = "AUC", title = "Tuning results: AUC by mtry and ntree")
)

best_cv  <- res_cv[which.max(res_cv$ROC), ]
best_loo <- res_loo[which.max(res_loo$ROC), ]
rbind(`10-fold CV` = best_cv[, c("ntree", "mtry", "ROC")],
      LOOCV        = best_loo[, c("ntree", "mtry", "ROC")])

################################################################################
#2d. Final model and predictions on the test years
################################################################################
#10-fold CV is our primary criterion; LOOCV is the robustness check.
best <- best_cv

set.seed(SEED)
rf_final <- randomForest(x = train[, predictors], y = train[[TARGET]],
                         ntree = best$ntree, mtry = best$mtry,
                         classwt = CLASSWT, importance = TRUE)
print(rf_final)

pred_final   <- predict(rf_final,   newdata = test[, predictors])
pred_default <- predict(rf_default, newdata = test[, predictors])
prob_final   <- predict(rf_final,   newdata = test[, predictors], type = "prob")[, "Default"]
prob_default <- predict(rf_default, newdata = test[, predictors], type = "prob")[, "Default"]

################################################################################
#2e. Prediction accuracy on the test years
################################################################################
cls_metrics <- function(pred, prob = NULL) {
  cm  <- confusionMatrix(pred, test[[TARGET]], positive = "Default")
  auc <- if (is.null(prob)) NA else
    as.numeric(pROC::auc(test[[TARGET]], prob, levels = c("NoDefault", "Default"),
                         direction = "<", quiet = TRUE))
  c(AUC = auc,
    `Recall (sensitivity)` = cm$byClass[["Sensitivity"]],
    Precision   = cm$byClass[["Pos Pred Value"]],
    Specificity = cm$byClass[["Specificity"]],
    `Balanced accuracy` = cm$byClass[["Balanced Accuracy"]],
    Accuracy    = cm$overall[["Accuracy"]])
}

#Naive benchmark: always predict "no default" (the majority class).
naive <- factor(rep("NoDefault", nrow(test)), levels = levels(test[[TARGET]]))
acc <- rbind(
  `Naive (always NoDefault)` = cls_metrics(naive),
  `Default RF (unweighted)`  = cls_metrics(pred_default, prob_default),
  `Tuned RF (weighted)`      = cls_metrics(pred_final,   prob_final)
)
round(acc, 3)

#Confusion matrix of the final model (rows = predicted, columns = actual)
confusionMatrix(pred_final, test[[TARGET]], positive = "Default")$table

#Plot 3: ROC curves on the test years, tuned vs default forest
roc_final   <- pROC::roc(test[[TARGET]], prob_final, levels = c("NoDefault", "Default"),
                         direction = "<", quiet = TRUE)
roc_default <- pROC::roc(test[[TARGET]], prob_default, levels = c("NoDefault", "Default"),
                         direction = "<", quiet = TRUE)
plot(roc_final, main = "ROC curves on the test years (2019-2024 statements)")
plot(roc_default, add = TRUE, lty = 2, col = "grey40")
legend("bottomright", lty = c(1, 2), col = c("black", "grey40"),
       legend = c(sprintf("Tuned RF, weighted (AUC = %.3f)", pROC::auc(roc_final)),
                  sprintf("Default RF (AUC = %.3f)", pROC::auc(roc_default))))

################################################################################
#2f. Permutation importance
################################################################################
#For each predictor: shuffle it in the OOB data, measure how much the accuracy
#drops, average over all trees. type = 1 selects this permutation measure.
imp <- importance(rf_final, type = 1, scale = TRUE)
imp[order(imp[, 1], decreasing = TRUE), , drop = FALSE]

#Plot 4: permutation importance (all firms)
varImpPlot(rf_final, type = 1, scale = TRUE, sort = TRUE,
           main = "Permutation importance (tuned RF)")

#The overall measure is dominated by the more numerous non-defaults, so we also
#look at the importance for the class "Default" alone.
imp_def <- importance(rf_final, scale = TRUE)[, "Default", drop = FALSE]
imp_def <- imp_def[order(imp_def[, 1], decreasing = TRUE), , drop = FALSE]
imp_def

#Plot 5: permutation importance on the defaults
dotchart(rev(imp_def[, 1]), labels = rev(rownames(imp_def)),
         xlab = "Mean decrease in accuracy on defaults (scaled)",
         main = "Permutation importance for the class Default")

dev.off()   # closes ML_Project_plots.pdf

################################################################################
#Replicability
################################################################################
sessionInfo()

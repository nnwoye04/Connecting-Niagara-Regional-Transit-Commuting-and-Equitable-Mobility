# DAMO 511 COMPONENT 3 — COMPLETE REPRODUCIBLE R ANALYSIS
# Data: 2026 Niagara pilot + Statistics Canada Table 98-10-0458-01 (2021)
# Run top to bottom in RStudio. Pilot Excel is in project_dir; Census CSV is in your home folder.

packages <- c('readxl','dplyr','readr','ggplot2','broom','pROC','tidyr')
for (p in packages) if (!requireNamespace(p, quietly=TRUE)) install.packages(p)
invisible(lapply(packages, library, character.only=TRUE))

project_dir <- path.expand('C:/Users/freda/OneDrive/Share/Fall 2026/Case Study 2/Component 3/')
pilot_file <- file.path(project_dir,'Niagara Transportation and Public Transit Pilot Survey (Responses).xlsx')
census_file <- path.expand('component 3 csv file.csv')
output_dir <- file.path(project_dir,'component3_outputs')
dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
if (!file.exists(pilot_file)) stop('Missing pilot Excel file: ',pilot_file)
if (!file.exists(census_file)) stop('Missing Census CSV file: ',census_file,
  '\nCheck that the CSV is saved in your home folder.')

# ========== PART A: PILOT ===========
raw <- readxl::read_excel(pilot_file)
stopifnot(ncol(raw)>=25)
pilot <- raw %>% transmute(
  adult=trimws(as.character(.data[[names(raw)[2]]])),
  niagara_screen=trimws(as.character(.data[[names(raw)[3]]])),
  municipality=as.character(.data[[names(raw)[6]]]),
  age=as.character(.data[[names(raw)[7]]]),
  activity=as.character(.data[[names(raw)[8]]]),
  primary_mode=as.character(.data[[names(raw)[10]]]),
  frequency=as.character(.data[[names(raw)[11]]]),
  willingness=as.character(.data[[names(raw)[25]]])
) %>% filter(adult=='Yes',niagara_screen=='Yes') %>% mutate(
  weekly=case_when(
    frequency %in% c('1–2 times per week','3–5 times per week',
                     '6–10 times per week','More than 10 times per week') ~ 1L,
    frequency %in% c('Never','Less than once per week') ~ 0L,
    TRUE ~ NA_integer_),
  willing=case_when(
    willingness %in% c('Very willing','Willing') ~ 1L,
    willingness %in% c('Neutral','Unwilling','Very unwilling') ~ 0L,
    TRUE ~ NA_integer_),
  student=as.integer(grepl('student',ifelse(is.na(activity),'',activity),ignore.case=TRUE)),
  age_35plus=case_when(age %in% c('35–44','45–54') ~ 1L,
                       age %in% c('18–24','25–34') ~ 0L,TRUE ~ NA_integer_),
  transit_primary=as.integer(primary_mode=='Niagara Transit')
)
cat('\nPILOT: original N=',nrow(raw),' eligible N=',nrow(pilot),'\n')
print(table(pilot$willing,useNA='ifany'))
print(table(pilot$weekly,useNA='ifany'))
print(table(pilot$transit_primary,useNA='ifany'))
readr::write_csv(pilot,file.path(output_dir,'pilot_cleaned.csv'))

pilot_model_data <- pilot %>% filter(complete.cases(willing,weekly,student,age_35plus))
cat('Pilot model complete cases:',nrow(pilot_model_data),'\n')
pilot_fit <- glm(willing ~ weekly + student + age_35plus,
                 data=pilot_model_data,family=binomial())
pilot_null <- glm(willing ~ 1,data=pilot_model_data,family=binomial())
print(summary(pilot_fit))
print(anova(pilot_null,pilot_fit,test='Chisq'))
pilot_or <- broom::tidy(pilot_fit) %>% mutate(
  odds_ratio=exp(estimate),CI_low=exp(estimate-1.96*std.error),
  CI_high=exp(estimate+1.96*std.error))
print(pilot_or)
readr::write_csv(pilot_or,file.path(output_dir,'pilot_logistic_OR.csv'))
pilot_model_data <- pilot_model_data %>% mutate(
  predicted_probability=as.numeric(predict(pilot_fit,type='response')),
  predicted_class=as.integer(predicted_probability>=0.5))
cat('\nPILOT CONFUSION MATRIX\n')
print(table(Actual=factor(pilot_model_data$willing,levels=0:1),
            Predicted=factor(pilot_model_data$predicted_class,levels=0:1)))
cat('In-sample accuracy:',mean(pilot_model_data$willing==pilot_model_data$predicted_class),'\n')
cat('Majority-class baseline:',max(prop.table(table(pilot_model_data$willing))),'\n')
cat('In-sample ROC AUC:',as.numeric(pROC::auc(pROC::roc(
  pilot_model_data$willing,pilot_model_data$predicted_probability,quiet=TRUE))),'\n')
readr::write_csv(pilot_model_data,file.path(output_dir,'pilot_predictions.csv'))

# ========== PART B: READ ACTUAL CENSUS CSV ===========
# This Statistics Canada download is a formatted table, not a tidy data export.
# Read raw lines and locate rows by their exact labels; do not assume row numbers.
census_raw <- readr::read_csv(census_file,col_names=FALSE,
                              show_col_types=FALSE,locale=readr::locale(encoding='UTF-8'))
stopifnot(ncol(census_raw)>=8)
labels <- trimws(as.character(census_raw[[1]]))
get_census_row <- function(label) {
  idx <- which(labels==label)
  if(length(idx)!=1) stop('Expected exactly one Census row labelled: ',label,
                          '; found ',length(idx))
  z <- unlist(census_raw[idx,2:8],use.names=FALSE)
  as.numeric(gsub(',','',as.character(z),fixed=TRUE))
}
all_modes <- get_census_row('Total - Main mode of commuting 7')
transit <- get_census_row('Public transit')
car <- get_census_row('Car, truck or van')
active <- get_census_row('Active transportation')
other_method <- get_census_row('Other method')
stopifnot(all(!is.na(all_modes)),all(!is.na(transit)),
          all(transit[1:6]<=all_modes[1:6]))

mode_summary <- tibble::tibble(
  mode=c('Car, truck or van','Public transit','Active transportation','Other method'),
  commuters=c(car[1],transit[1],active[1],other_method[1]),
  share_of_total=100*commuters/all_modes[1],
  average_minutes=c(car[7],transit[7],active[7],other_method[7]))
cat('\nCENSUS COMMUTING MODES — NIAGARA REGION 2021\n')
print(mode_summary)
cat('Total reported commuters:',all_modes[1],'\n')
cat('Public transit share:',100*transit[1]/all_modes[1],'%\n')
cat('Transit minus car average commute:',transit[7]-car[7],'minutes\n')
cat('Rounding discrepancy in mode totals:',
    sum(mode_summary$commuters)-all_modes[1],'\n')
readr::write_csv(mode_summary,file.path(output_dir,'census_mode_summary.csv'))

# Five mutually exclusive duration groups; non-transit = total minus transit.
# Census counts are rounded estimates, not raw individual observations.
duration_labels <- c('Under 15','15–29','30–44','45–59','60+')
census <- tibble::tibble(
  duration=duration_labels,
  duration_index=1:5,
  total_count=all_modes[2:6],
  transit_count=transit[2:6],
  other_count=all_modes[2:6]-transit[2:6]) %>% mutate(
  transit_share=transit_count/total_count,
  transit_pct=100*transit_share)
stopifnot(all(census$other_count>=0),all(census$total_count>0))
cat('\nCENSUS COMMUTE DURATION COUNTS\n')
print(census)
cat('Sum duration totals minus published overall:',
    sum(census$total_count)-all_modes[1],'\n')
cat('Sum transit durations minus published transit total:',
    sum(census$transit_count)-transit[1],'\n')
readr::write_csv(census,file.path(output_dir,'census_duration_counts.csv'))

# Grouped logistic regression: linear trend across ORDERED DURATION BANDS.
# The OR is for one-category higher duration, NOT one additional minute.
census_fit <- glm(cbind(transit_count,other_count) ~ duration_index,
                  data=census,family=binomial())
census_null <- glm(cbind(transit_count,other_count) ~ 1,
                   data=census,family=binomial())
cat('\nCENSUS GROUPED LOGISTIC REGRESSION\n')
print(summary(census_fit))
cat('\nCENSUS LIKELIHOOD-RATIO TEST\n')
print(anova(census_null,census_fit,test='Chisq'))
census_or <- broom::tidy(census_fit) %>% mutate(
  odds_ratio=exp(estimate),CI_low=exp(estimate-1.96*std.error),
  CI_high=exp(estimate+1.96*std.error))
print(census_or)
readr::write_csv(census_or,file.path(output_dir,'census_logistic_OR.csv'))

# Observed vs fitted probabilities and descriptive model diagnostics.
census <- census %>% mutate(
  fitted_share=as.numeric(predict(census_fit,type='response')),
  fitted_pct=100*fitted_share)
cat('Census residual deviance:',deviance(census_fit),'on',
    df.residual(census_fit),'degrees of freedom\n')
cat('Census AIC:',AIC(census_fit),'\n')
cat('Weighted absolute error in percentage points:',
    100*weighted.mean(abs(census$transit_share-census$fitted_share),
                      census$total_count),'\n')
cat('WARNING: Count-weighted p-values may be extremely small because Census',
    ' cells represent large rounded estimates. These are descriptive',
    ' associations, not causal effects or survey-design-adjusted inference.\n')
readr::write_csv(census,file.path(output_dir,'census_observed_fitted.csv'))

# Test whether a simple linear trend adequately describes the five duration cells.
# This 2nd model is a sensitivity check (quadratic trend; 3 residual df).
census_quadratic <- glm(cbind(transit_count,other_count) ~
  duration_index + I(duration_index^2),data=census,family=binomial())
cat('\nNONLINEARITY CHECK: LINEAR vs QUADRATIC\n')
print(anova(census_fit,census_quadratic,test='Chisq'))
print(summary(census_quadratic))
readr::write_csv(broom::tidy(census_quadratic),
                 file.path(output_dir,'census_quadratic_coefficients.csv'))

# Charts
p1 <- ggplot(census,aes(x=factor(duration,levels=duration_labels),y=transit_pct)) +
  geom_col(fill='#286A8A') +
  labs(title='Niagara 2021: Transit share by commute duration',
       x='Commuting duration (minutes)',y='Public transit share (%)') +
  theme_minimal()
ggsave(file.path(output_dir,'figure1_transit_share_by_duration.png'),
       p1,width=8,height=5,dpi=220)
p2 <- ggplot(census,aes(x=duration_index)) +
  geom_point(aes(y=transit_pct),size=3) +
  geom_line(aes(y=transit_pct),linewidth=.8) +
  geom_line(aes(y=fitted_pct),linetype='dashed',linewidth=.8) +
  scale_x_continuous(breaks=1:5,labels=duration_labels) +
  labs(title='Niagara 2021: Observed versus fitted transit share',
       subtitle='Solid = observed; dashed = grouped logistic linear trend',
       x='Commuting duration (minutes)',y='Public transit share (%)') +
  theme_minimal()
ggsave(file.path(output_dir,'figure2_observed_vs_fitted.png'),
       p2,width=8,height=5,dpi=220)

# ========== PART C: PILOT / CENSUS COMPARISON ===========
# These measure DIFFERENT populations and outcomes; NOT a like-for-like test.
comparison <- tibble::tibble(
  source=c('2026 pilot: all eligible','2021 Census: employed commuters'),
  outcome=c('Niagara Transit primary mode for regular trips',
            'Public transit main mode for commute to work'),
  numerator=c(sum(pilot$transit_primary==1,na.rm=TRUE),transit[1]),
  denominator=c(sum(!is.na(pilot$transit_primary)),all_modes[1]),
  percentage=100*numerator/denominator)
cat('\nPILOT VERSUS CENSUS — NOT DIRECTLY COMPARABLE\n')
print(comparison)
readr::write_csv(comparison,file.path(output_dir,'pilot_census_comparison.csv'))
cat('\nDONE. Results saved to: ',output_dir,'\n',sep='')
cat('Send the Console results for CENSUS GROUPED LOGISTIC REGRESSION,',
    ' LIKELIHOOD-RATIO TEST, and NONLINEARITY CHECK to complete your report.\n')


# ========== PART D: MODEL DIAGNOSTICS AND SENSITIVITY ==========
cat('\nCENSUS MODEL DIAGNOSTICS\n')
residual_dev <- deviance(census_fit)
residual_df <- df.residual(census_fit)
pearson_chisq <- sum(residuals(census_fit, type='pearson')^2)
gof_pvalue <- pchisq(residual_dev, df=residual_df, lower.tail=FALSE)
diagnostic_summary <- data.frame(
  residual_deviance=residual_dev,
  residual_df=residual_df,
  deviance_dispersion=residual_dev/residual_df,
  pearson_chisq=pearson_chisq,
  pearson_dispersion=pearson_chisq/residual_df,
  binomial_gof_p=gof_pvalue)
print(diagnostic_summary)
readr::write_csv(diagnostic_summary,file.path(output_dir,'census_model_diagnostic_summary.csv'))

# Quadratic model comparison (model-based, not survey-design adjusted)
model_comparison <- data.frame(
  model=c('Linear','Quadratic'),
  residual_deviance=c(deviance(census_fit),deviance(census_quadratic)),
  residual_df=c(df.residual(census_fit),df.residual(census_quadratic)),
  deviance_df_ratio=c(deviance(census_fit)/df.residual(census_fit),
                      deviance(census_quadratic)/df.residual(census_quadratic)),
  AIC=c(AIC(census_fit),AIC(census_quadratic)))
cat('\nLINEAR VERSUS QUADRATIC MODEL FIT\n')
print(model_comparison)
print(anova(census_fit,census_quadratic,test='Chisq'))
readr::write_csv(model_comparison,file.path(output_dir,'census_model_comparison.csv'))

# Observed versus predicted percentages and percentage-point errors
diagnostic_table <- census %>% dplyr::mutate(
  observed_pct=100*transit_count/total_count,
  predicted_linear_pct=100*as.numeric(predict(census_fit,type='response')),
  predicted_quadratic_pct=100*as.numeric(predict(census_quadratic,type='response')),
  linear_error_pp=observed_pct-predicted_linear_pct,
  quadratic_error_pp=observed_pct-predicted_quadratic_pct) %>%
  dplyr::select(duration,observed_pct,predicted_linear_pct,
                predicted_quadratic_pct,linear_error_pp,quadratic_error_pp)
cat('\nOBSERVED VERSUS PREDICTED CENSUS SHARES\n')
print(diagnostic_table,width=Inf)
readr::write_csv(diagnostic_table,file.path(output_dir,'census_model_diagnostics.csv'))

# Quasibinomial sensitivity: accounts for extra-binomial dispersion,
# but does NOT adjust for the 2021 Census complex survey sampling design.
census_quasi <- glm(cbind(transit_count,other_count) ~ duration_index,
                    data=census,family=quasibinomial())
cat('\nQUASIBINOMIAL SENSITIVITY MODEL\n')
print(summary(census_quasi))
quasi_coef <- summary(census_quasi)$coefficients
quasi_df <- df.residual(census_quasi)
quasi_crit <- qt(0.975,df=quasi_df)
quasi_results <- data.frame(
  predictor=rownames(quasi_coef),
  coefficient=quasi_coef[,1],
  standard_error=quasi_coef[,2],
  p_value=quasi_coef[,4],
  odds_ratio=exp(quasi_coef[,1]),
  CI_low=exp(quasi_coef[,1]-quasi_crit*quasi_coef[,2]),
  CI_high=exp(quasi_coef[,1]+quasi_crit*quasi_coef[,2]),
  row.names=NULL)
cat('\nQUASIBINOMIAL ODDS RATIOS (t-based 95% CI)\n')
print(quasi_results)
cat('Quasibinomial dispersion:',summary(census_quasi)$dispersion,'\n')
readr::write_csv(quasi_results,file.path(output_dir,'census_quasibinomial_OR.csv'))

# Export the observed and both fitted series as a third publication-ready chart.
plot_df <- data.frame(duration_index=census$duration_index,
                      duration=census$duration,
                      observed=100*census$transit_share,
                      linear=100*predict(census_fit,type='response'),
                      quadratic=100*predict(census_quadratic,type='response'))
plot_long <- tidyr::pivot_longer(plot_df,cols=c('observed','linear','quadratic'),
                                 names_to='series',values_to='transit_pct')
p3 <- ggplot(plot_long,aes(x=duration_index,y=transit_pct,
                           color=series,linetype=series,group=series)) +
  geom_line(linewidth=.9) + geom_point(size=2) +
  scale_x_continuous(breaks=1:5,labels=duration_labels) +
  labs(title='Niagara 2021: Observed and fitted transit shares',
       x='Commuting duration (minutes)',y='Public transit share (%)',
       color='Series',linetype='Series') + theme_minimal()
ggsave(file.path(output_dir,'figure3_linear_quadratic_comparison.png'),
       p3,width=8,height=5,dpi=220)

cat('\nANALYSIS COMPLETE. All tables and charts saved to: ',output_dir,'\n',sep='')
cat('CAUTION: Census p-values are model-based and not survey-design adjusted.\n')

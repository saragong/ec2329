install.packages(c("rdd", "rddensity", "rdrobust", "rdlocrand"))

library(tidyverse)
library(rdd)
library(rddensity)
library(rdrobust)
library(rdlocrand)

df <- haven::read_dta("/Users/saragong/Documents/fall 2025/ec2329_political_economy/PUBLISH/Data/Analysis/analysis.dta") %>%
  as.data.frame()

####### ------------- Q2 -------------
# McCrary manipulation check
density_mccrary <- DCdensity(runvar = df$running)

# Cattaneo et al. manipulation check
density_cjm <- rddensity(X = df$running)
rdplotdensity(density_cjm, X = df$running)
summary(density_cjm)

cat('p-val (jacknife):', density_cjm$test$p_jk)

####### ------------- Q3 -------------
vars_balance <- c("nb_registered_R1", "nb_candidates_R1", "prop_registered_candvotes_R1", "distance_voteshare_cand12_R1")

df_balance <- map_dfr(
  vars_balance,
  function(var) {

    fit <- rdrobust(y = df[[var]], x = df$running, c = 0)

    data.frame(
      variable = var,
      estimate = fit$coef[1],
      pval     = fit$pv[1]
    )

  }
)

knitr::kable(df_balance, format = "markdown")

####### ------------- Q4 -------------
vars_propscore <- c(
  vars_firstround,
  "prop_voters_candvotes_R1",
  "nb_votes_cand1_R1",
  "prop_voters_votes_cand2_R1",
  "prop_voters_votes_cand3_R1",
  "political_label_cand1",
  "political_label_cand2",
  "political_label_cand3",
  "political_orientation_cand1",
  "political_orientation_cand2",
  "political_orientation_cand3",
  "presence_left_R1",
  "presence_right_R1",
  "presence_farleft_R1",
  "presence_farright_R1",
  "presence_center_R1",
  "third_same_orientation_top2"
)

model_propscore <- glm(as.formula(
  paste('treatment ~', paste0(vars_propscore, collapse='+'))
  ),
  family = 'binomial',
  data=df)

df <- df %>%
  mutate(
    propscore = predict(model_propscore, newdata=., type='response')
  )

fit <- rdrobust(y = df$propscore, x = df$running, c = 0)

data.frame(
  variable = 'propscore',
  estimate = fit$coef[1],
  pval     = fit$pv[1]
)

####### ------------- Q7 -------------
df <- df %>%
  mutate(
    close = ifelse(distance_voteshare_cand12_R1 < 0.05, 1, 0)
  )

vars_compare_close <- c("prop_registered_turnout_R1", "prop_voters_votes_cand1_R1", "prop_voters_votes_cand2_R1", "prop_voters_votes_cand3_R1")

df_compare_close <- map_dfr(
  vars_compare_close,
  function(var) {

    map_dfr(
      c(0, 1),
      function(close) {

        fit <- rdrobust(y = filter(df, close==!!close)[[var]], x = filter(df, close==!!close)$running, c = 0)

        data.frame(
          close = close,
          variable = var,
          estimate = fit$coef[1],
          pval     = fit$pv[1]
        )
      }
    )

  }
)

####### ------------- Q8 -------------
vars_results <- c("prop_registered_turnout_R2", "prop_voters_votes_cand1_R2", "prop_voters_votes_cand2_R2")

df_results_sharp <- map_dfr(
  vars_results,
  function(var) {

    fit <- rdrobust(y = df[[var]], x = df$running, c = 0)

    data.frame(
      variable = var,
      estimate = fit$coef[1],
      pval     = fit$pv[1]
    )

  }
)

df_results_sharp

####### ------------- Q9 & Q10 -------------
df <- df %>%
  mutate(
    sample = ifelse(
      political_orientation_cand3 == political_orientation_cand1 | political_orientation_cand3 == political_orientation_cand2,
      '3rd candidate matches orientation of one of top two',
      '3rd candidate does not match orientation of one of top two'
    )
  )

df_firststage <- map_dfr(
  c('all', '3rd candidate matches orientation of one of top two', '3rd candidate does not match orientation of one of top two'),
  function(sample) {

    if (sample != 'all') {
      temp_df <- filter(df, sample == !!sample)
    } else {
      temp_df <- df
    }

    fit <- rdrobust(y = temp_df$treatment, x = temp_df$running, c = 0)

    rdplot(y = temp_df$treatment, x = temp_df$running, c = 0,
           title = glue::glue("Sharp RDD: {sample}"))

    data.frame(
      sample = sample,
      variable = 'treatment',
      estimate = round(fit$coef[1], digits = 5),
      pval     = round(fit$pv[1], digits=5),
      n = nrow(temp_df)
    )
  }
)

df_firststage

####### ------------- Q11 -------------
df_results_fuzzy <- map_dfr(
  vars_results,
  function(var) {

    fit <- rdrobust(y = df[[var]], x = df$running, c = 0, fuzzy = df$treatment)

    data.frame(
      variable = var,
      estimate = fit$coef[1],
      pval     = fit$pv[1]
    )

  }
)

df_results_fuzzy

####### ------------- Q12 -------------
win <- rdwinselect(
  R          = df$running,
  X          = model.matrix(~., select(df, all_of(vars_balance))),
  statistic  = "diffmeans",
  plot       = TRUE
)

wl <- win$window[1]
wr <- win$window[2]

df_results_fuzzy_randinf <- map_dfr(
  vars_results,
  function(var) {

    fit <- rdrandinf(
      Y        = df[[var]],
      R        = df$running,
      wl       = wl,
      wr = wr,
      fuzzy    = df$treatment,
      statistic= "diffmeans"
    )

    fit$p.value

    data.frame(
      variable = var,
      estimate = fit$obs.stat,
      pval     = fit$p.value
    )

  }
)

df_results_fuzzy_randinf

####### ------------- Q13 -------------

df_results_winprob <- map_dfr(
  c("different ideological orientations",
    "closer to one of the top two candidates than the other",
    "chances of becoming a front-runner in the second round are low"
    ),
  function(sample) {

    if (sample == "different ideological orientations") {
      temp_df <- filter(df, sample0==1)
    } else if (sample == "closer to one of the top two candidates than the other") {
      temp_df <- filter(df, sample1==1)
    } else {
      temp_df <- filter(df, sample3==1)
    }

    fit <- rdrobust(y = temp_df$winner_closest, x = temp_df$running, c = 0, fuzzy = temp_df$treatment)

    data.frame(
      sample = sample,
      variable = 'winner_closest',
      estimate = fit$coef[1],
      pval     = fit$pv[1],
      n=nrow(temp_df)
    )

  }
)

df_results_winprob




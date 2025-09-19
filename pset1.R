devtools::install_github(c("vdeminstitute/vdemdata", "PPgp/wpp2024"))

library(tidyverse)
library(vdemdata)
library(wpp2024)

data(pop1dt)

# rename
vdem_df <- vdem %>% mutate(name_iso = countries::country_name(country_name, verbose=T))

pop_df <- pop1dt %>% mutate(name_iso = countries::country_name(name, verbose=T))

df <- inner_join(vdem_df, pop_df, by = c('name_iso', 'year')) # ignore merge issues for now

# Plot
df %>%
  group_by(year) %>%
  summarise(
    pop_dem = sum(pop*v2x_polyarchy), # take weighted average
    pop = sum(pop),
    n = n()
  ) %>%
  mutate(
    pop_share_dem = pop_dem / pop
  ) %>%
  ggplot(aes(x=year, y=pop_share_dem)) + geom_line()
 
# Plot
df %>%
  filter(!is.na(v2exnamhos)) %>%
  mutate(
    parliamentarian = ifelse(v2exnamhos != v2exnamhog, 1, 0)
  ) %>%
  group_by(year) %>%
  summarise(
    pop_dem_parliamentarian = sum(pop*v2x_polyarchy*parliamentarian), # take weighted average
    pop_dem = sum(pop*v2x_polyarchy),
    n_parliamentarian = sum(v2x_polyarchy*parliamentarian),
    n = sum(v2x_polyarchy)
  ) %>%
  mutate(
    pop_share_dem_parliamentarian = pop_dem_parliamentarian / pop_dem
  ) %>%
  ggplot(aes(x=year, y=pop_share_dem_parliamentarian)) + geom_line() 




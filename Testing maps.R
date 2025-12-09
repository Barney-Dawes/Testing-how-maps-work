#code for me to learn how various map functions work using the worked examples from section 8 of https://advanced-r-solutions.rbind.io/functionals

library(purrr)
library(ggplot2)


mtcars <- mtcars

#Q3, a)
map_dbl(.x = mtcars, .f = sd)

#Q3, b)
penguins <- palmerpenguins::penguins

penguins_numeric <- map_lgl(.x = penguins, .f = is.numeric)
map_dbl(.x = penguins[penguins_numeric], .f = sd, na.rm = T)

#Q3, c)
penguins_factor <- map_lgl(.x = penguins, .f = is.factor)
map_int(.x = penguins[penguins_factor], .f = ~length(levels(.x)))

#Q4, a)
trials <- map(.x = 1:100, .f = ~t.test(rpois(10,10), rpois(10,7)))

df_trials <- tibble :: tibble(p_value = map_dbl(.x = trials, .f = "p.value"))
df_trials %>%
  ggplot(aes(x = p_value, fill = p_value < 0.05)) +
  geom_dotplot(binwidth = .01) +  # geom_histogram() as alternative
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "top"
  )

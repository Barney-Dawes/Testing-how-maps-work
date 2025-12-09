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

#Q4)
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

#Q5)
#this code fails, need to work out why and what needs to be changed to make it work
x <- list(
  list(1, c(3,9)),
  list(c(3,6), 7, c(4, 7, 6))
)

y <- list(
  list(1, 5, list(6)),
  list(list(2,4,6), 1, c(2,3)),
  list(list(list(4)))
)

triple <- function(x) { x * 3 }
map(x, map, .f = triple)

#instead I think it should be
map(.x = x, .f = map, triple)

#alternatively we could use
map(.x = x, .f = . %>% map(triple))
map(.x = x, .f = ~ map(.x, triple))

#Q6)
formulas <- list(
  mpg ~ disp,
  mpg ~ I(1 / disp),
  mpg ~ disp + wt,
  mpg ~ I(1 / disp) + wt
)

map(.x = formulas, .f = lm, data = mtcars)

#Q7)
bootstrap <- function(df) {
  df[sample(nrow(df), replace = TRUE), , drop = FALSE]
}

bootstraps <- map(1:10, ~ bootstrap(mtcars))

bootstraps %>%
  map(.f = ~ lm(mpg ~ disp, data = .x)) %>%
  map(.f = summary) %>%
  map_dbl("r.squared")


#### Section 8.2 Map variants ####


#Q1)
head(modify(.x = mtcars, .f = 1))

#Q2)
temp <- tempfile()
dir.create(temp)

cyls <- split(mtcars, mtcars$cyl)
paths <- file.path(temp, paste0("cyl-", names(cyls), ".csv"))
walk2(cyls, paths, write.csv)

names(cyls) <- file.path(temp, paste0("ctl-", names(cyls), ".csv"))
iwalk(.x = cyls, ~ write.csv(.x, .y))
 
#or equivalently     
walk2(.x = cyls, .y = names(cyls), .f = write.csv)

#Q3)
trans <- list(
  disp = function(x) { x * 0.0163871 },
  am = function(x) { factor(x, labels = c("auto", "manual")) }
)

nm <- names(trans)
mtcars[nm] <- map2(.x = trans, .y = mtcars[nm], .f = function(f, var) { f(var) })

mtcars[nm] <- map(.x = nm, .f = ~trans[[.x]](mtcars[[.x]]))

#Q4)
cyls <- split(mtcars, mtcars$cyl)
paths <- file.path(temp, paste0("cyl-", names(cyls), ".csv"))

#returns NULL's because the 'map' group tries to return an object, whereas the 'walk' group is just used for side effects, such as saving an object
map2(cyls, paths, write.csv)










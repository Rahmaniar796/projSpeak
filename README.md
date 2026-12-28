# projSpeak

Separates individual speaking proficiency from group project quality in
digital project-based assessment.

Students who present a group project are scored individually, but their
scores also reflect the quality of the shared product. projSpeak models the
ratings of speakers and of group products jointly and returns adjusted
scores with standard errors and reliabilities.

## Installation

```r
install.packages("remotes")
remotes::install_github("Rahmaniar796/projSpeak")
```

Requires R 4.0.0 or later. The only non-base dependency is Matrix, which
ships with standard R installations.

## Example

The data below are simulated.

```r
library(projSpeak)
set.seed(1)
sim <- ps_sim(n = 120, group_size = 4, projects = 1, solo_tasks = 1, raters = 3)
K <- paste0("K", 1:5)    # criteria for individual speakers
P <- paste0("P", 1:4)    # criteria for group products

ps_design(sim$ind, sim$prod, K, P)         # does the design support the model?
fit <- projspeak(sim$ind, sim$prod, K, P)
summary(fit)                               # parameters, raters, group influence test
head(fit$persons)                          # adjusted score of each student
plot(fit)
ps_dstudy(fit, raters = 1:3, solo_tasks = 0:2, n_groups = 20)
```

## Functions

- `projspeak()`: fits the joint model; adjusted proficiency with standard
  error, confidence interval and reliability, product quality, group
  influence, and rater severity.
- `ps_design()`: checks the rating design and warns when the group
  parameters are not identified.
- `ps_test()`: likelihood ratio test of group influence on individual ratings.
- `ps_dstudy()`: projected reliability for other numbers of raters, solo
  tasks, and projects.
- `ps_sim()`: simulates ratings with known parameters.
- `ps_read_template()`: reads the Excel data collection form in
  `inst/extdata` (needs the readxl package; the form is in Indonesian).

## Data format

| Table | One row per | Columns |
|---|---|---|
| `ind` | student, task, and rater | `person`, `group` (`NA` for solo tasks), `task`, `rater`, criteria |
| `prod` | group product and rater | `group`, `task`, `rater`, criteria |

## Limits

- With one project and no solo task, the influence of the group cannot be
  separated from proficiency. Add a task that each student performs alone.
- Scores are treated as continuous, and standard errors of proficiency do
  not include uncertainty in the variance estimates.

The code of the simulation study is in `inst/simulation`. A longer example is
in `vignettes/projSpeak.Rmd`.

## License

GPL-3. Please report problems at https://github.com/Rahmaniar796/projSpeak/issues.

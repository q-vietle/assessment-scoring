# roundscore

**An R package that scores tests without hiding unanswered questions.** On real TIMSS results, changing the rule for unanswered items moves 121 of 1,710 students across a 50% line and makes the gap between two countries look **8% smaller** (95% CI 6% to 10%).

An unanswered item, an item skipped by design and a data-entry error are three different things. Many scoring scripts turn all three into "wrong". This package keeps them apart, lists every data error, and shows how much the choice of rule matters.

```r
library(roundscore)
s <- example_spec()
x <- example_responses()
error_report(x, s)            # what is wrong in the data
score_responses(x, s, "zero") # scores under a stated rule
compare_blank_rules(x, s)     # what the other rule would change
```

## Real example 1: a school test

1,769 students from Australia and Chinese Taipei answered 11 TIMSS 2011 mathematics items.

| Rule for unanswered items | Australia | Chinese Taipei | Gap |
|---|---:|---:|---:|
| Count as wrong | 38.5% | 74.2% | 35.8 points |
| Leave out of the score | 43.7% | 76.6% | 32.9 points |

The rule matters because students did not leave items empty equally often. On questions that need a written answer, Australian students left 22% empty and Taiwanese students 8%. On multiple-choice questions both left almost none.

The package reproduces the published points for all 1,769 students. These items also forced a design change: some are worth one point and some two, so I added `max_points` and an error for codes above an item's maximum.

## Real example 2: patients who miss visits

A trial compared two tablets for toenail infection in 294 patients over up to seven visits. The same data give two different answers to "how fast does the infection clear?":

| Model | Odds of infection per month, older tablet | Extra monthly effect of terbinafine |
|---|---:|---:|
| Population average (GEE) | × 0.84 | × 0.93 (95% CI 0.83 to 1.03) |
| One patient (random intercept) | × 0.68 | × 0.87 (95% CI 0.76 to 1.00) |

Neither is wrong. The first describes the share of patients infected; the second describes one patient over time. Patients differ a lot (random-intercept SD 4.0), so the two are far apart. `marginal_prob()` averages the second model over patients, and the results then agree: 18.3% against 16.7% infected at month six on the older tablet.

The evidence for the newer tablet depends on this choice: the one-patient interval just excludes no effect and the population interval does not. Infected patients were not clearly more likely to stop attending (odds ratio 0.71, 95% CI 0.26 to 1.94), but the interval is too wide to rule it out.

## Quality

[R CMD check](outputs/check.log) passes with no errors, warnings or notes. Tests cover every way to split 12 items into right, wrong and blank, shuffled input, conflicting duplicates and invalid codes.

## Limits

The TIMSS extract has no sampling weights, so the averages describe these students, not the two countries. The 50% line is my choice for illustration; TIMSS has no pass mark.

## Files

[Worked example](outputs/scoring.html) · [TIMSS analysis](inst/analysis/01_blank_rules.R) · [Repeated visits](inst/analysis/02_repeated_visits.R) · [Tables](outputs/tables) · [Sources](SOURCES.md)

## Run it

`Rscript tools/rebuild.R` installs what is needed, runs the tests and rebuilds every table.

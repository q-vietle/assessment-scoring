# roundscore

**An R package for scoring tests when some questions are left empty.**

A question the student left empty, a question skipped by design and a typing error are three different things. Many scoring scripts turn all three into "wrong". This package keeps them apart, lists every data error, and shows what each scoring rule would change.

```r
library(roundscore)
s <- example_spec()
x <- example_responses()
error_report(x, s)            # what is wrong in the data
score_responses(x, s, "zero") # scores under a stated rule
compare_blank_rules(x, s)     # what the other rule would change
```

Two real data sets show why that matters.

## A school test: which rule is fairer?

1,769 students from Australia and Chinese Taipei answered 11 TIMSS 2011 mathematics questions. Australian students left 22% of the written questions empty, Taiwanese students 8%. If empty questions are left out of the score and not counted as wrong, 121 students move over a 50% line and the gap between the countries shrinks by 8% (95% CI 6% to 10%).

Which rule is closer to the truth depends on who leaves questions empty.

<p align="center"><img src="outputs/figures/who-blank-1.png" width="760" alt="Share of written questions left empty, by number of multiple-choice questions right. It falls from about a third to under 7 percent"></p>

Mostly the students who struggle. Hardly any ran out of time. What would the empty answers have been worth? Judging by students with the same multiple-choice score who did answer, about 15% of the points for the Australian blanks, against 35% on the questions they answered.

<p align="center"><img src="outputs/figures/rules-plot-1.png" width="760" alt="Average score by country under three rules. The gap is 35.8 points if blanks count as wrong, 35.7 with expected points and 32.9 if left out"></p>

With those expected points the gap is the same as when blanks count as wrong. "Leave out" is the odd one: it flatters students who skip what they cannot do. For a single student, "wrong" can still be a little hard: 65 would move over the 50% line with the expected points.

## A medical trial: does one tablet work better?

294 patients with a toenail infection took one of two tablets, terbinafine or itraconazole, and came for up to seven visits. The outcome is whether the infection was moderate or severe. Two standard models disagree on whether terbinafine works better. The patients themselves, one row each, show why the question is harder than it looks.

<p align="center"><img src="outputs/figures/patients-1.png" width="760" alt="One row per patient and one column per visit. In more than half of the rows the infection is never moderate or severe"></p>

More than half (163) never had a moderate or severe infection at any visit. They cannot show whether a tablet works on a bad one.

The others do get better, but not at a steady pace.

<p align="center"><img src="outputs/figures/months-1.png" width="760" alt="Share with a moderate or severe infection by month. It falls until month six and then stays flat, while the model expects a steady fall"></p>

Both models assume the same relative improvement every month for a year. The infection clears in the first six months and then nothing changes, which fits tablets taken for twelve weeks.

A simpler question avoids that. Of the 109 patients who started with a bad infection, how many still had one?

<p align="center"><img src="outputs/figures/started-1.png" width="760" alt="Share still moderate or severe by visit. The two tablets are level for three months, then terbinafine is ahead"></p>

At the last visit it was 5 of 55 on terbinafine and 12 of 54 on itraconazole. That could still be chance (p = 0.07).

<details>
<summary>The two models</summary>

| Model | Odds of a moderate or severe infection per month, itraconazole | Extra monthly effect of terbinafine |
|---|---:|---:|
| Population average (GEE) | × 0.84 | × 0.93 (95% CI 0.83 to 1.03) |
| One patient (random intercept) | × 0.68 | × 0.87 (95% CI 0.76 to 1.00) |

The first describes the share of patients, the second describes one patient over time. `marginal_prob()` averages the second over patients, and the two then agree: 18.3% against 16.7% at month six on itraconazole. Patients with a bad infection were not clearly more likely to stop coming (odds ratio 0.71, 95% CI 0.26 to 1.94).

</details>

## Can the scores be trusted?

The package gives the published points for all 1,769 students. Real questions also shaped the design: some are worth one point and some two, which is why there is a `max_points` setting and an error for codes above a question's maximum.

Tests cover every way to split 12 questions into right, wrong and empty, shuffled input, conflicting duplicates and invalid codes. [R CMD check](outputs/check.log) passes with no errors, warnings or notes.

The TIMSS extract has no sampling weights, so the averages describe these students and not the two countries. The 50% line is mine; TIMSS has no pass mark.

## Files

[Worked example](outputs/scoring.html) · [TIMSS analysis](inst/analysis/01_blank_rules.R) · [Repeated visits](inst/analysis/02_repeated_visits.R) · [Tables](outputs/tables) · [Sources](SOURCES.md)

`Rscript tools/rebuild.R` installs what is needed, runs the tests and rebuilds every table.

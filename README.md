# roundscore

roundscore is an R package that scores tests with blank answers under a stated rule. It keeps blank items, items skipped by design and invalid codes apart, lists every data error, and shows how the choice of rule changes scores and pass rates. On TIMSS 2011 mathematics data for 1,710 students, leaving blank items out of the score narrows the gap between Australia and Chinese Taipei by 8% (95% CI 6% to 10%). Giving blank items the points they would be expected to earn leaves the gap almost unchanged.

## The package

A blank answer, an item that a student was told to skip and a typing error in the data file are three different things. Scoring scripts often turn all three into a wrong answer. That lowers some scores for reasons unrelated to the student, and the error in the data file stays hidden.

```r
# install.packages("remotes")
remotes::install_github("q-vietle/assessment-scoring")

library(roundscore)
spec <- example_spec()          # 12 items, at least 8 valid answers, pass mark 60
answers <- example_responses()  # one row per person, round and item

error_report(answers, spec)
```

```
           error_type person_id round item_id response n_rows
1       out_of_domain       P04     1     q05        E      1
2 duplicate_identical       P04     2     q03        A      2
3  duplicate_conflict       P04     2     q08    B | C      2
```

The invalid code `E` is reported and left out of the score. It is not counted as wrong.

```r
score_responses(answers, spec, "zero")
```

```
  person_id round n_valid n_blank points max_points score  pass
1       P01     1      12       0      8         12  66.7  TRUE
2       P01     2      12       0     10         12  83.3  TRUE
3       P02     1       8       4      6         12  50.0 FALSE
4       P02     2       7       5      5         12    NA    NA
```

The fourth record has seven valid answers, fewer than the eight that the specification asks for, so it gets no score.

```r
compare_blank_rules(answers, spec)
```

```
  round n_scored pass_pct_zero pass_pct_prorate n_changed
1     1        4            75              100         1
2     2        3           100              100         0
```

One student in round 1 passes or fails depending on the rule.

| Function | Returns |
|---|---|
| `scoring_spec()` | The scoring rules: items, valid codes, key, points, codes for blanks and skips, pass mark |
| `validate_responses()` | Every response in one of five classes: valid, blank, skipped, invalid, no record |
| `error_report()` | One row per data error, with what was done about it |
| `score_responses()` | Points, percentage and pass or fail for each person and round |
| `compare_blank_rules()` | Pass rates under both rules and the number of records that change |

Two rules are available for blank items. `"zero"` counts them as wrong. `"prorate"` leaves them out, so the score is the share of points among answered items.

## Data

The answers of 1,769 students from Australia and Chinese Taipei to 11 mathematics items of [TIMSS 2011](SOURCES.md), an international school study: five multiple-choice and six written. The raw codes separate items left empty from items the student did not reach. Of the students, 1,710 gave at least six valid answers.

## Methods

- **Rules for blank items:** counted as wrong, left out of the score, or given expected points.
- **Expected points:** each blank written item receives the average result on that item of students from the same country with the same multiple-choice score. Blank multiple-choice items stay at zero.
- **Reduction in the gap:** the change in the difference between the country averages relative to counting blanks as wrong, with a bootstrap of students within country. The expected points are estimated again in every sample.
- **Who is scored:** the main results use students with at least six valid answers. A second analysis keeps everyone.

## Results

Australian students left 22% of the written items blank, and students from Chinese Taipei 8%. Blanks are concentrated among students with low multiple-choice scores:

<p align="center"><img src="outputs/figures/who-blank-1.png" width="760" alt="Share of written items left blank by number of multiple-choice items right. It falls from about a third to below 7 percent in both countries"></p>

Few blanks come from running out of time: 5% are coded as not reached. Leaving blanks out therefore removes items that the student would probably have found hard. For Australian students the expected points are 20% of the maximum on blank items, compared with 35% on the written items they answered.

<p align="center"><img src="outputs/figures/rules-plot-1.png" width="760" alt="Average score by country under three rules. The gap is 35.8 points when blanks count as wrong, 35.5 with expected points and 32.9 when they are left out"></p>

| Rule for blank items | Gap (points) | Reduction in the gap (95% CI) | Same, all 1,769 students | Students who move above 50% |
|---|---:|---:|---:|---:|
| Counted as wrong | 35.8 | | | |
| Expected points | 35.5 | 0.7% (-1.1% to 2.4%) | 1.1% (-0.7% to 3.0%) | 75 |
| Left out | 32.9 | 8.1% (6.1% to 10.2%) | 10.2% (8.0% to 12.3%) | 121 |

For the comparison between countries, counting blanks as wrong is close to the estimate, and leaving them out favors the group with more blanks. For individual students, counting blanks as wrong is somewhat strict: 75 of 1,710 would move above a 50% line with the expected points. Keeping the 59 students with fewer than six valid answers, 51 of them from Australia, makes the effect of leaving blanks out larger.

### Checks

The points from the package equal the scored file published with the data for all 1,769 students. Tests also cover every split of 12 items into right, wrong and blank, shuffled input, conflicting duplicates and invalid codes. [R CMD check](outputs/check.log) reports no errors, warnings or notes.

### Limitations

- The expected points assume that students who left an item blank would have done as well as similar students who answered it. If they knew less, their expected points are lower, which moves the estimate toward counting blanks as wrong.
- The file has no school or class identifier. Students in one class resemble each other, so the true intervals are probably wider.
- The file has no sampling weights, so the averages describe these students and not the two countries.
- TIMSS has no pass mark. The 50% line only shows the effect of a rule.

## Files

[Worked example](outputs/scoring.html) · [TIMSS analysis](inst/analysis/01_blank_rules.R) · [Reduction in the gap](outputs/tables/timss_gap_reduction.csv) · [Numbers on this page](outputs/readme_numbers.csv) · [Data source](SOURCES.md)

`Rscript tools/rebuild.R` installs the package and its dependencies, runs the tests, and rebuilds every table and figure.

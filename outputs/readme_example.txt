           error_type person_id round item_id response n_rows
1       out_of_domain       P04     1     q05        E      1
2 duplicate_identical       P04     2     q03        A      2
3  duplicate_conflict       P04     2     q08    B | C      2
                                                        action
1 item not scored: left out of the score, not counted as wrong
2                           identical records collapsed to one
3 item not scored: left out of the score, not counted as wrong

  person_id round n_valid n_blank points max_points score  pass
1       P01     1      12       0      8         12  66.7  TRUE
2       P01     2      12       0     10         12  83.3  TRUE
3       P02     1       8       4      6         12  50.0 FALSE
4       P02     2       7       5      5         12    NA    NA
5       P03     1      10       0      6         10  60.0  TRUE
6       P03     2       8       2      7         10  70.0  TRUE
7       P04     1      11       0      7         11  63.6  TRUE
8       P04     2      11       0      8         11  72.7  TRUE
9       P05     1       0      12      0         12    NA    NA

  round n_scored pass_pct_zero pass_pct_prorate n_changed
1     1        4            75              100         1
2     2        3           100              100         0

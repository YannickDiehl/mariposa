# =============================================================================
# crosstab — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::crosstab() against SPSS Statistics 32 CROSSTABS.
# Reference output: tests/spss_reference/outputs/crosstab_output.txt
#
# CROSSTABS family honors WEIGHT BY. The reference syntax runs every table
# with SPSS's default /COUNT ROUND CELL: each weighted cell count is rounded
# first, margins are sums of the rounded cells and percentages come from the
# rounded counts. crosstab() reproduces that exactly, so weighted counts are
# integers and asserted at the Spec tier, percentages at Display(1).
#
# Cell caches (cells_*): every Count / Expected Count / % within / % of Total
# / Residual line SPSS prints, one R line per SPSS line (layout and the
# comparison helper: helper-crosstab-cells.R). SPSS's three-way tables
# (TABLES = a BY b BY c) are compared layer by layer with group_by(c); an
# unweighted "Total" layer is the ungrouped two-way table. The weighted
# "Total" layers (Tests 2.3, 2.4, 4.3, 6.3) are not comparable: SPSS sums the
# layers' rounded cells, and crosstab() has no layer argument to reproduce
# that, so they are not cached.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


spss_values <- list(

  # ---- Test 1.1: Gender × Region 2×2 unweighted -----------------------
  test_1_1 = list(
    table = matrix(c(238, 956, 247, 1059), nrow = 2, byrow = TRUE,
                   dimnames = list(c("Male", "Female"), c("East", "West"))),
    row_totals = c(Male = 1194, Female = 1306),
    col_totals = c(East = 485, West = 2015),
    total = 2500
  ),

  # ---- Test 2.1: Gender × Region 2×2 weighted -------------------------
  # crosstab_output.txt:340-360 (/COUNT ROUND CELL)
  test_2_1_weighted = list(
    table = matrix(c(249, 945, 260, 1062), nrow = 2, byrow = TRUE,
                   dimnames = list(c("Male", "Female"), c("East", "West"))),
    row_totals = c(Male = 1194, Female = 1322),
    col_totals = c(East = 509, West = 2007),
    total = 2516,
    row_pct = matrix(c(20.9, 79.1, 19.7, 80.3), nrow = 2, byrow = TRUE),
    col_pct = matrix(c(48.9, 47.1, 51.1, 52.9), nrow = 2, byrow = TRUE),
    total_pct = matrix(c(9.9, 37.6, 10.3, 42.2), nrow = 2, byrow = TRUE)
  ),

  # ---- Test 2.2: Education × Employment 4×5 weighted ------------------
  # crosstab_output.txt:421-445. The grand total 2518 exceeds the rounded
  # sum of weights (2516): margins are sums of rounded cells.
  test_2_2_weighted = list(
    table = matrix(c(0, 573, 66, 175, 34,
                     0, 420, 52, 139, 29,
                     46, 370, 45, 149, 33,
                     34, 240, 21, 72, 20), nrow = 4, byrow = TRUE),
    row_totals = c(848, 640, 643, 387),
    col_totals = c(80, 1603, 184, 535, 116),
    total = 2518
  ),

  # ---- Test 4.1: Gender × Education by region, weighted (SPLIT FILE) ----
  # crosstab_output.txt:939-960
  test_4_1_weighted = list(
    East = list(table = matrix(c(83, 63, 64, 39, 92, 66, 59, 43), nrow = 2, byrow = TRUE),
                row_totals = c(249, 260), col_totals = c(175, 129, 123, 82),
                total = 509,
                row_pct = matrix(c(33.3, 25.3, 25.7, 15.7, 35.4, 25.4, 22.7, 16.5),
                                 nrow = 2, byrow = TRUE)),
    West = list(table = matrix(c(318, 228, 262, 137, 355, 284, 257, 166), nrow = 2, byrow = TRUE),
                row_totals = c(945, 1062), col_totals = c(673, 512, 519, 303),
                total = 2007,
                row_pct = matrix(c(33.7, 24.1, 27.7, 14.5, 33.4, 26.7, 24.2, 15.6),
                                 nrow = 2, byrow = TRUE))
  ),

  # ===========================================================================
  # CROSSTABS cells, all tests (see header and helper-crosstab-cells.R)
  # ===========================================================================

  # ---- Test 1.1: Gender x Region ----
  cells_1_1 = list(
    all = list(
      count = c(238, 956, 1194,    # crosstab_output.txt:10
                247, 1059, 1306,   # crosstab_output.txt:18
                485, 2015, 2500),  # crosstab_output.txt:26
      expected = c(231.6, 962.4,    # crosstab_output.txt:11
                   253.4, 1052.6),  # crosstab_output.txt:19
      residual = c(6.4, -6.4,   # crosstab_output.txt:15
                   -6.4, 6.4),  # crosstab_output.txt:23
      row_pct = c(19.9, 80.1,   # crosstab_output.txt:12
                  18.9, 81.1,   # crosstab_output.txt:20
                  19.4, 80.6),  # crosstab_output.txt:28
      col_pct = c(49.1, 47.4, 47.8,   # crosstab_output.txt:13
                  50.9, 52.6, 52.2),  # crosstab_output.txt:21
      total_pct = c(9.5, 38.2, 47.8,  # crosstab_output.txt:14
                    9.9, 42.4, 52.2,  # crosstab_output.txt:22
                    19.4, 80.6)       # crosstab_output.txt:30
    )
  ),

  # ---- Test 1.2: Education x Employment ----
  cells_1_2 = list(
    all = list(
      count = c(0, 571, 65, 171, 34, 841,        # crosstab_output.txt:91
                0, 412, 51, 137, 29, 629,        # crosstab_output.txt:97
                44, 366, 44, 145, 32, 631,       # crosstab_output.txt:103
                34, 251, 22, 72, 20, 399,        # crosstab_output.txt:109
                78, 1600, 182, 525, 115, 2500),  # crosstab_output.txt:115
      expected = c(26.2, 538.2, 61.2, 176.6, 38.7,  # crosstab_output.txt:92
                   19.6, 402.6, 45.8, 132.1, 28.9,  # crosstab_output.txt:98
                   19.7, 403.8, 45.9, 132.5, 29.0,  # crosstab_output.txt:104
                   12.4, 255.4, 29.0, 83.8, 18.4),  # crosstab_output.txt:110
      residual = c(-26.2, 32.8, 3.8, -5.6, -4.7,   # crosstab_output.txt:96
                   -19.6, 9.4, 5.2, 4.9, 0.1,      # crosstab_output.txt:102
                   24.3, -37.8, -1.9, 12.5, 3.0,   # crosstab_output.txt:108
                   21.6, -4.4, -7.0, -11.8, 1.6),  # crosstab_output.txt:114
      row_pct = c(0.0, 67.9, 7.7, 20.3, 4.0,   # crosstab_output.txt:93
                  0.0, 65.5, 8.1, 21.8, 4.6,   # crosstab_output.txt:99
                  7.0, 58.0, 7.0, 23.0, 5.1,   # crosstab_output.txt:105
                  8.5, 62.9, 5.5, 18.0, 5.0,   # crosstab_output.txt:111
                  3.1, 64.0, 7.3, 21.0, 4.6),  # crosstab_output.txt:117
      col_pct = c(0.0, 35.7, 35.7, 32.6, 29.6, 33.6,    # crosstab_output.txt:94
                  0.0, 25.8, 28.0, 26.1, 25.2, 25.2,    # crosstab_output.txt:100
                  56.4, 22.9, 24.2, 27.6, 27.8, 25.2,   # crosstab_output.txt:106
                  43.6, 15.7, 12.1, 13.7, 17.4, 16.0),  # crosstab_output.txt:112
      total_pct = c(0.0, 22.8, 2.6, 6.8, 1.4, 33.6,  # crosstab_output.txt:95
                    0.0, 16.5, 2.0, 5.5, 1.2, 25.2,  # crosstab_output.txt:101
                    1.8, 14.6, 1.8, 5.8, 1.3, 25.2,  # crosstab_output.txt:107
                    1.4, 10.0, 0.9, 2.9, 0.8, 16.0,  # crosstab_output.txt:113
                    3.1, 64.0, 7.3, 21.0, 4.6)       # crosstab_output.txt:119
    )
  ),

  # ---- Test 1.3: Life satisfaction x Gender BY Region ----
  cells_1_3 = list(
    East = list(
      count = c(14, 16, 30,      # crosstab_output.txt:165
                29, 29, 58,      # crosstab_output.txt:167
                48, 58, 106,     # crosstab_output.txt:169
                68, 68, 136,     # crosstab_output.txt:171
                69, 66, 135,     # crosstab_output.txt:173
                228, 237, 465),  # crosstab_output.txt:175
      col_pct = c(6.1, 6.8, 6.5,     # crosstab_output.txt:166
                  12.7, 12.2, 12.5,  # crosstab_output.txt:168
                  21.1, 24.5, 22.8,  # crosstab_output.txt:170
                  29.8, 28.7, 29.2,  # crosstab_output.txt:172
                  30.3, 27.8, 29.0)  # crosstab_output.txt:174
    ),
    West = list(
      count = c(46, 42, 88,        # crosstab_output.txt:177
                117, 131, 248,     # crosstab_output.txt:179
                251, 243, 494,     # crosstab_output.txt:181
                261, 334, 595,     # crosstab_output.txt:183
                246, 285, 531,     # crosstab_output.txt:185
                921, 1035, 1956),  # crosstab_output.txt:187
      col_pct = c(5.0, 4.1, 4.5,     # crosstab_output.txt:178
                  12.7, 12.7, 12.7,  # crosstab_output.txt:180
                  27.3, 23.5, 25.3,  # crosstab_output.txt:182
                  28.3, 32.3, 30.4,  # crosstab_output.txt:184
                  26.7, 27.5, 27.1)  # crosstab_output.txt:186
    ),
    Total = list(
      count = c(60, 58, 118,        # crosstab_output.txt:189
                146, 160, 306,      # crosstab_output.txt:191
                299, 301, 600,      # crosstab_output.txt:193
                329, 402, 731,      # crosstab_output.txt:195
                315, 351, 666,      # crosstab_output.txt:197
                1149, 1272, 2421),  # crosstab_output.txt:199
      col_pct = c(5.2, 4.6, 4.9,     # crosstab_output.txt:190
                  12.7, 12.6, 12.6,  # crosstab_output.txt:192
                  26.0, 23.7, 24.8,  # crosstab_output.txt:194
                  28.6, 31.6, 30.2,  # crosstab_output.txt:196
                  27.4, 27.6, 27.5)  # crosstab_output.txt:198
    )
  ),

  # ---- Test 1.4: Life satisfaction x Region BY Gender ----
  cells_1_4 = list(
    Male = list(
      count = c(14, 46, 60,       # crosstab_output.txt:247
                29, 117, 146,     # crosstab_output.txt:249
                48, 251, 299,     # crosstab_output.txt:251
                68, 261, 329,     # crosstab_output.txt:253
                69, 246, 315,     # crosstab_output.txt:255
                228, 921, 1149),  # crosstab_output.txt:257
      col_pct = c(6.1, 5.0, 5.2,     # crosstab_output.txt:248
                  12.7, 12.7, 12.7,  # crosstab_output.txt:250
                  21.1, 27.3, 26.0,  # crosstab_output.txt:252
                  29.8, 28.3, 28.6,  # crosstab_output.txt:254
                  30.3, 26.7, 27.4)  # crosstab_output.txt:256
    ),
    Female = list(
      count = c(16, 42, 58,        # crosstab_output.txt:259
                29, 131, 160,      # crosstab_output.txt:261
                58, 243, 301,      # crosstab_output.txt:263
                68, 334, 402,      # crosstab_output.txt:265
                66, 285, 351,      # crosstab_output.txt:267
                237, 1035, 1272),  # crosstab_output.txt:269
      col_pct = c(6.8, 4.1, 4.6,     # crosstab_output.txt:260
                  12.2, 12.7, 12.6,  # crosstab_output.txt:262
                  24.5, 23.5, 23.7,  # crosstab_output.txt:264
                  28.7, 32.3, 31.6,  # crosstab_output.txt:266
                  27.8, 27.5, 27.6)  # crosstab_output.txt:268
    ),
    Total = list(
      count = c(30, 88, 118,       # crosstab_output.txt:271
                58, 248, 306,      # crosstab_output.txt:273
                106, 494, 600,     # crosstab_output.txt:275
                136, 595, 731,     # crosstab_output.txt:277
                135, 531, 666,     # crosstab_output.txt:279
                465, 1956, 2421),  # crosstab_output.txt:281
      col_pct = c(6.5, 4.5, 4.9,     # crosstab_output.txt:272
                  12.5, 12.7, 12.6,  # crosstab_output.txt:274
                  22.8, 25.3, 24.8,  # crosstab_output.txt:276
                  29.2, 30.4, 30.2,  # crosstab_output.txt:278
                  29.0, 27.1, 27.5)  # crosstab_output.txt:280
    )
  ),

  # ---- Test 2.1: Gender x Region (weighted) ----
  cells_2_1 = list(
    all = list(
      count = c(249, 945, 1194,    # crosstab_output.txt:340
                260, 1062, 1322,   # crosstab_output.txt:348
                509, 2007, 2516),  # crosstab_output.txt:356
      expected = c(241.6, 952.4,    # crosstab_output.txt:341
                   267.4, 1054.6),  # crosstab_output.txt:349
      residual = c(7.4, -7.4,   # crosstab_output.txt:345
                   -7.4, 7.4),  # crosstab_output.txt:353
      row_pct = c(20.9, 79.1,   # crosstab_output.txt:342
                  19.7, 80.3,   # crosstab_output.txt:350
                  20.2, 79.8),  # crosstab_output.txt:358
      col_pct = c(48.9, 47.1, 47.5,   # crosstab_output.txt:343
                  51.1, 52.9, 52.5),  # crosstab_output.txt:351
      total_pct = c(9.9, 37.6, 47.5,   # crosstab_output.txt:344
                    10.3, 42.2, 52.5,  # crosstab_output.txt:352
                    20.2, 79.8)        # crosstab_output.txt:360
    )
  ),

  # ---- Test 2.2: Education x Employment (weighted) ----
  cells_2_2 = list(
    all = list(
      count = c(0, 573, 66, 175, 34, 848,        # crosstab_output.txt:421
                0, 420, 52, 139, 29, 640,        # crosstab_output.txt:427
                46, 370, 45, 149, 33, 643,       # crosstab_output.txt:433
                34, 240, 21, 72, 20, 387,        # crosstab_output.txt:439
                80, 1603, 184, 535, 116, 2518),  # crosstab_output.txt:445
      expected = c(26.9, 539.9, 62.0, 180.2, 39.1,  # crosstab_output.txt:422
                   20.3, 407.4, 46.8, 136.0, 29.5,  # crosstab_output.txt:428
                   20.4, 409.3, 47.0, 136.6, 29.6,  # crosstab_output.txt:434
                   12.3, 246.4, 28.3, 82.2, 17.8),  # crosstab_output.txt:440
      residual = c(-26.9, 33.1, 4.0, -5.2, -5.1,   # crosstab_output.txt:426
                   -20.3, 12.6, 5.2, 3.0, -0.5,    # crosstab_output.txt:432
                   25.6, -39.3, -2.0, 12.4, 3.4,   # crosstab_output.txt:438
                   21.7, -6.4, -7.3, -10.2, 2.2),  # crosstab_output.txt:444
      row_pct = c(0.0, 67.6, 7.8, 20.6, 4.0,   # crosstab_output.txt:423
                  0.0, 65.6, 8.1, 21.7, 4.5,   # crosstab_output.txt:429
                  7.2, 57.5, 7.0, 23.2, 5.1,   # crosstab_output.txt:435
                  8.8, 62.0, 5.4, 18.6, 5.2,   # crosstab_output.txt:441
                  3.2, 63.7, 7.3, 21.2, 4.6),  # crosstab_output.txt:447
      col_pct = c(0.0, 35.7, 35.9, 32.7, 29.3, 33.7,    # crosstab_output.txt:424
                  0.0, 26.2, 28.3, 26.0, 25.0, 25.4,    # crosstab_output.txt:430
                  57.5, 23.1, 24.5, 27.9, 28.4, 25.5,   # crosstab_output.txt:436
                  42.5, 15.0, 11.4, 13.5, 17.2, 15.4),  # crosstab_output.txt:442
      total_pct = c(0.0, 22.8, 2.6, 6.9, 1.4, 33.7,  # crosstab_output.txt:425
                    0.0, 16.7, 2.1, 5.5, 1.2, 25.4,  # crosstab_output.txt:431
                    1.8, 14.7, 1.8, 5.9, 1.3, 25.5,  # crosstab_output.txt:437
                    1.4, 9.5, 0.8, 2.9, 0.8, 15.4,   # crosstab_output.txt:443
                    3.2, 63.7, 7.3, 21.2, 4.6)       # crosstab_output.txt:449
    )
  ),

  # ---- Test 2.3: Life satisfaction x Gender BY Region (weighted; Total layer 248-259 not comparable) ----
  cells_2_3 = list(
    East = list(
      count = c(15, 16, 31,      # crosstab_output.txt:495
                30, 30, 60,      # crosstab_output.txt:497
                50, 62, 112,     # crosstab_output.txt:499
                72, 72, 144,     # crosstab_output.txt:501
                73, 69, 142,     # crosstab_output.txt:503
                240, 249, 489),  # crosstab_output.txt:505
      col_pct = c(6.3, 6.4, 6.3,     # crosstab_output.txt:496
                  12.5, 12.0, 12.3,  # crosstab_output.txt:498
                  20.8, 24.9, 22.9,  # crosstab_output.txt:500
                  30.0, 28.9, 29.4,  # crosstab_output.txt:502
                  30.4, 27.7, 29.0)  # crosstab_output.txt:504
    ),
    West = list(
      count = c(46, 42, 88,        # crosstab_output.txt:507
                117, 130, 247,     # crosstab_output.txt:509
                250, 247, 497,     # crosstab_output.txt:511
                259, 335, 594,     # crosstab_output.txt:513
                240, 284, 524,     # crosstab_output.txt:515
                912, 1038, 1950),  # crosstab_output.txt:517
      col_pct = c(5.0, 4.0, 4.5,     # crosstab_output.txt:508
                  12.8, 12.5, 12.7,  # crosstab_output.txt:510
                  27.4, 23.8, 25.5,  # crosstab_output.txt:512
                  28.4, 32.3, 30.5,  # crosstab_output.txt:514
                  26.3, 27.4, 26.9)  # crosstab_output.txt:516
    )
  ),

  # ---- Test 2.4: Life satisfaction x Region BY Gender (weighted; Total layer 292-303 not comparable) ----
  cells_2_4 = list(
    Male = list(
      count = c(15, 46, 61,       # crosstab_output.txt:577
                30, 117, 147,     # crosstab_output.txt:579
                50, 250, 300,     # crosstab_output.txt:581
                72, 259, 331,     # crosstab_output.txt:583
                73, 240, 313,     # crosstab_output.txt:585
                240, 912, 1152),  # crosstab_output.txt:587
      col_pct = c(6.3, 5.0, 5.3,     # crosstab_output.txt:578
                  12.5, 12.8, 12.8,  # crosstab_output.txt:580
                  20.8, 27.4, 26.0,  # crosstab_output.txt:582
                  30.0, 28.4, 28.7,  # crosstab_output.txt:584
                  30.4, 26.3, 27.2)  # crosstab_output.txt:586
    ),
    Female = list(
      count = c(16, 42, 58,        # crosstab_output.txt:589
                30, 130, 160,      # crosstab_output.txt:591
                62, 247, 309,      # crosstab_output.txt:593
                72, 335, 407,      # crosstab_output.txt:595
                69, 284, 353,      # crosstab_output.txt:597
                249, 1038, 1287),  # crosstab_output.txt:599
      col_pct = c(6.4, 4.0, 4.5,     # crosstab_output.txt:590
                  12.0, 12.5, 12.4,  # crosstab_output.txt:592
                  24.9, 23.8, 24.0,  # crosstab_output.txt:594
                  28.9, 32.3, 31.6,  # crosstab_output.txt:596
                  27.7, 27.4, 27.4)  # crosstab_output.txt:598
    )
  ),

  # ---- Test 3.1: Gender x Education, SPLIT FILE region ----
  cells_3_1 = list(
    East = list(
      count = c(82, 60, 59, 37, 238,      # crosstab_output.txt:670
                88, 61, 56, 42, 247,      # crosstab_output.txt:674
                170, 121, 115, 79, 485),  # crosstab_output.txt:678
      row_pct = c(34.5, 25.2, 24.8, 15.5,   # crosstab_output.txt:671
                  35.6, 24.7, 22.7, 17.0,   # crosstab_output.txt:675
                  35.1, 24.9, 23.7, 16.3),  # crosstab_output.txt:679
      col_pct = c(48.2, 49.6, 51.3, 46.8, 49.1,   # crosstab_output.txt:672
                  51.8, 50.4, 48.7, 53.2, 50.9),  # crosstab_output.txt:676
      total_pct = c(16.9, 12.4, 12.2, 7.6, 49.1,  # crosstab_output.txt:673
                    18.1, 12.6, 11.5, 8.7, 50.9,  # crosstab_output.txt:677
                    35.1, 24.9, 23.7, 16.3)       # crosstab_output.txt:681
    ),
    West = list(
      count = c(319, 229, 261, 147, 956,    # crosstab_output.txt:682
                352, 279, 255, 173, 1059,   # crosstab_output.txt:686
                671, 508, 516, 320, 2015),  # crosstab_output.txt:690
      row_pct = c(33.4, 24.0, 27.3, 15.4,   # crosstab_output.txt:683
                  33.2, 26.3, 24.1, 16.3,   # crosstab_output.txt:687
                  33.3, 25.2, 25.6, 15.9),  # crosstab_output.txt:691
      col_pct = c(47.5, 45.1, 50.6, 45.9, 47.4,   # crosstab_output.txt:684
                  52.5, 54.9, 49.4, 54.1, 52.6),  # crosstab_output.txt:688
      total_pct = c(15.8, 11.4, 13.0, 7.3, 47.4,  # crosstab_output.txt:685
                    17.5, 13.8, 12.7, 8.6, 52.6,  # crosstab_output.txt:689
                    33.3, 25.2, 25.6, 15.9)       # crosstab_output.txt:693
    )
  ),

  # ---- Test 3.2: Life satisfaction x Gender, SPLIT FILE region ----
  cells_3_2 = list(
    East = list(
      count = c(14, 16, 30,      # crosstab_output.txt:730
                29, 29, 58,      # crosstab_output.txt:733
                48, 58, 106,     # crosstab_output.txt:736
                68, 68, 136,     # crosstab_output.txt:739
                69, 66, 135,     # crosstab_output.txt:742
                228, 237, 465),  # crosstab_output.txt:745
      expected = c(14.7, 15.3,   # crosstab_output.txt:731
                   28.4, 29.6,   # crosstab_output.txt:734
                   52.0, 54.0,   # crosstab_output.txt:737
                   66.7, 69.3,   # crosstab_output.txt:740
                   66.2, 68.8),  # crosstab_output.txt:743
      col_pct = c(6.1, 6.8, 6.5,     # crosstab_output.txt:732
                  12.7, 12.2, 12.5,  # crosstab_output.txt:735
                  21.1, 24.5, 22.8,  # crosstab_output.txt:738
                  29.8, 28.7, 29.2,  # crosstab_output.txt:741
                  30.3, 27.8, 29.0)  # crosstab_output.txt:744
    ),
    West = list(
      count = c(46, 42, 88,        # crosstab_output.txt:748
                117, 131, 248,     # crosstab_output.txt:751
                251, 243, 494,     # crosstab_output.txt:754
                261, 334, 595,     # crosstab_output.txt:757
                246, 285, 531,     # crosstab_output.txt:760
                921, 1035, 1956),  # crosstab_output.txt:763
      expected = c(41.4, 46.6,     # crosstab_output.txt:749
                   116.8, 131.2,   # crosstab_output.txt:752
                   232.6, 261.4,   # crosstab_output.txt:755
                   280.2, 314.8,   # crosstab_output.txt:758
                   250.0, 281.0),  # crosstab_output.txt:761
      col_pct = c(5.0, 4.1, 4.5,     # crosstab_output.txt:750
                  12.7, 12.7, 12.7,  # crosstab_output.txt:753
                  27.3, 23.5, 25.3,  # crosstab_output.txt:756
                  28.3, 32.3, 30.4,  # crosstab_output.txt:759
                  26.7, 27.5, 27.1)  # crosstab_output.txt:762
    )
  ),

  # ---- Test 3.3: Education x Employment BY Gender, SPLIT FILE region ----
  cells_3_3 = list(
    East_Male = list(
      count = c(0, 49, 6, 18, 9, 82,       # crosstab_output.txt:814
                0, 40, 7, 10, 3, 60,       # crosstab_output.txt:816
                3, 32, 3, 20, 1, 59,       # crosstab_output.txt:818
                4, 24, 0, 7, 2, 37,        # crosstab_output.txt:820
                7, 145, 16, 55, 15, 238),  # crosstab_output.txt:822
      col_pct = c(0.0, 33.8, 37.5, 32.7, 60.0, 34.5,  # crosstab_output.txt:815
                  0.0, 27.6, 43.8, 18.2, 20.0, 25.2,  # crosstab_output.txt:817
                  42.9, 22.1, 18.8, 36.4, 6.7, 24.8,  # crosstab_output.txt:819
                  57.1, 16.6, 0.0, 12.7, 13.3, 15.5)  # crosstab_output.txt:821
    ),
    East_Female = list(
      count = c(0, 62, 5, 18, 3, 88,      # crosstab_output.txt:824
                0, 39, 5, 16, 1, 61,      # crosstab_output.txt:826
                3, 37, 4, 12, 0, 56,      # crosstab_output.txt:828
                1, 28, 1, 10, 2, 42,      # crosstab_output.txt:830
                4, 166, 15, 56, 6, 247),  # crosstab_output.txt:832
      col_pct = c(0.0, 37.3, 33.3, 32.1, 50.0, 35.6,  # crosstab_output.txt:825
                  0.0, 23.5, 33.3, 28.6, 16.7, 24.7,  # crosstab_output.txt:827
                  75.0, 22.3, 26.7, 21.4, 0.0, 22.7,  # crosstab_output.txt:829
                  25.0, 16.9, 6.7, 17.9, 33.3, 17.0)  # crosstab_output.txt:831
    ),
    East_Total = list(
      count = c(0, 111, 11, 36, 12, 170,     # crosstab_output.txt:834
                0, 79, 12, 26, 4, 121,       # crosstab_output.txt:836
                6, 69, 7, 32, 1, 115,        # crosstab_output.txt:838
                5, 52, 1, 17, 4, 79,         # crosstab_output.txt:840
                11, 311, 31, 111, 21, 485),  # crosstab_output.txt:842
      col_pct = c(0.0, 35.7, 35.5, 32.4, 57.1, 35.1,  # crosstab_output.txt:835
                  0.0, 25.4, 38.7, 23.4, 19.0, 24.9,  # crosstab_output.txt:837
                  54.5, 22.2, 22.6, 28.8, 4.8, 23.7,  # crosstab_output.txt:839
                  45.5, 16.7, 3.2, 15.3, 19.0, 16.3)  # crosstab_output.txt:841
    ),
    West_Male = list(
      count = c(0, 216, 24, 62, 17, 319,     # crosstab_output.txt:844
                0, 144, 16, 58, 11, 229,     # crosstab_output.txt:846
                18, 152, 18, 58, 15, 261,    # crosstab_output.txt:848
                11, 93, 10, 23, 10, 147,     # crosstab_output.txt:850
                29, 605, 68, 201, 53, 956),  # crosstab_output.txt:852
      col_pct = c(0.0, 35.7, 35.3, 30.8, 32.1, 33.4,   # crosstab_output.txt:845
                  0.0, 23.8, 23.5, 28.9, 20.8, 24.0,   # crosstab_output.txt:847
                  62.1, 25.1, 26.5, 28.9, 28.3, 27.3,  # crosstab_output.txt:849
                  37.9, 15.4, 14.7, 11.4, 18.9, 15.4)  # crosstab_output.txt:851
    ),
    West_Female = list(
      count = c(0, 244, 30, 73, 5, 352,       # crosstab_output.txt:854
                0, 189, 23, 53, 14, 279,      # crosstab_output.txt:856
                20, 145, 19, 55, 16, 255,     # crosstab_output.txt:858
                18, 106, 11, 32, 6, 173,      # crosstab_output.txt:860
                38, 684, 83, 213, 41, 1059),  # crosstab_output.txt:862
      col_pct = c(0.0, 35.7, 36.1, 34.3, 12.2, 33.2,   # crosstab_output.txt:855
                  0.0, 27.6, 27.7, 24.9, 34.1, 26.3,   # crosstab_output.txt:857
                  52.6, 21.2, 22.9, 25.8, 39.0, 24.1,  # crosstab_output.txt:859
                  47.4, 15.5, 13.3, 15.0, 14.6, 16.3)  # crosstab_output.txt:861
    ),
    West_Total = list(
      count = c(0, 460, 54, 135, 22, 671,       # crosstab_output.txt:864
                0, 333, 39, 111, 25, 508,       # crosstab_output.txt:866
                38, 297, 37, 113, 31, 516,      # crosstab_output.txt:868
                29, 199, 21, 55, 16, 320,       # crosstab_output.txt:870
                67, 1289, 151, 414, 94, 2015),  # crosstab_output.txt:872
      col_pct = c(0.0, 35.7, 35.8, 32.6, 23.4, 33.3,   # crosstab_output.txt:865
                  0.0, 25.8, 25.8, 26.8, 26.6, 25.2,   # crosstab_output.txt:867
                  56.7, 23.0, 24.5, 27.3, 33.0, 25.6,  # crosstab_output.txt:869
                  43.3, 15.4, 13.9, 13.3, 17.0, 15.9)  # crosstab_output.txt:871
    )
  ),

  # ---- Test 4.1: Gender x Education, weighted, SPLIT FILE region ----
  cells_4_1 = list(
    East = list(
      count = c(83, 63, 64, 39, 249,      # crosstab_output.txt:940
                92, 66, 59, 43, 260,      # crosstab_output.txt:944
                175, 129, 123, 82, 509),  # crosstab_output.txt:948
      row_pct = c(33.3, 25.3, 25.7, 15.7,   # crosstab_output.txt:941
                  35.4, 25.4, 22.7, 16.5,   # crosstab_output.txt:945
                  34.4, 25.3, 24.2, 16.1),  # crosstab_output.txt:949
      col_pct = c(47.4, 48.8, 52.0, 47.6, 48.9,   # crosstab_output.txt:942
                  52.6, 51.2, 48.0, 52.4, 51.1),  # crosstab_output.txt:946
      total_pct = c(16.3, 12.4, 12.6, 7.7, 48.9,  # crosstab_output.txt:943
                    18.1, 13.0, 11.6, 8.4, 51.1,  # crosstab_output.txt:947
                    34.4, 25.3, 24.2, 16.1)       # crosstab_output.txt:951
    ),
    West = list(
      count = c(318, 228, 262, 137, 945,    # crosstab_output.txt:952
                355, 284, 257, 166, 1062,   # crosstab_output.txt:956
                673, 512, 519, 303, 2007),  # crosstab_output.txt:960
      row_pct = c(33.7, 24.1, 27.7, 14.5,   # crosstab_output.txt:953
                  33.4, 26.7, 24.2, 15.6,   # crosstab_output.txt:957
                  33.5, 25.5, 25.9, 15.1),  # crosstab_output.txt:961
      col_pct = c(47.3, 44.5, 50.5, 45.2, 47.1,   # crosstab_output.txt:954
                  52.7, 55.5, 49.5, 54.8, 52.9),  # crosstab_output.txt:958
      total_pct = c(15.8, 11.4, 13.1, 6.8, 47.1,  # crosstab_output.txt:955
                    17.7, 14.2, 12.8, 8.3, 52.9,  # crosstab_output.txt:959
                    33.5, 25.5, 25.9, 15.1)       # crosstab_output.txt:963
    )
  ),

  # ---- Test 4.2: Life satisfaction x Gender, weighted, SPLIT FILE region ----
  cells_4_2 = list(
    East = list(
      count = c(15, 16, 31,      # crosstab_output.txt:1000
                30, 30, 60,      # crosstab_output.txt:1003
                50, 62, 112,     # crosstab_output.txt:1006
                72, 72, 144,     # crosstab_output.txt:1009
                73, 69, 142,     # crosstab_output.txt:1012
                240, 249, 489),  # crosstab_output.txt:1015
      expected = c(15.2, 15.8,   # crosstab_output.txt:1001
                   29.4, 30.6,   # crosstab_output.txt:1004
                   55.0, 57.0,   # crosstab_output.txt:1007
                   70.7, 73.3,   # crosstab_output.txt:1010
                   69.7, 72.3),  # crosstab_output.txt:1013
      col_pct = c(6.3, 6.4, 6.3,     # crosstab_output.txt:1002
                  12.5, 12.0, 12.3,  # crosstab_output.txt:1005
                  20.8, 24.9, 22.9,  # crosstab_output.txt:1008
                  30.0, 28.9, 29.4,  # crosstab_output.txt:1011
                  30.4, 27.7, 29.0)  # crosstab_output.txt:1014
    ),
    West = list(
      count = c(46, 42, 88,        # crosstab_output.txt:1018
                117, 130, 247,     # crosstab_output.txt:1021
                250, 247, 497,     # crosstab_output.txt:1024
                259, 335, 594,     # crosstab_output.txt:1027
                240, 284, 524,     # crosstab_output.txt:1030
                912, 1038, 1950),  # crosstab_output.txt:1033
      expected = c(41.2, 46.8,     # crosstab_output.txt:1019
                   115.5, 131.5,   # crosstab_output.txt:1022
                   232.4, 264.6,   # crosstab_output.txt:1025
                   277.8, 316.2,   # crosstab_output.txt:1028
                   245.1, 278.9),  # crosstab_output.txt:1031
      col_pct = c(5.0, 4.0, 4.5,     # crosstab_output.txt:1020
                  12.8, 12.5, 12.7,  # crosstab_output.txt:1023
                  27.4, 23.8, 25.5,  # crosstab_output.txt:1026
                  28.4, 32.3, 30.5,  # crosstab_output.txt:1029
                  26.3, 27.4, 26.9)  # crosstab_output.txt:1032
    )
  ),

  # ---- Test 4.3: Education x Employment BY Gender, weighted, SPLIT FILE region (Total layers 568-577/598-607 not comparable) ----
  cells_4_3 = list(
    East_Male = list(
      count = c(0, 48, 6, 20, 9, 83,       # crosstab_output.txt:1084
                0, 42, 7, 11, 3, 63,       # crosstab_output.txt:1086
                3, 34, 4, 23, 1, 65,       # crosstab_output.txt:1088
                4, 25, 0, 8, 2, 39,        # crosstab_output.txt:1090
                7, 149, 17, 62, 15, 250),  # crosstab_output.txt:1092
      col_pct = c(0.0, 32.2, 35.3, 32.3, 60.0, 33.2,  # crosstab_output.txt:1085
                  0.0, 28.2, 41.2, 17.7, 20.0, 25.2,  # crosstab_output.txt:1087
                  42.9, 22.8, 23.5, 37.1, 6.7, 26.0,  # crosstab_output.txt:1089
                  57.1, 16.8, 0.0, 12.9, 13.3, 15.6)  # crosstab_output.txt:1091
    ),
    East_Female = list(
      count = c(0, 64, 5, 19, 3, 91,      # crosstab_output.txt:1094
                0, 41, 5, 18, 1, 65,      # crosstab_output.txt:1096
                3, 38, 4, 13, 0, 58,      # crosstab_output.txt:1098
                1, 28, 1, 11, 2, 43,      # crosstab_output.txt:1100
                4, 171, 15, 61, 6, 257),  # crosstab_output.txt:1102
      col_pct = c(0.0, 37.4, 33.3, 31.1, 50.0, 35.4,  # crosstab_output.txt:1095
                  0.0, 24.0, 33.3, 29.5, 16.7, 25.3,  # crosstab_output.txt:1097
                  75.0, 22.2, 26.7, 21.3, 0.0, 22.6,  # crosstab_output.txt:1099
                  25.0, 16.4, 6.7, 18.0, 33.3, 16.7)  # crosstab_output.txt:1101
    ),
    West_Male = list(
      count = c(0, 216, 24, 62, 17, 319,     # crosstab_output.txt:1114
                0, 144, 16, 57, 11, 228,     # crosstab_output.txt:1116
                19, 152, 18, 59, 15, 263,    # crosstab_output.txt:1118
                10, 86, 9, 22, 10, 137,      # crosstab_output.txt:1120
                29, 598, 67, 200, 53, 947),  # crosstab_output.txt:1122
      col_pct = c(0.0, 36.1, 35.8, 31.0, 32.1, 33.7,   # crosstab_output.txt:1115
                  0.0, 24.1, 23.9, 28.5, 20.8, 24.1,   # crosstab_output.txt:1117
                  65.5, 25.4, 26.9, 29.5, 28.3, 27.8,  # crosstab_output.txt:1119
                  34.5, 14.4, 13.4, 11.0, 18.9, 14.5)  # crosstab_output.txt:1121
    ),
    West_Female = list(
      count = c(0, 245, 31, 74, 5, 355,       # crosstab_output.txt:1124
                0, 193, 24, 53, 15, 285,      # crosstab_output.txt:1126
                21, 146, 19, 54, 16, 256,     # crosstab_output.txt:1128
                18, 100, 11, 31, 5, 165,      # crosstab_output.txt:1130
                39, 684, 85, 212, 41, 1061),  # crosstab_output.txt:1132
      col_pct = c(0.0, 35.8, 36.5, 34.9, 12.2, 33.5,   # crosstab_output.txt:1125
                  0.0, 28.2, 28.2, 25.0, 36.6, 26.9,   # crosstab_output.txt:1127
                  53.8, 21.3, 22.4, 25.5, 39.0, 24.1,  # crosstab_output.txt:1129
                  46.2, 14.6, 12.9, 14.6, 12.2, 15.6)  # crosstab_output.txt:1131
    )
  ),

  # ---- Test 5.1: Income x Life satisfaction (missing values) ----
  cells_5_1 = list(
    all = list(
      count = c(4, 0, 0, 0, 0, 4,                # crosstab_output.txt:1210
                2, 0, 1, 0, 0, 3,                # crosstab_output.txt:1213
                3, 2, 0, 0, 0, 5,                # crosstab_output.txt:1216
                1, 3, 1, 0, 0, 5,                # crosstab_output.txt:1219
                2, 2, 1, 1, 0, 6,                # crosstab_output.txt:1222
                3, 4, 1, 1, 0, 9,                # crosstab_output.txt:1225
                4, 5, 2, 1, 0, 12,               # crosstab_output.txt:1228
                2, 1, 6, 1, 0, 10,               # crosstab_output.txt:1231
                8, 4, 6, 0, 0, 18,               # crosstab_output.txt:1234
                3, 8, 6, 2, 0, 19,               # crosstab_output.txt:1237
                5, 6, 11, 1, 0, 23,              # crosstab_output.txt:1240
                10, 12, 12, 4, 0, 38,            # crosstab_output.txt:1243
                11, 11, 14, 4, 0, 40,            # crosstab_output.txt:1246
                7, 18, 10, 1, 0, 36,             # crosstab_output.txt:1249
                8, 9, 9, 4, 0, 30,               # crosstab_output.txt:1252
                16, 13, 21, 4, 0, 54,            # crosstab_output.txt:1255
                11, 21, 19, 5, 0, 56,            # crosstab_output.txt:1258
                0, 8, 13, 15, 18, 54,            # crosstab_output.txt:1261
                0, 8, 16, 20, 26, 70,            # crosstab_output.txt:1264
                0, 8, 10, 20, 17, 55,            # crosstab_output.txt:1267
                0, 7, 23, 18, 21, 69,            # crosstab_output.txt:1270
                0, 7, 14, 20, 13, 54,            # crosstab_output.txt:1273
                0, 11, 16, 15, 18, 60,           # crosstab_output.txt:1276
                0, 13, 15, 24, 16, 68,           # crosstab_output.txt:1279
                0, 12, 16, 22, 19, 69,           # crosstab_output.txt:1282
                0, 11, 16, 26, 17, 70,           # crosstab_output.txt:1285
                0, 14, 19, 21, 11, 65,           # crosstab_output.txt:1288
                0, 12, 18, 25, 13, 68,           # crosstab_output.txt:1291
                0, 11, 22, 12, 15, 60,           # crosstab_output.txt:1294
                0, 7, 12, 23, 11, 53,            # crosstab_output.txt:1297
                0, 6, 13, 22, 16, 57,            # crosstab_output.txt:1300
                0, 9, 18, 25, 16, 68,            # crosstab_output.txt:1303
                0, 0, 8, 14, 26, 48,             # crosstab_output.txt:1306
                0, 0, 9, 17, 25, 51,             # crosstab_output.txt:1309
                0, 0, 10, 15, 16, 41,            # crosstab_output.txt:1312
                0, 0, 8, 15, 18, 41,             # crosstab_output.txt:1315
                0, 0, 11, 11, 14, 36,            # crosstab_output.txt:1318
                0, 0, 8, 13, 23, 44,             # crosstab_output.txt:1321
                0, 0, 9, 12, 14, 35,             # crosstab_output.txt:1324
                0, 0, 10, 15, 16, 41,            # crosstab_output.txt:1327
                0, 0, 9, 15, 16, 40,             # crosstab_output.txt:1330
                0, 0, 7, 12, 15, 34,             # crosstab_output.txt:1333
                0, 0, 0, 13, 15, 28,             # crosstab_output.txt:1336
                0, 0, 4, 9, 14, 27,              # crosstab_output.txt:1339
                0, 0, 2, 10, 7, 19,              # crosstab_output.txt:1342
                0, 0, 6, 10, 17, 33,             # crosstab_output.txt:1345
                0, 0, 7, 9, 10, 26,              # crosstab_output.txt:1348
                0, 0, 8, 6, 6, 20,               # crosstab_output.txt:1351
                0, 0, 3, 15, 8, 26,              # crosstab_output.txt:1354
                0, 0, 4, 11, 7, 22,              # crosstab_output.txt:1357
                0, 0, 3, 6, 4, 13,               # crosstab_output.txt:1360
                0, 0, 4, 7, 10, 21,              # crosstab_output.txt:1363
                0, 0, 2, 10, 3, 15,              # crosstab_output.txt:1366
                0, 0, 0, 3, 1, 4,                # crosstab_output.txt:1369
                0, 0, 3, 1, 1, 5,                # crosstab_output.txt:1372
                0, 0, 1, 4, 5, 10,               # crosstab_output.txt:1375
                0, 0, 1, 4, 3, 8,                # crosstab_output.txt:1378
                0, 0, 1, 7, 4, 12,               # crosstab_output.txt:1381
                0, 0, 3, 3, 4, 10,               # crosstab_output.txt:1384
                0, 0, 3, 6, 1, 10,               # crosstab_output.txt:1387
                0, 0, 1, 2, 2, 5,                # crosstab_output.txt:1390
                0, 0, 0, 3, 3, 6,                # crosstab_output.txt:1393
                0, 0, 3, 0, 2, 5,                # crosstab_output.txt:1396
                0, 0, 4, 2, 3, 9,                # crosstab_output.txt:1399
                0, 0, 0, 3, 2, 5,                # crosstab_output.txt:1402
                0, 0, 2, 0, 1, 3,                # crosstab_output.txt:1405
                0, 0, 1, 3, 1, 5,                # crosstab_output.txt:1408
                0, 0, 2, 0, 3, 5,                # crosstab_output.txt:1411
                0, 0, 1, 1, 6, 8,                # crosstab_output.txt:1414
                0, 0, 1, 0, 0, 1,                # crosstab_output.txt:1417
                0, 0, 1, 3, 2, 6,                # crosstab_output.txt:1420
                0, 0, 1, 0, 2, 3,                # crosstab_output.txt:1423
                0, 0, 3, 15, 8, 26,              # crosstab_output.txt:1426
                100, 263, 525, 642, 585, 2115),  # crosstab_output.txt:1429
      row_pct = c(100.0, 0.0, 0.0, 0.0, 0.0,     # crosstab_output.txt:1211
                  66.7, 0.0, 33.3, 0.0, 0.0,     # crosstab_output.txt:1214
                  60.0, 40.0, 0.0, 0.0, 0.0,     # crosstab_output.txt:1217
                  20.0, 60.0, 20.0, 0.0, 0.0,    # crosstab_output.txt:1220
                  33.3, 33.3, 16.7, 16.7, 0.0,   # crosstab_output.txt:1223
                  33.3, 44.4, 11.1, 11.1, 0.0,   # crosstab_output.txt:1226
                  33.3, 41.7, 16.7, 8.3, 0.0,    # crosstab_output.txt:1229
                  20.0, 10.0, 60.0, 10.0, 0.0,   # crosstab_output.txt:1232
                  44.4, 22.2, 33.3, 0.0, 0.0,    # crosstab_output.txt:1235
                  15.8, 42.1, 31.6, 10.5, 0.0,   # crosstab_output.txt:1238
                  21.7, 26.1, 47.8, 4.3, 0.0,    # crosstab_output.txt:1241
                  26.3, 31.6, 31.6, 10.5, 0.0,   # crosstab_output.txt:1244
                  27.5, 27.5, 35.0, 10.0, 0.0,   # crosstab_output.txt:1247
                  19.4, 50.0, 27.8, 2.8, 0.0,    # crosstab_output.txt:1250
                  26.7, 30.0, 30.0, 13.3, 0.0,   # crosstab_output.txt:1253
                  29.6, 24.1, 38.9, 7.4, 0.0,    # crosstab_output.txt:1256
                  19.6, 37.5, 33.9, 8.9, 0.0,    # crosstab_output.txt:1259
                  0.0, 14.8, 24.1, 27.8, 33.3,   # crosstab_output.txt:1262
                  0.0, 11.4, 22.9, 28.6, 37.1,   # crosstab_output.txt:1265
                  0.0, 14.5, 18.2, 36.4, 30.9,   # crosstab_output.txt:1268
                  0.0, 10.1, 33.3, 26.1, 30.4,   # crosstab_output.txt:1271
                  0.0, 13.0, 25.9, 37.0, 24.1,   # crosstab_output.txt:1274
                  0.0, 18.3, 26.7, 25.0, 30.0,   # crosstab_output.txt:1277
                  0.0, 19.1, 22.1, 35.3, 23.5,   # crosstab_output.txt:1280
                  0.0, 17.4, 23.2, 31.9, 27.5,   # crosstab_output.txt:1283
                  0.0, 15.7, 22.9, 37.1, 24.3,   # crosstab_output.txt:1286
                  0.0, 21.5, 29.2, 32.3, 16.9,   # crosstab_output.txt:1289
                  0.0, 17.6, 26.5, 36.8, 19.1,   # crosstab_output.txt:1292
                  0.0, 18.3, 36.7, 20.0, 25.0,   # crosstab_output.txt:1295
                  0.0, 13.2, 22.6, 43.4, 20.8,   # crosstab_output.txt:1298
                  0.0, 10.5, 22.8, 38.6, 28.1,   # crosstab_output.txt:1301
                  0.0, 13.2, 26.5, 36.8, 23.5,   # crosstab_output.txt:1304
                  0.0, 0.0, 16.7, 29.2, 54.2,    # crosstab_output.txt:1307
                  0.0, 0.0, 17.6, 33.3, 49.0,    # crosstab_output.txt:1310
                  0.0, 0.0, 24.4, 36.6, 39.0,    # crosstab_output.txt:1313
                  0.0, 0.0, 19.5, 36.6, 43.9,    # crosstab_output.txt:1316
                  0.0, 0.0, 30.6, 30.6, 38.9,    # crosstab_output.txt:1319
                  0.0, 0.0, 18.2, 29.5, 52.3,    # crosstab_output.txt:1322
                  0.0, 0.0, 25.7, 34.3, 40.0,    # crosstab_output.txt:1325
                  0.0, 0.0, 24.4, 36.6, 39.0,    # crosstab_output.txt:1328
                  0.0, 0.0, 22.5, 37.5, 40.0,    # crosstab_output.txt:1331
                  0.0, 0.0, 20.6, 35.3, 44.1,    # crosstab_output.txt:1334
                  0.0, 0.0, 0.0, 46.4, 53.6,     # crosstab_output.txt:1337
                  0.0, 0.0, 14.8, 33.3, 51.9,    # crosstab_output.txt:1340
                  0.0, 0.0, 10.5, 52.6, 36.8,    # crosstab_output.txt:1343
                  0.0, 0.0, 18.2, 30.3, 51.5,    # crosstab_output.txt:1346
                  0.0, 0.0, 26.9, 34.6, 38.5,    # crosstab_output.txt:1349
                  0.0, 0.0, 40.0, 30.0, 30.0,    # crosstab_output.txt:1352
                  0.0, 0.0, 11.5, 57.7, 30.8,    # crosstab_output.txt:1355
                  0.0, 0.0, 18.2, 50.0, 31.8,    # crosstab_output.txt:1358
                  0.0, 0.0, 23.1, 46.2, 30.8,    # crosstab_output.txt:1361
                  0.0, 0.0, 19.0, 33.3, 47.6,    # crosstab_output.txt:1364
                  0.0, 0.0, 13.3, 66.7, 20.0,    # crosstab_output.txt:1367
                  0.0, 0.0, 0.0, 75.0, 25.0,     # crosstab_output.txt:1370
                  0.0, 0.0, 60.0, 20.0, 20.0,    # crosstab_output.txt:1373
                  0.0, 0.0, 10.0, 40.0, 50.0,    # crosstab_output.txt:1376
                  0.0, 0.0, 12.5, 50.0, 37.5,    # crosstab_output.txt:1379
                  0.0, 0.0, 8.3, 58.3, 33.3,     # crosstab_output.txt:1382
                  0.0, 0.0, 30.0, 30.0, 40.0,    # crosstab_output.txt:1385
                  0.0, 0.0, 30.0, 60.0, 10.0,    # crosstab_output.txt:1388
                  0.0, 0.0, 20.0, 40.0, 40.0,    # crosstab_output.txt:1391
                  0.0, 0.0, 0.0, 50.0, 50.0,     # crosstab_output.txt:1394
                  0.0, 0.0, 60.0, 0.0, 40.0,     # crosstab_output.txt:1397
                  0.0, 0.0, 44.4, 22.2, 33.3,    # crosstab_output.txt:1400
                  0.0, 0.0, 0.0, 60.0, 40.0,     # crosstab_output.txt:1403
                  0.0, 0.0, 66.7, 0.0, 33.3,     # crosstab_output.txt:1406
                  0.0, 0.0, 20.0, 60.0, 20.0,    # crosstab_output.txt:1409
                  0.0, 0.0, 40.0, 0.0, 60.0,     # crosstab_output.txt:1412
                  0.0, 0.0, 12.5, 12.5, 75.0,    # crosstab_output.txt:1415
                  0.0, 0.0, 100.0, 0.0, 0.0,     # crosstab_output.txt:1418
                  0.0, 0.0, 16.7, 50.0, 33.3,    # crosstab_output.txt:1421
                  0.0, 0.0, 33.3, 0.0, 66.7,     # crosstab_output.txt:1424
                  0.0, 0.0, 11.5, 57.7, 30.8,    # crosstab_output.txt:1427
                  4.7, 12.4, 24.8, 30.4, 27.7),  # crosstab_output.txt:1430
      col_pct = c(4.0, 0.0, 0.0, 0.0, 0.0, 0.2,   # crosstab_output.txt:1212
                  2.0, 0.0, 0.2, 0.0, 0.0, 0.1,   # crosstab_output.txt:1215
                  3.0, 0.8, 0.0, 0.0, 0.0, 0.2,   # crosstab_output.txt:1218
                  1.0, 1.1, 0.2, 0.0, 0.0, 0.2,   # crosstab_output.txt:1221
                  2.0, 0.8, 0.2, 0.2, 0.0, 0.3,   # crosstab_output.txt:1224
                  3.0, 1.5, 0.2, 0.2, 0.0, 0.4,   # crosstab_output.txt:1227
                  4.0, 1.9, 0.4, 0.2, 0.0, 0.6,   # crosstab_output.txt:1230
                  2.0, 0.4, 1.1, 0.2, 0.0, 0.5,   # crosstab_output.txt:1233
                  8.0, 1.5, 1.1, 0.0, 0.0, 0.9,   # crosstab_output.txt:1236
                  3.0, 3.0, 1.1, 0.3, 0.0, 0.9,   # crosstab_output.txt:1239
                  5.0, 2.3, 2.1, 0.2, 0.0, 1.1,   # crosstab_output.txt:1242
                  10.0, 4.6, 2.3, 0.6, 0.0, 1.8,  # crosstab_output.txt:1245
                  11.0, 4.2, 2.7, 0.6, 0.0, 1.9,  # crosstab_output.txt:1248
                  7.0, 6.8, 1.9, 0.2, 0.0, 1.7,   # crosstab_output.txt:1251
                  8.0, 3.4, 1.7, 0.6, 0.0, 1.4,   # crosstab_output.txt:1254
                  16.0, 4.9, 4.0, 0.6, 0.0, 2.6,  # crosstab_output.txt:1257
                  11.0, 8.0, 3.6, 0.8, 0.0, 2.6,  # crosstab_output.txt:1260
                  0.0, 3.0, 2.5, 2.3, 3.1, 2.6,   # crosstab_output.txt:1263
                  0.0, 3.0, 3.0, 3.1, 4.4, 3.3,   # crosstab_output.txt:1266
                  0.0, 3.0, 1.9, 3.1, 2.9, 2.6,   # crosstab_output.txt:1269
                  0.0, 2.7, 4.4, 2.8, 3.6, 3.3,   # crosstab_output.txt:1272
                  0.0, 2.7, 2.7, 3.1, 2.2, 2.6,   # crosstab_output.txt:1275
                  0.0, 4.2, 3.0, 2.3, 3.1, 2.8,   # crosstab_output.txt:1278
                  0.0, 4.9, 2.9, 3.7, 2.7, 3.2,   # crosstab_output.txt:1281
                  0.0, 4.6, 3.0, 3.4, 3.2, 3.3,   # crosstab_output.txt:1284
                  0.0, 4.2, 3.0, 4.0, 2.9, 3.3,   # crosstab_output.txt:1287
                  0.0, 5.3, 3.6, 3.3, 1.9, 3.1,   # crosstab_output.txt:1290
                  0.0, 4.6, 3.4, 3.9, 2.2, 3.2,   # crosstab_output.txt:1293
                  0.0, 4.2, 4.2, 1.9, 2.6, 2.8,   # crosstab_output.txt:1296
                  0.0, 2.7, 2.3, 3.6, 1.9, 2.5,   # crosstab_output.txt:1299
                  0.0, 2.3, 2.5, 3.4, 2.7, 2.7,   # crosstab_output.txt:1302
                  0.0, 3.4, 3.4, 3.9, 2.7, 3.2,   # crosstab_output.txt:1305
                  0.0, 0.0, 1.5, 2.2, 4.4, 2.3,   # crosstab_output.txt:1308
                  0.0, 0.0, 1.7, 2.6, 4.3, 2.4,   # crosstab_output.txt:1311
                  0.0, 0.0, 1.9, 2.3, 2.7, 1.9,   # crosstab_output.txt:1314
                  0.0, 0.0, 1.5, 2.3, 3.1, 1.9,   # crosstab_output.txt:1317
                  0.0, 0.0, 2.1, 1.7, 2.4, 1.7,   # crosstab_output.txt:1320
                  0.0, 0.0, 1.5, 2.0, 3.9, 2.1,   # crosstab_output.txt:1323
                  0.0, 0.0, 1.7, 1.9, 2.4, 1.7,   # crosstab_output.txt:1326
                  0.0, 0.0, 1.9, 2.3, 2.7, 1.9,   # crosstab_output.txt:1329
                  0.0, 0.0, 1.7, 2.3, 2.7, 1.9,   # crosstab_output.txt:1332
                  0.0, 0.0, 1.3, 1.9, 2.6, 1.6,   # crosstab_output.txt:1335
                  0.0, 0.0, 0.0, 2.0, 2.6, 1.3,   # crosstab_output.txt:1338
                  0.0, 0.0, 0.8, 1.4, 2.4, 1.3,   # crosstab_output.txt:1341
                  0.0, 0.0, 0.4, 1.6, 1.2, 0.9,   # crosstab_output.txt:1344
                  0.0, 0.0, 1.1, 1.6, 2.9, 1.6,   # crosstab_output.txt:1347
                  0.0, 0.0, 1.3, 1.4, 1.7, 1.2,   # crosstab_output.txt:1350
                  0.0, 0.0, 1.5, 0.9, 1.0, 0.9,   # crosstab_output.txt:1353
                  0.0, 0.0, 0.6, 2.3, 1.4, 1.2,   # crosstab_output.txt:1356
                  0.0, 0.0, 0.8, 1.7, 1.2, 1.0,   # crosstab_output.txt:1359
                  0.0, 0.0, 0.6, 0.9, 0.7, 0.6,   # crosstab_output.txt:1362
                  0.0, 0.0, 0.8, 1.1, 1.7, 1.0,   # crosstab_output.txt:1365
                  0.0, 0.0, 0.4, 1.6, 0.5, 0.7,   # crosstab_output.txt:1368
                  0.0, 0.0, 0.0, 0.5, 0.2, 0.2,   # crosstab_output.txt:1371
                  0.0, 0.0, 0.6, 0.2, 0.2, 0.2,   # crosstab_output.txt:1374
                  0.0, 0.0, 0.2, 0.6, 0.9, 0.5,   # crosstab_output.txt:1377
                  0.0, 0.0, 0.2, 0.6, 0.5, 0.4,   # crosstab_output.txt:1380
                  0.0, 0.0, 0.2, 1.1, 0.7, 0.6,   # crosstab_output.txt:1383
                  0.0, 0.0, 0.6, 0.5, 0.7, 0.5,   # crosstab_output.txt:1386
                  0.0, 0.0, 0.6, 0.9, 0.2, 0.5,   # crosstab_output.txt:1389
                  0.0, 0.0, 0.2, 0.3, 0.3, 0.2,   # crosstab_output.txt:1392
                  0.0, 0.0, 0.0, 0.5, 0.5, 0.3,   # crosstab_output.txt:1395
                  0.0, 0.0, 0.6, 0.0, 0.3, 0.2,   # crosstab_output.txt:1398
                  0.0, 0.0, 0.8, 0.3, 0.5, 0.4,   # crosstab_output.txt:1401
                  0.0, 0.0, 0.0, 0.5, 0.3, 0.2,   # crosstab_output.txt:1404
                  0.0, 0.0, 0.4, 0.0, 0.2, 0.1,   # crosstab_output.txt:1407
                  0.0, 0.0, 0.2, 0.5, 0.2, 0.2,   # crosstab_output.txt:1410
                  0.0, 0.0, 0.4, 0.0, 0.5, 0.2,   # crosstab_output.txt:1413
                  0.0, 0.0, 0.2, 0.2, 1.0, 0.4,   # crosstab_output.txt:1416
                  0.0, 0.0, 0.2, 0.0, 0.0, 0.0,   # crosstab_output.txt:1419
                  0.0, 0.0, 0.2, 0.5, 0.3, 0.3,   # crosstab_output.txt:1422
                  0.0, 0.0, 0.2, 0.0, 0.3, 0.1,   # crosstab_output.txt:1425
                  0.0, 0.0, 0.6, 2.3, 1.4, 1.2)   # crosstab_output.txt:1428
    )
  ),

  # ---- Test 5.2: Political orientation x Life satisfaction ----
  cells_5_2 = list(
    all = list(
      count = c(16, 49, 80, 103, 102, 350,       # crosstab_output.txt:1468
                31, 75, 126, 166, 150, 548,      # crosstab_output.txt:1470
                40, 103, 201, 234, 223, 801,     # crosstab_output.txt:1472
                18, 49, 109, 141, 105, 422,      # crosstab_output.txt:1474
                6, 12, 33, 22, 34, 107,          # crosstab_output.txt:1476
                111, 288, 549, 666, 614, 2228),  # crosstab_output.txt:1478
      total_pct = c(0.7, 2.2, 3.6, 4.6, 4.6, 15.7,    # crosstab_output.txt:1469
                    1.4, 3.4, 5.7, 7.5, 6.7, 24.6,    # crosstab_output.txt:1471
                    1.8, 4.6, 9.0, 10.5, 10.0, 36.0,  # crosstab_output.txt:1473
                    0.8, 2.2, 4.9, 6.3, 4.7, 18.9,    # crosstab_output.txt:1475
                    0.3, 0.5, 1.5, 1.0, 1.5, 4.8,     # crosstab_output.txt:1477
                    5.0, 12.9, 24.6, 29.9, 27.6)      # crosstab_output.txt:1479
    )
  ),

  # ---- Test 6.1: Political orientation x Region BY Gender ----
  cells_6_1 = list(
    Male = list(
      count = c(30, 140, 170,     # crosstab_output.txt:1509
                58, 219, 277,     # crosstab_output.txt:1511
                81, 313, 394,     # crosstab_output.txt:1513
                41, 171, 212,     # crosstab_output.txt:1515
                6, 42, 48,        # crosstab_output.txt:1517
                216, 885, 1101),  # crosstab_output.txt:1519
      col_pct = c(13.9, 15.8, 15.4,  # crosstab_output.txt:1510
                  26.9, 24.7, 25.2,  # crosstab_output.txt:1512
                  37.5, 35.4, 35.8,  # crosstab_output.txt:1514
                  19.0, 19.3, 19.3,  # crosstab_output.txt:1516
                  2.8, 4.7, 4.4)     # crosstab_output.txt:1518
    ),
    Female = list(
      count = c(42, 149, 191,     # crosstab_output.txt:1521
                50, 245, 295,     # crosstab_output.txt:1523
                80, 347, 427,     # crosstab_output.txt:1525
                36, 188, 224,     # crosstab_output.txt:1527
                19, 42, 61,       # crosstab_output.txt:1529
                227, 971, 1198),  # crosstab_output.txt:1531
      col_pct = c(18.5, 15.3, 15.9,  # crosstab_output.txt:1522
                  22.0, 25.2, 24.6,  # crosstab_output.txt:1524
                  35.2, 35.7, 35.6,  # crosstab_output.txt:1526
                  15.9, 19.4, 18.7,  # crosstab_output.txt:1528
                  8.4, 4.3, 5.1)     # crosstab_output.txt:1530
    ),
    Total = list(
      count = c(72, 289, 361,      # crosstab_output.txt:1533
                108, 464, 572,     # crosstab_output.txt:1535
                161, 660, 821,     # crosstab_output.txt:1537
                77, 359, 436,      # crosstab_output.txt:1539
                25, 84, 109,       # crosstab_output.txt:1541
                443, 1856, 2299),  # crosstab_output.txt:1543
      col_pct = c(16.3, 15.6, 15.7,  # crosstab_output.txt:1534
                  24.4, 25.0, 24.9,  # crosstab_output.txt:1536
                  36.3, 35.6, 35.7,  # crosstab_output.txt:1538
                  17.4, 19.3, 19.0,  # crosstab_output.txt:1540
                  5.6, 4.5, 4.7)     # crosstab_output.txt:1542
    )
  ),

  # ---- Test 6.2: Political orientation x Gender BY Region ----
  cells_6_2 = list(
    East = list(
      count = c(30, 42, 72,      # crosstab_output.txt:1566
                58, 50, 108,     # crosstab_output.txt:1568
                81, 80, 161,     # crosstab_output.txt:1570
                41, 36, 77,      # crosstab_output.txt:1572
                6, 19, 25,       # crosstab_output.txt:1574
                216, 227, 443),  # crosstab_output.txt:1576
      col_pct = c(13.9, 18.5, 16.3,  # crosstab_output.txt:1567
                  26.9, 22.0, 24.4,  # crosstab_output.txt:1569
                  37.5, 35.2, 36.3,  # crosstab_output.txt:1571
                  19.0, 15.9, 17.4,  # crosstab_output.txt:1573
                  2.8, 8.4, 5.6)     # crosstab_output.txt:1575
    ),
    West = list(
      count = c(140, 149, 289,    # crosstab_output.txt:1578
                219, 245, 464,    # crosstab_output.txt:1580
                313, 347, 660,    # crosstab_output.txt:1582
                171, 188, 359,    # crosstab_output.txt:1584
                42, 42, 84,       # crosstab_output.txt:1586
                885, 971, 1856),  # crosstab_output.txt:1588
      col_pct = c(15.8, 15.3, 15.6,  # crosstab_output.txt:1579
                  24.7, 25.2, 25.0,  # crosstab_output.txt:1581
                  35.4, 35.7, 35.6,  # crosstab_output.txt:1583
                  19.3, 19.4, 19.3,  # crosstab_output.txt:1585
                  4.7, 4.3, 4.5)     # crosstab_output.txt:1587
    ),
    Total = list(
      count = c(170, 191, 361,      # crosstab_output.txt:1590
                277, 295, 572,      # crosstab_output.txt:1592
                394, 427, 821,      # crosstab_output.txt:1594
                212, 224, 436,      # crosstab_output.txt:1596
                48, 61, 109,        # crosstab_output.txt:1598
                1101, 1198, 2299),  # crosstab_output.txt:1600
      col_pct = c(15.4, 15.9, 15.7,  # crosstab_output.txt:1591
                  25.2, 24.6, 24.9,  # crosstab_output.txt:1593
                  35.8, 35.6, 35.7,  # crosstab_output.txt:1595
                  19.3, 18.7, 19.0,  # crosstab_output.txt:1597
                  4.4, 5.1, 4.7)     # crosstab_output.txt:1599
    )
  ),

  # ---- Test 6.3: Political orientation x Region BY Gender, weighted (Total layer 982-993 not comparable) ----
  cells_6_3 = list(
    Male = list(
      count = c(32, 138, 170,     # crosstab_output.txt:1623
                60, 214, 274,     # crosstab_output.txt:1625
                86, 310, 396,     # crosstab_output.txt:1627
                43, 168, 211,     # crosstab_output.txt:1629
                6, 43, 49,        # crosstab_output.txt:1631
                227, 873, 1100),  # crosstab_output.txt:1633
      col_pct = c(14.1, 15.8, 15.5,  # crosstab_output.txt:1624
                  26.4, 24.5, 24.9,  # crosstab_output.txt:1626
                  37.9, 35.5, 36.0,  # crosstab_output.txt:1628
                  18.9, 19.2, 19.2,  # crosstab_output.txt:1630
                  2.6, 4.9, 4.5)     # crosstab_output.txt:1632
    ),
    Female = list(
      count = c(44, 150, 194,     # crosstab_output.txt:1635
                53, 246, 299,     # crosstab_output.txt:1637
                83, 349, 432,     # crosstab_output.txt:1639
                38, 189, 227,     # crosstab_output.txt:1641
                21, 42, 63,       # crosstab_output.txt:1643
                239, 976, 1215),  # crosstab_output.txt:1645
      col_pct = c(18.4, 15.4, 16.0,  # crosstab_output.txt:1636
                  22.2, 25.2, 24.6,  # crosstab_output.txt:1638
                  34.7, 35.8, 35.6,  # crosstab_output.txt:1640
                  15.9, 19.4, 18.7,  # crosstab_output.txt:1642
                  8.8, 4.3, 5.2)     # crosstab_output.txt:1644
    )
  ),

  # ---- Test 6.4: Political orientation x Gender BY Region, weighted ----
  cells_6_4 = list(
    East = list(
      count = c(32, 44, 76,      # crosstab_output.txt:1680
                60, 53, 113,     # crosstab_output.txt:1682
                86, 83, 169,     # crosstab_output.txt:1684
                43, 38, 81,      # crosstab_output.txt:1686
                6, 21, 27,       # crosstab_output.txt:1688
                227, 239, 466),  # crosstab_output.txt:1690
      col_pct = c(14.1, 18.4, 16.3,  # crosstab_output.txt:1681
                  26.4, 22.2, 24.2,  # crosstab_output.txt:1683
                  37.9, 34.7, 36.3,  # crosstab_output.txt:1685
                  18.9, 15.9, 17.4,  # crosstab_output.txt:1687
                  2.6, 8.8, 5.8)     # crosstab_output.txt:1689
    ),
    West = list(
      count = c(138, 150, 288,   # crosstab_output.txt:1692
                214, 246, 460,   # crosstab_output.txt:1694
                310, 349, 659,   # crosstab_output.txt:1696
                168, 189, 357,   # crosstab_output.txt:1698
                43, 42, 85,      # crosstab_output.txt:1700
                873, 976, 1849), # crosstab_output.txt:1702
      col_pct = c(15.8, 15.4, 15.6,  # crosstab_output.txt:1693
                  24.5, 25.2, 24.9,  # crosstab_output.txt:1695
                  35.5, 35.8, 35.6,  # crosstab_output.txt:1697
                  19.2, 19.4, 19.3,  # crosstab_output.txt:1699
                  4.9, 4.3, 4.6)     # crosstab_output.txt:1701
    )
  )
)


data(survey_data, envir = environment())


test_that("Test 1.1: crosstab gender × region 2x2 unweighted — matches SPSS", {
  r <- survey_data |> crosstab(gender, region)
  spss <- spss_values$test_1_1

  # Validate cell counts
  for (rn in rownames(spss$table)) {
    for (cn in colnames(spss$table)) {
      actual <- r$table[rn, cn]
      assert_spss_count(actual, spss$table[rn, cn],
                        label = sprintf("[1.1] cell %s × %s", rn, cn))
    }
  }
  # Row/column totals
  for (rn in names(spss$row_totals)) {
    assert_spss_count(r$row_totals[rn], spss$row_totals[rn],
                      label = sprintf("[1.1] row total %s", rn))
  }
  for (cn in names(spss$col_totals)) {
    assert_spss_count(r$col_totals[cn], spss$col_totals[cn],
                      label = sprintf("[1.1] col total %s", cn))
  }
  assert_spss_count(r$total, spss$total, label = "[1.1] grand total")
})

# Counts, margins and (optionally) percentages of one weighted table
compare_weighted_table <- function(r, spss, scenario, pct = c("row", "col", "total")) {
  for (i in seq_len(nrow(spss$table))) {
    for (j in seq_len(ncol(spss$table))) {
      assert_spss_count(unname(r$table[i, j]), spss$table[i, j],
                        label = sprintf("[%s] cell %d,%d", scenario, i, j))
    }
  }
  for (i in seq_along(spss$row_totals)) {
    assert_spss_count(unname(r$row_totals[i]), unname(spss$row_totals[i]),
                      label = sprintf("[%s] row total %d", scenario, i))
  }
  for (j in seq_along(spss$col_totals)) {
    assert_spss_count(unname(r$col_totals[j]), unname(spss$col_totals[j]),
                      label = sprintf("[%s] col total %d", scenario, j))
  }
  assert_spss_count(unname(r$total), spss$total,
                    label = sprintf("[%s] grand total", scenario))
  for (type in pct) {
    ref <- spss[[paste0(type, "_pct")]]
    if (is.null(ref)) next
    got <- r[[paste0(type, "_pct")]]
    for (i in seq_len(nrow(ref))) {
      for (j in seq_len(ncol(ref))) {
        assert_spss(unname(got[i, j]), ref[i, j], tier = "display", precision = 1,
                    label = sprintf("[%s] %s %% %d,%d", scenario, type, i, j))
      }
    }
  }
}

test_that("Test 2.1: crosstab gender × region weighted — matches SPSS (ROUND CELL)", {
  r <- survey_data |>
    crosstab(gender, region, weights = sampling_weight, percentages = "all")
  compare_weighted_table(r, spss_values$test_2_1_weighted, "2.1")
})

test_that("Test 2.2: crosstab education × employment weighted — margins are sums of rounded cells", {
  r <- survey_data |> crosstab(education, employment, weights = sampling_weight)
  compare_weighted_table(r, spss_values$test_2_2_weighted, "2.2", pct = character(0))
})

test_that("Test 4.1: crosstab gender × education weighted, grouped by region — matches SPSS", {
  r <- survey_data |> group_by(region) |>
    crosstab(gender, education, weights = sampling_weight)
  for (res in r$results) {
    rg <- as.character(res$group_info$region)
    compare_weighted_table(res, spss_values$test_4_1_weighted[[rg]],
                           sprintf("4.1 %s", rg), pct = "row")
  }
})

# -----------------------------------------------------------------------------
# Every printed CROSSTABS cell, all six scenarios
# -----------------------------------------------------------------------------

# crosstab() with all three percentage types (optionally weighted)
xt_all <- function(data, row, col, weighted = FALSE) {
  if (weighted) {
    crosstab(data, {{ row }}, {{ col }}, weights = sampling_weight,
             percentages = "all")
  } else {
    crosstab(data, {{ row }}, {{ col }}, percentages = "all")
  }
}

test_that("Test 1.1: gender × region — all CROSSTABS cells match SPSS", {
  assert_xt_cells(xt_all(survey_data, gender, region),
                  spss_values$cells_1_1$all, "[1.1]")
})

test_that("Test 1.2: education × employment — all CROSSTABS cells match SPSS", {
  assert_xt_cells(xt_all(survey_data, education, employment),
                  spss_values$cells_1_2$all, "[1.2]")
})

test_that("Test 1.3: life_satisfaction × gender BY region — layers match SPSS", {
  sp <- spss_values$cells_1_3
  g <- survey_data |> group_by(region) |> xt_all(life_satisfaction, gender)
  for (rg in c("East", "West")) {
    assert_xt_cells(xt_layer(g, region = rg), sp[[rg]], sprintf("[1.3 %s]", rg))
  }
  assert_xt_cells(xt_all(survey_data, life_satisfaction, gender), sp$Total,
                  "[1.3 Total]")
})

test_that("Test 1.4: life_satisfaction × region BY gender — layers match SPSS", {
  sp <- spss_values$cells_1_4
  g <- survey_data |> group_by(gender) |> xt_all(life_satisfaction, region)
  for (gd in c("Male", "Female")) {
    assert_xt_cells(xt_layer(g, gender = gd), sp[[gd]], sprintf("[1.4 %s]", gd))
  }
  assert_xt_cells(xt_all(survey_data, life_satisfaction, region), sp$Total,
                  "[1.4 Total]")
})

test_that("Test 2.1: gender × region weighted — all CROSSTABS cells match SPSS", {
  assert_xt_cells(xt_all(survey_data, gender, region, weighted = TRUE),
                  spss_values$cells_2_1$all, "[2.1]")
})

test_that("Test 2.2: education × employment weighted — all CROSSTABS cells match SPSS", {
  assert_xt_cells(xt_all(survey_data, education, employment, weighted = TRUE),
                  spss_values$cells_2_2$all, "[2.2]")
})

test_that("Test 2.3: life_satisfaction × gender BY region weighted — layers match SPSS", {
  sp <- spss_values$cells_2_3
  g <- survey_data |> group_by(region) |>
    xt_all(life_satisfaction, gender, weighted = TRUE)
  for (rg in c("East", "West")) {
    assert_xt_cells(xt_layer(g, region = rg), sp[[rg]], sprintf("[2.3 %s]", rg))
  }
})

test_that("Test 2.4: life_satisfaction × region BY gender weighted — layers match SPSS", {
  sp <- spss_values$cells_2_4
  g <- survey_data |> group_by(gender) |>
    xt_all(life_satisfaction, region, weighted = TRUE)
  for (gd in c("Male", "Female")) {
    assert_xt_cells(xt_layer(g, gender = gd), sp[[gd]], sprintf("[2.4 %s]", gd))
  }
})

test_that("Test 3.1: crosstab gender × education grouped by region — matches SPSS", {
  sp <- spss_values$cells_3_1
  g <- survey_data |> group_by(region) |> xt_all(gender, education)
  expect_equal(length(g$results), 2L)
  for (rg in c("East", "West")) {
    assert_xt_cells(xt_layer(g, region = rg), sp[[rg]], sprintf("[3.1 %s]", rg))
  }
})

test_that("Test 3.2: life_satisfaction × gender grouped by region — matches SPSS", {
  sp <- spss_values$cells_3_2
  g <- survey_data |> group_by(region) |> xt_all(life_satisfaction, gender)
  for (rg in c("East", "West")) {
    assert_xt_cells(xt_layer(g, region = rg), sp[[rg]], sprintf("[3.2 %s]", rg))
  }
})

test_that("Test 3.3: education × employment BY gender, grouped by region — matches SPSS", {
  sp <- spss_values$cells_3_3
  g  <- survey_data |> group_by(region, gender) |> xt_all(education, employment)
  gt <- survey_data |> group_by(region) |> xt_all(education, employment)
  for (rg in c("East", "West")) {
    for (gd in c("Male", "Female")) {
      assert_xt_cells(xt_layer(g, region = rg, gender = gd),
                      sp[[paste(rg, gd, sep = "_")]], sprintf("[3.3 %s %s]", rg, gd))
    }
    assert_xt_cells(xt_layer(gt, region = rg), sp[[paste(rg, "Total", sep = "_")]],
                    sprintf("[3.3 %s Total]", rg))
  }
})

test_that("Test 4.1: gender × education weighted, grouped by region — all cells match SPSS", {
  sp <- spss_values$cells_4_1
  g <- survey_data |> group_by(region) |> xt_all(gender, education, weighted = TRUE)
  for (rg in c("East", "West")) {
    assert_xt_cells(xt_layer(g, region = rg), sp[[rg]], sprintf("[4.1 %s]", rg))
  }
})

test_that("Test 4.2: life_satisfaction × gender weighted, grouped by region — matches SPSS", {
  sp <- spss_values$cells_4_2
  g <- survey_data |> group_by(region) |>
    xt_all(life_satisfaction, gender, weighted = TRUE)
  for (rg in c("East", "West")) {
    assert_xt_cells(xt_layer(g, region = rg), sp[[rg]], sprintf("[4.2 %s]", rg))
  }
})

test_that("Test 4.3: education × employment BY gender weighted, grouped by region — matches SPSS", {
  sp <- spss_values$cells_4_3
  g <- survey_data |> group_by(region, gender) |>
    xt_all(education, employment, weighted = TRUE)
  for (rg in c("East", "West")) {
    for (gd in c("Male", "Female")) {
      assert_xt_cells(xt_layer(g, region = rg, gender = gd),
                      sp[[paste(rg, gd, sep = "_")]], sprintf("[4.3 %s %s]", rg, gd))
    }
  }
})

test_that("Test 5.1: income × life_satisfaction (missing values, 73 rows) — matches SPSS", {
  # Cases missing on either variable are excluded (N = 2115); income codes
  # are ordered numerically as in SPSS
  assert_xt_cells(xt_all(survey_data, income, life_satisfaction),
                  spss_values$cells_5_1$all, "[5.1]")
})

test_that("Test 5.2: political_orientation × life_satisfaction — matches SPSS", {
  assert_xt_cells(xt_all(survey_data, political_orientation, life_satisfaction),
                  spss_values$cells_5_2$all, "[5.2]")
})

test_that("Test 6.1: political_orientation × region BY gender — layers match SPSS", {
  sp <- spss_values$cells_6_1
  g <- survey_data |> group_by(gender) |> xt_all(political_orientation, region)
  for (gd in c("Male", "Female")) {
    assert_xt_cells(xt_layer(g, gender = gd), sp[[gd]], sprintf("[6.1 %s]", gd))
  }
  assert_xt_cells(xt_all(survey_data, political_orientation, region), sp$Total,
                  "[6.1 Total]")
})

test_that("Test 6.2: political_orientation × gender BY region — layers match SPSS", {
  sp <- spss_values$cells_6_2
  g <- survey_data |> group_by(region) |> xt_all(political_orientation, gender)
  for (rg in c("East", "West")) {
    assert_xt_cells(xt_layer(g, region = rg), sp[[rg]], sprintf("[6.2 %s]", rg))
  }
  assert_xt_cells(xt_all(survey_data, political_orientation, gender), sp$Total,
                  "[6.2 Total]")
})

test_that("Test 6.3: political_orientation × region BY gender weighted — layers match SPSS", {
  sp <- spss_values$cells_6_3
  g <- survey_data |> group_by(gender) |>
    xt_all(political_orientation, region, weighted = TRUE)
  for (gd in c("Male", "Female")) {
    assert_xt_cells(xt_layer(g, gender = gd), sp[[gd]], sprintf("[6.3 %s]", gd))
  }
})

test_that("Test 6.4: political_orientation × gender BY region weighted — layers match SPSS", {
  sp <- spss_values$cells_6_4
  g <- survey_data |> group_by(region) |>
    xt_all(political_orientation, gender, weighted = TRUE)
  assert_xt_cells(xt_layer(g, region = "East"), sp$East, "[6.4 East]")
  assert_xt_cells(xt_layer(g, region = "West"), sp$West, "[6.4 West]")
})


# =============================================================================
# Adjusted standardized residuals (0.6.17) — property-based (Charter Tier 4
# until the SPSS /CELLS=ASRESID reference run lands, see .claude/BACKLOG.md).
# Oracle: the Haberman (1973) formula as implemented independently by
# stats::chisq.test()$stdres.
# =============================================================================

test_that("Adjusted residuals match chisq.test()$stdres (unweighted)", {
  r <- crosstab(survey_data, gender, region)
  ref <- suppressWarnings(
    chisq.test(table(survey_data$gender, survey_data$region), correct = FALSE)
  )
  for (i in seq_len(nrow(r$adj_residuals))) {
    for (j in seq_len(ncol(r$adj_residuals))) {
      assert_spss(r$adj_residuals[i, j], unname(ref$stdres[i, j]),
                  tier = "display", precision = 5,
                  label = sprintf("adj.residual[%d,%d] gender x region", i, j))
      assert_spss(r$expected[i, j], unname(ref$expected[i, j]),
                  tier = "display", precision = 5,
                  label = sprintf("expected[%d,%d] gender x region", i, j))
    }
  }
})

test_that("Weighted adjusted residuals follow the Haberman formula on the rounded counts", {
  r <- crosstab(survey_data, gender, region, weights = sampling_weight)

  # Independent recomputation from the weighted contingency table with
  # SPSS's /COUNT ROUND CELL (cells rounded before any statistic)
  d <- survey_data[!is.na(survey_data$gender) & !is.na(survey_data$region) &
                     !is.na(survey_data$sampling_weight), ]
  tab <- round(xtabs(sampling_weight ~ gender + region, data = d))
  rt <- rowSums(tab); ct <- colSums(tab); N <- sum(tab)
  E <- outer(rt, ct) / N
  expected_res <- (tab - E) / sqrt(E * outer(1 - rt / N, 1 - ct / N))

  for (i in seq_len(nrow(r$adj_residuals))) {
    for (j in seq_len(ncol(r$adj_residuals))) {
      assert_spss(r$adj_residuals[i, j], unname(expected_res[i, j]),
                  tier = "display", precision = 5,
                  label = sprintf("weighted adj.residual[%d,%d]", i, j))
    }
  }
})


# =============================================================================
# Case Processing Summary with weights — SPSS 32
# =============================================================================
# References: weights_parity_output.txt S2c (sampling_weight) and S2d
# (w_wide = 0.35 + MOD(id, 10) * 0.30), reference_gaps_output.txt G1
# (sampling_weight, /COUNT ROUND CELL, expected counts and adjusted
# residuals). With weights SPSS reports as Valid the total of the rounded
# cells and as Missing what rounding leaves of the sum of weights (never
# negative): valid 2516, missing .092 of 2516.092; valid 4251, missing 0
# of 4250.
# =============================================================================

ct_w_data <- survey_data
ct_w_data$w_wide <- 0.35 + (ct_w_data$id %% 10) * 0.30

assert_case_summary <- function(r, valid, missing, total, case) {
  assert_spss(r$n_valid, valid, tier = "display", precision = 0,
              label = paste(case, "valid N"))
  assert_spss(r$n_valid / r$n_total * 100, 100.0, tier = "display",
              precision = 1, label = paste(case, "valid percent"))
  assert_spss(r$n_missing, missing, tier = "display", precision = 3,
              label = paste(case, "missing N"))
  assert_spss(r$n_missing / r$n_total * 100, 0, tier = "display",
              precision = 1, label = paste(case, "missing percent"))
  assert_spss(r$n_total, total, tier = "display", precision = 3,
              label = paste(case, "total N"))
}

test_that("S2c/G1: weighted Case Processing Summary matches SPSS 32", {
  r <- crosstab(survey_data, gender, region, weights = sampling_weight)
  # weights_parity_output.txt:384, reference_gaps_output.txt:439
  assert_case_summary(r, 2516, 0.092, 2516.092, "S2c")
  out <- capture.output(print(summary(r)))
  expect_true(any(grepl("Missing: 0.092 (weighted)", out, fixed = TRUE)))

  # G1 cells (reference_gaps_output.txt:445-452): count, expected count,
  # adjusted residual
  ref_count <- rbind(c(249, 945), c(260, 1062))
  ref_expected <- rbind(c(241.6, 952.4), c(267.4, 1054.6))
  ref_adj <- rbind(c(0.7, -0.7), c(-0.7, 0.7))
  for (i in 1:2) for (j in 1:2) {
    assert_spss_count(r$table[i, j], ref_count[i, j],
                      label = sprintf("G1 count [%d,%d]", i, j))
    assert_spss(r$expected[i, j], ref_expected[i, j], tier = "display",
                precision = 1, label = sprintf("G1 expected [%d,%d]", i, j))
    assert_spss(r$adj_residuals[i, j], ref_adj[i, j], tier = "display",
                precision = 1, label = sprintf("G1 adjusted residual [%d,%d]", i, j))
  }
  for (k in 1:2) {
    assert_spss_count(r$row_totals[[k]], c(1194, 1322)[k],
                      label = sprintf("G1 row total %d", k))
    assert_spss_count(r$col_totals[[k]], c(509, 2007)[k],
                      label = sprintf("G1 column total %d", k))
  }
  for (i in 1:2) {
    assert_spss(sum(r$expected[i, ]), c(1194, 1322)[i], tier = "display",
                precision = 1, label = sprintf("G1 expected row total %d", i))
  }
  for (j in 1:2) {
    assert_spss(sum(r$expected[, j]), c(509, 2007)[j], tier = "display",
                precision = 1, label = sprintf("G1 expected column total %d", j))
  }
})

test_that("S2d: valid N is the total of the rounded cells (4251 of 4250)", {
  r <- crosstab(ct_w_data, gender, region, weights = w_wide)
  # weights_parity_output.txt:482
  assert_case_summary(r, 4251, 0, 4250, "S2d")
  # weights_parity_output.txt:489-491
  ref <- rbind(c(420, 1620), c(418, 1793))
  for (i in 1:2) for (j in 1:2) {
    assert_spss_count(r$table[i, j], ref[i, j],
                      label = sprintf("S2d count [%d,%d]", i, j))
  }
  for (k in 1:2) {
    assert_spss_count(r$row_totals[[k]], c(2040, 2211)[k],
                      label = sprintf("S2d row total %d", k))
    assert_spss_count(r$col_totals[[k]], c(838, 3413)[k],
                      label = sprintf("S2d column total %d", k))
  }
  assert_spss_count(r$total, 4251, label = "S2d table total")
})


# =============================================================================
# SPSS 32 CROSSTABS statistics — Chi-Square Tests and Symmetric Measures
# =============================================================================
# Every statistic of the Chi-Square Tests and Symmetric Measures tables that
# mariposa computes, per table (layer), printed strings at Display tier:
#   Pearson Chi-Square (value, df, Sig.)         chi_square()
#   Continuity Correction (2 x 2)                chi_square(correct = TRUE)
#   Fisher's Exact Test, Exact Sig. (2-sided)    fisher_test()
#   N of Valid Cases                             chi_square()$n
#   Phi, Cramer's V (value, Approx. Sig.)        chi_square()
#   Gamma (value, Approx. Sig.)                  chi_square()
#   Kendall's tau-b (value)                      kendall_tau()   unweighted
#   Spearman Correlation (value, T, Sig.)        spearman_rho()  unweighted
#   Pearson's R (value, Sig.)                    pearson_cor()   unweighted
# The variables enter the correlation functions with their numeric codes,
# as CROSSTABS uses them. Not computed by mariposa: Likelihood Ratio,
# Linear-by-Linear Association, Fisher's Exact Sig. (1-sided), Kendall's
# tau-c, the asymptotic standard errors and approximate T of tau-b and
# Gamma (and the significance of tau-b, which CROSSTABS bases on the ASE
# under H0, unlike kendall_tau() and NONPAR CORR), Gamma First-Order
# Partial, the Directional Measures (Lambda, Goodman and Kruskal tau,
# Somers' d) and the Risk Estimate (odds ratio and cohort risks with
# Woolf intervals; fisher_test() reports the conditional maximum-likelihood
# odds ratio with an exact interval instead). Weighted CROSSTABS computes
# tau-b, Spearman and Pearson's R from the rounded cell counts, which the
# weighted correlation functions (CORRELATIONS / NONPAR CORR rules) do not
# reproduce; they are not asserted. The weighted three-way "Total" layers
# sum the layers' rounded cells (see the header of this file) and are not
# asserted either.
#
# Spec of a table: rows / cols, optional split (SPLIT FILE) and by (third
# TABLES variable, the inner layer) variables, weights.
xt32_tables <- list(
  S9d = list(row = "gender", col = "region"),
  S2a = list(row = "education", col = "gender", weights = "w_wide"),
  S2c = list(row = "gender", col = "region", weights = "sampling_weight"),
  S2d = list(row = "gender", col = "region", weights = "w_wide"),
  # crosstab_output.txt (crosstab_validation.sps); weights = sampling_weight
  "1.1" = list(row = "gender", col = "region"),
  "1.2" = list(row = "education", col = "employment"),
  "1.3" = list(row = "life_satisfaction", col = "gender", by = "region"),
  "1.4" = list(row = "life_satisfaction", col = "region", by = "gender"),
  "2.1" = list(row = "gender", col = "region", weights = "sampling_weight"),
  "2.2" = list(row = "education", col = "employment", weights = "sampling_weight"),
  "2.3" = list(row = "life_satisfaction", col = "gender", by = "region",
               weights = "sampling_weight"),
  "2.4" = list(row = "life_satisfaction", col = "region", by = "gender",
               weights = "sampling_weight"),
  "3.1" = list(row = "gender", col = "education", split = "region"),
  "3.2" = list(row = "life_satisfaction", col = "gender", split = "region"),
  "3.3" = list(row = "education", col = "employment", split = "region", by = "gender"),
  "4.1" = list(row = "gender", col = "education", split = "region",
               weights = "sampling_weight"),
  "4.2" = list(row = "life_satisfaction", col = "gender", split = "region",
               weights = "sampling_weight"),
  "4.3" = list(row = "education", col = "employment", split = "region", by = "gender",
               weights = "sampling_weight"),
  "5.1" = list(row = "income", col = "life_satisfaction"),
  "5.3" = list(row = "political_orientation", col = "life_satisfaction"),
  "6.1" = list(row = "political_orientation", col = "region", by = "gender"),
  "6.2" = list(row = "political_orientation", col = "gender", by = "region"),
  "6.3" = list(row = "political_orientation", col = "region", by = "gender",
               weights = "sampling_weight"),
  "6.4" = list(row = "political_orientation", col = "gender", by = "region",
               weights = "sampling_weight")
)

# test, layer ("" = no layer; "East", "East/Male", "East/Total"), table,
# statistic, printed values in SPSS column order
xt32_stats <- list(
  c("S9d", "", "chisq", "Pearson Chi-Square", ".415", "1", ".519"),     # reference_gaps_output.txt:326
  c("S9d", "", "chisq", "Continuity Correction", ".353", "1", ".553"),  # reference_gaps_output.txt:328
  c("S9d", "", "chisq", "Fisher's Exact Test", ".544", ".276"),         # reference_gaps_output.txt:332
  c("S9d", "", "chisq", "N of Valid Cases", "2500"),                    # reference_gaps_output.txt:336
  c("S9d", "", "sym", "Phi", ".013", ".519"),                           # reference_gaps_output.txt:344
  c("S9d", "", "sym", "Cramer's V", ".013", ".519"),                    # reference_gaps_output.txt:345
  c("S9d", "", "sym", "N of Valid Cases", "2500"),                      # reference_gaps_output.txt:346
  c("S2a", "", "chisq", "Pearson Chi-Square", "5.045", "3", ".169"),    # weights_parity_output.txt:245
  c("S2a", "", "chisq", "N of Valid Cases", "4250"),                    # weights_parity_output.txt:248
  c("S2a", "", "sym", "Phi", ".034", ".169"),                           # weights_parity_output.txt:256
  c("S2a", "", "sym", "Cramer's V", ".034", ".169"),                    # weights_parity_output.txt:257
  c("S2a", "", "sym", "Gamma", "-.018", ".023", "-.788", ".431"),       # weights_parity_output.txt:258
  c("S2a", "", "sym", "N of Valid Cases", "4250"),                      # weights_parity_output.txt:260
  c("S2c", "", "chisq", "Pearson Chi-Square", ".548", "1", ".459"),     # weights_parity_output.txt:408
  c("S2c", "", "chisq", "Continuity Correction", ".477", "1", ".490"),  # weights_parity_output.txt:410
  c("S2c", "", "chisq", "Fisher's Exact Test", ".487", ".245"),         # weights_parity_output.txt:414
  c("S2c", "", "chisq", "N of Valid Cases", "2516"),                    # weights_parity_output.txt:418
  c("S2c", "", "sym", "Phi", ".015", ".459"),                           # weights_parity_output.txt:426
  c("S2c", "", "sym", "Cramer's V", ".015", ".459"),                    # weights_parity_output.txt:427
  c("S2c", "", "sym", "N of Valid Cases", "2516"),                      # weights_parity_output.txt:428
  c("S2d", "", "chisq", "Pearson Chi-Square", "1.898", "1", ".168"),    # weights_parity_output.txt:498
  c("S2d", "", "chisq", "Continuity Correction", "1.794", "1", ".180"), # weights_parity_output.txt:500
  c("S2d", "", "chisq", "Fisher's Exact Test", ".177", ".090"),         # weights_parity_output.txt:504
  c("S2d", "", "chisq", "N of Valid Cases", "4251"),                    # weights_parity_output.txt:508
  c("S2d", "", "sym", "Phi", ".021", ".168"),                           # weights_parity_output.txt:516
  c("S2d", "", "sym", "Cramer's V", ".021", ".168"),                    # weights_parity_output.txt:517
  c("S2d", "", "sym", "N of Valid Cases", "4251"),                      # weights_parity_output.txt:518
  c("1.1", "", "chisq", "Pearson Chi-Square", ".415", "1", ".519"),  # crosstab_output.txt:35
  c("1.1", "", "chisq", "Continuity Correction", ".353", "1", ".553"),  # crosstab_output.txt:36
  c("1.1", "", "chisq", "Fisher's Exact Test", ".544", ".276"),  # crosstab_output.txt:38
  c("1.1", "", "chisq", "N of Valid Cases", "2500"),  # crosstab_output.txt:40
  c("1.1", "", "sym", "Phi", ".013", ".519"),  # crosstab_output.txt:63
  c("1.1", "", "sym", "Cramer's V", ".013", ".519"),  # crosstab_output.txt:64
  c("1.1", "", "sym", "Kendall's tau-b", ".013", ".020", ".644", ".520"),  # crosstab_output.txt:65
  c("1.1", "", "sym", "Gamma", ".033", ".051", ".644", ".520"),  # crosstab_output.txt:67
  c("1.1", "", "sym", "Spearman Correlation", ".013", ".020", ".644", ".520"),  # crosstab_output.txt:68
  c("1.1", "", "sym", "Pearson's R", ".013", ".020", ".644", ".520"),  # crosstab_output.txt:69
  c("1.1", "", "sym", "N of Valid Cases", "2500"),  # crosstab_output.txt:70
  c("1.2", "", "chisq", "Pearson Chi-Square", "125.867", "12", ".000"),  # crosstab_output.txt:124
  c("1.2", "", "chisq", "N of Valid Cases", "2500"),  # crosstab_output.txt:127
  c("1.2", "", "sym", "Phi", ".224", ".000"),  # crosstab_output.txt:149
  c("1.2", "", "sym", "Cramer's V", ".130", ".000"),  # crosstab_output.txt:150
  c("1.2", "", "sym", "Kendall's tau-b", "-.041", ".018", "-2.321", ".020"),  # crosstab_output.txt:151
  c("1.2", "", "sym", "Gamma", "-.065", ".028", "-2.321", ".020"),  # crosstab_output.txt:153
  c("1.2", "", "sym", "N of Valid Cases", "2500"),  # crosstab_output.txt:154
  c("1.3", "East", "chisq", "Pearson Chi-Square", ".970", "4", ".914"),  # crosstab_output.txt:205
  c("1.3", "East", "chisq", "N of Valid Cases", "465"),  # crosstab_output.txt:208
  c("1.3", "West", "chisq", "Pearson Chi-Square", "6.300", "4", ".178"),  # crosstab_output.txt:209
  c("1.3", "West", "chisq", "N of Valid Cases", "1956"),  # crosstab_output.txt:212
  c("1.3", "Total", "chisq", "Pearson Chi-Square", "3.677", "4", ".451"),  # crosstab_output.txt:213
  c("1.3", "Total", "chisq", "N of Valid Cases", "2421"),  # crosstab_output.txt:216
  c("1.3", "East", "sym", "Phi", ".046", ".914"),  # crosstab_output.txt:224
  c("1.3", "East", "sym", "Cramer's V", ".046", ".914"),  # crosstab_output.txt:225
  c("1.3", "East", "sym", "Gamma Zero-Order", "-.045", ".068", "-.659", ".510"),  # crosstab_output.txt:226
  c("1.3", "East", "sym", "N of Valid Cases", "465"),  # crosstab_output.txt:227
  c("1.3", "West", "sym", "Phi", ".057", ".178"),  # crosstab_output.txt:228
  c("1.3", "West", "sym", "Cramer's V", ".057", ".178"),  # crosstab_output.txt:229
  c("1.3", "West", "sym", "Gamma Zero-Order", ".049", ".034", "1.447", ".148"),  # crosstab_output.txt:230
  c("1.3", "West", "sym", "N of Valid Cases", "1956"),  # crosstab_output.txt:231
  c("1.3", "Total", "sym", "Phi", ".039", ".451"),  # crosstab_output.txt:232
  c("1.3", "Total", "sym", "Cramer's V", ".039", ".451"),  # crosstab_output.txt:233
  c("1.3", "Total", "sym", "Gamma Zero-Order", ".030", ".030", ".988", ".323"),  # crosstab_output.txt:234
  c("1.3", "Total", "sym", "N of Valid Cases", "2421"),  # crosstab_output.txt:236
  c("1.4", "Male", "chisq", "Pearson Chi-Square", "4.142", "4", ".387"),  # crosstab_output.txt:287
  c("1.4", "Male", "chisq", "N of Valid Cases", "1149"),  # crosstab_output.txt:290
  c("1.4", "Female", "chisq", "Pearson Chi-Square", "3.963", "4", ".411"),  # crosstab_output.txt:291
  c("1.4", "Female", "chisq", "N of Valid Cases", "1272"),  # crosstab_output.txt:294
  c("1.4", "Total", "chisq", "Pearson Chi-Square", "4.525", "4", ".340"),  # crosstab_output.txt:295
  c("1.4", "Total", "chisq", "N of Valid Cases", "2421"),  # crosstab_output.txt:298
  c("1.4", "Male", "sym", "Phi", ".060", ".387"),  # crosstab_output.txt:306
  c("1.4", "Male", "sym", "Cramer's V", ".060", ".387"),  # crosstab_output.txt:307
  c("1.4", "Male", "sym", "Gamma Zero-Order", "-.054", ".056", "-.971", ".332"),  # crosstab_output.txt:308
  c("1.4", "Male", "sym", "N of Valid Cases", "1149"),  # crosstab_output.txt:309
  c("1.4", "Female", "sym", "Phi", ".056", ".411"),  # crosstab_output.txt:310
  c("1.4", "Female", "sym", "Cramer's V", ".056", ".411"),  # crosstab_output.txt:311
  c("1.4", "Female", "sym", "Gamma Zero-Order", ".038", ".054", ".707", ".480"),  # crosstab_output.txt:312
  c("1.4", "Female", "sym", "N of Valid Cases", "1272"),  # crosstab_output.txt:313
  c("1.4", "Total", "sym", "Phi", ".043", ".340"),  # crosstab_output.txt:314
  c("1.4", "Total", "sym", "Cramer's V", ".043", ".340"),  # crosstab_output.txt:315
  c("1.4", "Total", "sym", "Gamma Zero-Order", "-.006", ".039", "-.165", ".869"),  # crosstab_output.txt:316
  c("1.4", "Total", "sym", "N of Valid Cases", "2421"),  # crosstab_output.txt:318
  c("2.1", "", "chisq", "Pearson Chi-Square", ".548", "1", ".459"),  # crosstab_output.txt:365
  c("2.1", "", "chisq", "Continuity Correction", ".477", "1", ".490"),  # crosstab_output.txt:366
  c("2.1", "", "chisq", "Fisher's Exact Test", ".487", ".245"),  # crosstab_output.txt:368
  c("2.1", "", "chisq", "N of Valid Cases", "2516"),  # crosstab_output.txt:370
  c("2.1", "", "sym", "Phi", ".015", ".459"),  # crosstab_output.txt:393
  c("2.1", "", "sym", "Cramer's V", ".015", ".459"),  # crosstab_output.txt:394
  c("2.1", "", "sym", "Kendall's tau-b", ".015", ".020", ".739", ".460"),  # crosstab_output.txt:395
  c("2.1", "", "sym", "Gamma", ".037", ".050", ".739", ".460"),  # crosstab_output.txt:397
  c("2.1", "", "sym", "Spearman Correlation", ".015", ".020", ".740", ".459"),  # crosstab_output.txt:398
  c("2.1", "", "sym", "Pearson's R", ".015", ".020", ".740", ".459"),  # crosstab_output.txt:399
  c("2.1", "", "sym", "N of Valid Cases", "2516"),  # crosstab_output.txt:400
  c("2.2", "", "chisq", "Pearson Chi-Square", "130.696", "12", ".000"),  # crosstab_output.txt:454
  c("2.2", "", "chisq", "N of Valid Cases", "2518"),  # crosstab_output.txt:457
  c("2.2", "", "sym", "Phi", ".228", ".000"),  # crosstab_output.txt:479
  c("2.2", "", "sym", "Cramer's V", ".132", ".000"),  # crosstab_output.txt:480
  c("2.2", "", "sym", "Kendall's tau-b", "-.039", ".018", "-2.212", ".027"),  # crosstab_output.txt:481
  c("2.2", "", "sym", "Gamma", "-.062", ".028", "-2.212", ".027"),  # crosstab_output.txt:483
  c("2.2", "", "sym", "N of Valid Cases", "2518"),  # crosstab_output.txt:484
  c("2.3", "East", "chisq", "Pearson Chi-Square", "1.265", "4", ".867"),  # crosstab_output.txt:535
  c("2.3", "East", "chisq", "N of Valid Cases", "489"),  # crosstab_output.txt:538
  c("2.3", "West", "chisq", "Pearson Chi-Square", "6.187", "4", ".186"),  # crosstab_output.txt:539
  c("2.3", "West", "chisq", "N of Valid Cases", "1950"),  # crosstab_output.txt:542
  c("2.3", "Total", "chisq", "Pearson Chi-Square", "3.527", "4", ".474"),  # crosstab_output.txt:543
  c("2.3", "Total", "chisq", "N of Valid Cases", "2439"),  # crosstab_output.txt:546
  c("2.3", "East", "sym", "Phi", ".051", ".867"),  # crosstab_output.txt:554
  c("2.3", "East", "sym", "Cramer's V", ".051", ".867"),  # crosstab_output.txt:555
  c("2.3", "East", "sym", "Gamma Zero-Order", "-.046", ".067", "-.693", ".488"),  # crosstab_output.txt:556
  c("2.3", "East", "sym", "N of Valid Cases", "489"),  # crosstab_output.txt:557
  c("2.3", "West", "sym", "Phi", ".056", ".186"),  # crosstab_output.txt:558
  c("2.3", "West", "sym", "Cramer's V", ".056", ".186"),  # crosstab_output.txt:559
  c("2.3", "West", "sym", "Gamma Zero-Order", ".053", ".034", "1.587", ".113"),  # crosstab_output.txt:560
  c("2.3", "West", "sym", "N of Valid Cases", "1950"),  # crosstab_output.txt:561
  c("2.3", "Total", "sym", "Phi", ".038", ".474"),  # crosstab_output.txt:562
  c("2.3", "Total", "sym", "Cramer's V", ".038", ".474"),  # crosstab_output.txt:563
  c("2.3", "Total", "sym", "Gamma Zero-Order", ".032", ".030", "1.079", ".280"),  # crosstab_output.txt:564
  c("2.3", "Total", "sym", "N of Valid Cases", "2439"),  # crosstab_output.txt:566
  c("2.4", "Male", "chisq", "Pearson Chi-Square", "5.042", "4", ".283"),  # crosstab_output.txt:617
  c("2.4", "Male", "chisq", "N of Valid Cases", "1152"),  # crosstab_output.txt:620
  c("2.4", "Female", "chisq", "Pearson Chi-Square", "3.387", "4", ".495"),  # crosstab_output.txt:621
  c("2.4", "Female", "chisq", "N of Valid Cases", "1287"),  # crosstab_output.txt:624
  c("2.4", "Total", "chisq", "Pearson Chi-Square", "4.573", "4", ".334"),  # crosstab_output.txt:625
  c("2.4", "Total", "chisq", "N of Valid Cases", "2439"),  # crosstab_output.txt:628
  c("2.4", "Male", "sym", "Phi", ".066", ".283"),  # crosstab_output.txt:636
  c("2.4", "Male", "sym", "Cramer's V", ".066", ".283"),  # crosstab_output.txt:637
  c("2.4", "Male", "sym", "Gamma Zero-Order", "-.064", ".055", "-1.175", ".240"),  # crosstab_output.txt:638
  c("2.4", "Male", "sym", "N of Valid Cases", "1152"),  # crosstab_output.txt:639
  c("2.4", "Female", "sym", "Phi", ".051", ".495"),  # crosstab_output.txt:640
  c("2.4", "Female", "sym", "Cramer's V", ".051", ".495"),  # crosstab_output.txt:641
  c("2.4", "Female", "sym", "Gamma Zero-Order", ".034", ".053", ".638", ".523"),  # crosstab_output.txt:642
  c("2.4", "Female", "sym", "N of Valid Cases", "1287"),  # crosstab_output.txt:643
  c("2.4", "Total", "sym", "Phi", ".043", ".334"),  # crosstab_output.txt:644
  c("2.4", "Total", "sym", "Cramer's V", ".043", ".334"),  # crosstab_output.txt:645
  c("2.4", "Total", "sym", "Gamma Zero-Order", "-.014", ".038", "-.357", ".721"),  # crosstab_output.txt:646
  c("2.4", "Total", "sym", "N of Valid Cases", "2439"),  # crosstab_output.txt:648
  c("3.1", "East", "chisq", "Pearson Chi-Square", ".448", "3", ".930"),  # crosstab_output.txt:698
  c("3.1", "East", "chisq", "N of Valid Cases", "485"),  # crosstab_output.txt:701
  c("3.1", "West", "chisq", "Pearson Chi-Square", "3.471", "3", ".325"),  # crosstab_output.txt:702
  c("3.1", "West", "chisq", "N of Valid Cases", "2015"),  # crosstab_output.txt:705
  c("3.1", "East", "sym", "Phi", ".030", ".930"),  # crosstab_output.txt:712
  c("3.1", "East", "sym", "Cramer's V", ".030", ".930"),  # crosstab_output.txt:713
  c("3.1", "East", "sym", "Gamma", "-.006", ".069", "-.088", ".930"),  # crosstab_output.txt:714
  c("3.1", "East", "sym", "N of Valid Cases", "485"),  # crosstab_output.txt:715
  c("3.1", "West", "sym", "Phi", ".042", ".325"),  # crosstab_output.txt:716
  c("3.1", "West", "sym", "Cramer's V", ".042", ".325"),  # crosstab_output.txt:717
  c("3.1", "West", "sym", "Gamma", "-.009", ".034", "-.273", ".785"),  # crosstab_output.txt:718
  c("3.1", "West", "sym", "N of Valid Cases", "2015"),  # crosstab_output.txt:719
  c("3.2", "East", "chisq", "Pearson Chi-Square", ".970", "4", ".914"),  # crosstab_output.txt:770
  c("3.2", "East", "chisq", "N of Valid Cases", "465"),  # crosstab_output.txt:773
  c("3.2", "West", "chisq", "Pearson Chi-Square", "6.300", "4", ".178"),  # crosstab_output.txt:774
  c("3.2", "West", "chisq", "N of Valid Cases", "1956"),  # crosstab_output.txt:777
  c("3.2", "East", "sym", "Phi", ".046", ".914"),  # crosstab_output.txt:796
  c("3.2", "East", "sym", "Cramer's V", ".046", ".914"),  # crosstab_output.txt:797
  c("3.2", "East", "sym", "Gamma", "-.045", ".068", "-.659", ".510"),  # crosstab_output.txt:798
  c("3.2", "East", "sym", "N of Valid Cases", "465"),  # crosstab_output.txt:799
  c("3.2", "West", "sym", "Phi", ".057", ".178"),  # crosstab_output.txt:800
  c("3.2", "West", "sym", "Cramer's V", ".057", ".178"),  # crosstab_output.txt:801
  c("3.2", "West", "sym", "Gamma", ".049", ".034", "1.447", ".148"),  # crosstab_output.txt:802
  c("3.2", "West", "sym", "N of Valid Cases", "1956"),  # crosstab_output.txt:803
  c("3.3", "East/Male", "chisq", "Pearson Chi-Square", "28.123", "12", ".005"),  # crosstab_output.txt:878
  c("3.3", "East/Male", "chisq", "N of Valid Cases", "238"),  # crosstab_output.txt:881
  c("3.3", "East/Female", "chisq", "Pearson Chi-Square", "12.565", "12", ".401"),  # crosstab_output.txt:882
  c("3.3", "East/Female", "chisq", "N of Valid Cases", "247"),  # crosstab_output.txt:885
  c("3.3", "East/Total", "chisq", "Pearson Chi-Square", "30.883", "12", ".002"),  # crosstab_output.txt:886
  c("3.3", "East/Total", "chisq", "N of Valid Cases", "485"),  # crosstab_output.txt:889
  c("3.3", "West/Male", "chisq", "Pearson Chi-Square", "46.512", "12", ".000"),  # crosstab_output.txt:890
  c("3.3", "West/Male", "chisq", "N of Valid Cases", "956"),  # crosstab_output.txt:893
  c("3.3", "West/Female", "chisq", "Pearson Chi-Square", "74.029", "12", ".000"),  # crosstab_output.txt:894
  c("3.3", "West/Female", "chisq", "N of Valid Cases", "1059"),  # crosstab_output.txt:897
  c("3.3", "West/Total", "chisq", "Pearson Chi-Square", "110.424", "12", ".000"),  # crosstab_output.txt:898
  c("3.3", "West/Total", "chisq", "N of Valid Cases", "2015"),  # crosstab_output.txt:901
  c("3.3", "East/Male", "sym", "Phi", ".344", ".005"),  # crosstab_output.txt:912
  c("3.3", "East/Male", "sym", "Cramer's V", ".198", ".005"),  # crosstab_output.txt:913
  c("3.3", "East/Male", "sym", "N of Valid Cases", "238"),  # crosstab_output.txt:914
  c("3.3", "East/Female", "sym", "Phi", ".226", ".401"),  # crosstab_output.txt:915
  c("3.3", "East/Female", "sym", "Cramer's V", ".130", ".401"),  # crosstab_output.txt:916
  c("3.3", "East/Female", "sym", "N of Valid Cases", "247"),  # crosstab_output.txt:917
  c("3.3", "East/Total", "sym", "Phi", ".252", ".002"),  # crosstab_output.txt:918
  c("3.3", "East/Total", "sym", "Cramer's V", ".146", ".002"),  # crosstab_output.txt:919
  c("3.3", "East/Total", "sym", "N of Valid Cases", "485"),  # crosstab_output.txt:920
  c("3.3", "West/Male", "sym", "Phi", ".221", ".000"),  # crosstab_output.txt:921
  c("3.3", "West/Male", "sym", "Cramer's V", ".127", ".000"),  # crosstab_output.txt:922
  c("3.3", "West/Male", "sym", "N of Valid Cases", "956"),  # crosstab_output.txt:923
  c("3.3", "West/Female", "sym", "Phi", ".264", ".000"),  # crosstab_output.txt:924
  c("3.3", "West/Female", "sym", "Cramer's V", ".153", ".000"),  # crosstab_output.txt:925
  c("3.3", "West/Female", "sym", "N of Valid Cases", "1059"),  # crosstab_output.txt:926
  c("3.3", "West/Total", "sym", "Phi", ".234", ".000"),  # crosstab_output.txt:927
  c("3.3", "West/Total", "sym", "Cramer's V", ".135", ".000"),  # crosstab_output.txt:928
  c("3.3", "West/Total", "sym", "N of Valid Cases", "2015"),  # crosstab_output.txt:929
  c("4.1", "East", "chisq", "Pearson Chi-Square", ".694", "3", ".875"),  # crosstab_output.txt:968
  c("4.1", "East", "chisq", "N of Valid Cases", "509"),  # crosstab_output.txt:971
  c("4.1", "West", "chisq", "Pearson Chi-Square", "4.176", "3", ".243"),  # crosstab_output.txt:972
  c("4.1", "West", "chisq", "N of Valid Cases", "2007"),  # crosstab_output.txt:975
  c("4.1", "East", "sym", "Phi", ".037", ".875"),  # crosstab_output.txt:982
  c("4.1", "East", "sym", "Cramer's V", ".037", ".875"),  # crosstab_output.txt:983
  c("4.1", "East", "sym", "Gamma", "-.026", ".067", "-.392", ".695"),  # crosstab_output.txt:984
  c("4.1", "East", "sym", "N of Valid Cases", "509"),  # crosstab_output.txt:985
  c("4.1", "West", "sym", "Phi", ".046", ".243"),  # crosstab_output.txt:986
  c("4.1", "West", "sym", "Cramer's V", ".046", ".243"),  # crosstab_output.txt:987
  c("4.1", "West", "sym", "Gamma", "-.009", ".034", "-.255", ".799"),  # crosstab_output.txt:988
  c("4.1", "West", "sym", "N of Valid Cases", "2007"),  # crosstab_output.txt:989
  c("4.2", "East", "chisq", "Pearson Chi-Square", "1.265", "4", ".867"),  # crosstab_output.txt:1040
  c("4.2", "East", "chisq", "N of Valid Cases", "489"),  # crosstab_output.txt:1043
  c("4.2", "West", "chisq", "Pearson Chi-Square", "6.187", "4", ".186"),  # crosstab_output.txt:1044
  c("4.2", "West", "chisq", "N of Valid Cases", "1950"),  # crosstab_output.txt:1047
  c("4.2", "East", "sym", "Phi", ".051", ".867"),  # crosstab_output.txt:1066
  c("4.2", "East", "sym", "Cramer's V", ".051", ".867"),  # crosstab_output.txt:1067
  c("4.2", "East", "sym", "Gamma", "-.046", ".067", "-.693", ".488"),  # crosstab_output.txt:1068
  c("4.2", "East", "sym", "N of Valid Cases", "489"),  # crosstab_output.txt:1069
  c("4.2", "West", "sym", "Phi", ".056", ".186"),  # crosstab_output.txt:1070
  c("4.2", "West", "sym", "Cramer's V", ".056", ".186"),  # crosstab_output.txt:1071
  c("4.2", "West", "sym", "Gamma", ".053", ".034", "1.587", ".113"),  # crosstab_output.txt:1072
  c("4.2", "West", "sym", "N of Valid Cases", "1950"),  # crosstab_output.txt:1073
  c("4.3", "East/Male", "chisq", "Pearson Chi-Square", "28.540", "12", ".005"),  # crosstab_output.txt:1148
  c("4.3", "East/Male", "chisq", "N of Valid Cases", "250"),  # crosstab_output.txt:1151
  c("4.3", "East/Female", "chisq", "Pearson Chi-Square", "12.947", "12", ".373"),  # crosstab_output.txt:1152
  c("4.3", "East/Female", "chisq", "N of Valid Cases", "257"),  # crosstab_output.txt:1155
  c("4.3", "East/Total", "chisq", "Pearson Chi-Square", "30.961", "12", ".002"),  # crosstab_output.txt:1156
  c("4.3", "East/Total", "chisq", "N of Valid Cases", "507"),  # crosstab_output.txt:1159
  c("4.3", "West/Male", "chisq", "Pearson Chi-Square", "46.998", "12", ".000"),  # crosstab_output.txt:1160
  c("4.3", "West/Male", "chisq", "N of Valid Cases", "947"),  # crosstab_output.txt:1163
  c("4.3", "West/Female", "chisq", "Pearson Chi-Square", "77.977", "12", ".000"),  # crosstab_output.txt:1164
  c("4.3", "West/Female", "chisq", "N of Valid Cases", "1061"),  # crosstab_output.txt:1167
  c("4.3", "West/Total", "chisq", "Pearson Chi-Square", "113.496", "12", ".000"),  # crosstab_output.txt:1168
  c("4.3", "West/Total", "chisq", "N of Valid Cases", "2008"),  # crosstab_output.txt:1171
  c("4.3", "East/Male", "sym", "Phi", ".338", ".005"),  # crosstab_output.txt:1182
  c("4.3", "East/Male", "sym", "Cramer's V", ".195", ".005"),  # crosstab_output.txt:1183
  c("4.3", "East/Male", "sym", "N of Valid Cases", "250"),  # crosstab_output.txt:1184
  c("4.3", "East/Female", "sym", "Phi", ".224", ".373"),  # crosstab_output.txt:1185
  c("4.3", "East/Female", "sym", "Cramer's V", ".130", ".373"),  # crosstab_output.txt:1186
  c("4.3", "East/Female", "sym", "N of Valid Cases", "257"),  # crosstab_output.txt:1187
  c("4.3", "East/Total", "sym", "Phi", ".247", ".002"),  # crosstab_output.txt:1188
  c("4.3", "East/Total", "sym", "Cramer's V", ".143", ".002"),  # crosstab_output.txt:1189
  c("4.3", "East/Total", "sym", "N of Valid Cases", "507"),  # crosstab_output.txt:1190
  c("4.3", "West/Male", "sym", "Phi", ".223", ".000"),  # crosstab_output.txt:1191
  c("4.3", "West/Male", "sym", "Cramer's V", ".129", ".000"),  # crosstab_output.txt:1192
  c("4.3", "West/Male", "sym", "N of Valid Cases", "947"),  # crosstab_output.txt:1193
  c("4.3", "West/Female", "sym", "Phi", ".271", ".000"),  # crosstab_output.txt:1194
  c("4.3", "West/Female", "sym", "Cramer's V", ".157", ".000"),  # crosstab_output.txt:1195
  c("4.3", "West/Female", "sym", "N of Valid Cases", "1061"),  # crosstab_output.txt:1196
  c("4.3", "West/Total", "sym", "Phi", ".238", ".000"),  # crosstab_output.txt:1197
  c("4.3", "West/Total", "sym", "Cramer's V", ".137", ".000"),  # crosstab_output.txt:1198
  c("4.3", "West/Total", "sym", "N of Valid Cases", "2008"),  # crosstab_output.txt:1199
  c("5.1", "", "chisq", "Pearson Chi-Square", "1240.208", "288", ".000"),  # crosstab_output.txt:1436
  c("5.1", "", "chisq", "N of Valid Cases", "2115"),  # crosstab_output.txt:1439
  c("5.1", "", "sym", "Phi", ".766", ".000"),  # crosstab_output.txt:1445
  c("5.1", "", "sym", "Cramer's V", ".383", ".000"),  # crosstab_output.txt:1446
  c("5.1", "", "sym", "Gamma", ".411", ".016", "24.282", ".000"),  # crosstab_output.txt:1447
  c("5.1", "", "sym", "N of Valid Cases", "2115"),  # crosstab_output.txt:1448
  c("5.3", "", "chisq", "Pearson Chi-Square", "12.720", "16", ".693"),  # crosstab_output.txt:1484
  c("5.3", "", "chisq", "N of Valid Cases", "2228"),  # crosstab_output.txt:1487
  c("5.3", "", "sym", "Phi", ".076", ".693"),  # crosstab_output.txt:1493
  c("5.3", "", "sym", "Cramer's V", ".038", ".693"),  # crosstab_output.txt:1494
  c("5.3", "", "sym", "Gamma", "-.005", ".023", "-.212", ".832"),  # crosstab_output.txt:1495
  c("5.3", "", "sym", "N of Valid Cases", "2228"),  # crosstab_output.txt:1496
  c("6.1", "Male", "sym", "Phi", ".048", ".645"),  # crosstab_output.txt:1549
  c("6.1", "Male", "sym", "Cramer's V", ".048", ".645"),  # crosstab_output.txt:1550
  c("6.1", "Male", "sym", "N of Valid Cases", "1101"),  # crosstab_output.txt:1551
  c("6.1", "Female", "sym", "Phi", ".087", ".060"),  # crosstab_output.txt:1552
  c("6.1", "Female", "sym", "Cramer's V", ".087", ".060"),  # crosstab_output.txt:1553
  c("6.1", "Female", "sym", "N of Valid Cases", "1198"),  # crosstab_output.txt:1554
  c("6.1", "Total", "sym", "Phi", ".029", ".756"),  # crosstab_output.txt:1555
  c("6.1", "Total", "sym", "Cramer's V", ".029", ".756"),  # crosstab_output.txt:1556
  c("6.1", "Total", "sym", "N of Valid Cases", "2299"),  # crosstab_output.txt:1557
  c("6.2", "East", "sym", "Phi", ".146", ".051"),  # crosstab_output.txt:1606
  c("6.2", "East", "sym", "Cramer's V", ".146", ".051"),  # crosstab_output.txt:1607
  c("6.2", "East", "sym", "N of Valid Cases", "443"),  # crosstab_output.txt:1608
  c("6.2", "West", "sym", "Phi", ".013", ".989"),  # crosstab_output.txt:1609
  c("6.2", "West", "sym", "Cramer's V", ".013", ".989"),  # crosstab_output.txt:1610
  c("6.2", "West", "sym", "N of Valid Cases", "1856"),  # crosstab_output.txt:1611
  c("6.2", "Total", "sym", "Phi", ".020", ".924"),  # crosstab_output.txt:1612
  c("6.2", "Total", "sym", "Cramer's V", ".020", ".924"),  # crosstab_output.txt:1613
  c("6.2", "Total", "sym", "N of Valid Cases", "2299"),  # crosstab_output.txt:1614
  c("6.3", "Male", "sym", "Phi", ".052", ".557"),  # crosstab_output.txt:1663
  c("6.3", "Male", "sym", "Cramer's V", ".052", ".557"),  # crosstab_output.txt:1664
  c("6.3", "Male", "sym", "N of Valid Cases", "1100"),  # crosstab_output.txt:1665
  c("6.3", "Female", "sym", "Phi", ".093", ".032"),  # crosstab_output.txt:1666
  c("6.3", "Female", "sym", "Cramer's V", ".093", ".032"),  # crosstab_output.txt:1667
  c("6.3", "Female", "sym", "N of Valid Cases", "1215"),  # crosstab_output.txt:1668
  c("6.3", "Total", "sym", "Phi", ".030", ".725"),  # crosstab_output.txt:1669
  c("6.3", "Total", "sym", "Cramer's V", ".030", ".725"),  # crosstab_output.txt:1670
  c("6.3", "Total", "sym", "N of Valid Cases", "2315"),  # crosstab_output.txt:1671
  c("6.4", "East", "sym", "Phi", ".152", ".030"),  # crosstab_output.txt:1720
  c("6.4", "East", "sym", "Cramer's V", ".152", ".030"),  # crosstab_output.txt:1721
  c("6.4", "East", "sym", "N of Valid Cases", "466"),  # crosstab_output.txt:1722
  c("6.4", "West", "sym", "Phi", ".017", ".969"),  # crosstab_output.txt:1723
  c("6.4", "West", "sym", "Cramer's V", ".017", ".969"),  # crosstab_output.txt:1724
  c("6.4", "West", "sym", "N of Valid Cases", "1849"),  # crosstab_output.txt:1725
  c("6.4", "Total", "sym", "Phi", ".019", ".930"),  # crosstab_output.txt:1726
  c("6.4", "Total", "sym", "Cramer's V", ".019", ".930"),  # crosstab_output.txt:1727
  c("6.4", "Total", "sym", "N of Valid Cases", "2315")   # crosstab_output.txt:1728
)

xt32_data <- function() {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  d
}

# The cases of one layer
xt32_subset <- function(spec, layer) {
  d <- xt32_data()
  if (!nzchar(layer)) return(d)
  lv <- strsplit(layer, "/", fixed = TRUE)[[1]]
  vars <- c(spec$split, spec$by)
  stopifnot(length(lv) == length(vars))
  for (k in seq_along(vars)) {
    if (lv[k] != "Total") d <- d[as.character(d[[vars[k]]]) == lv[k], , drop = FALSE]
  }
  d
}

xt32_is_weighted_total <- function(spec, layer) {
  !is.null(spec$weights) && grepl("Total", layer, fixed = TRUE)
}

xt32_call <- function(fun, d, spec, ...) {
  args <- c(list(d), lapply(c(spec$row, spec$col), as.name), list(...))
  if (!is.null(spec$weights)) args$weights <- as.name(spec$weights)
  suppressWarnings(do.call(fun, args))
}

xt32_numeric <- function(d, spec) {
  for (v in c(spec$row, spec$col)) d[[v]] <- as.numeric(d[[v]])
  d
}

assert_xt32_stat <- function(row) {
  id <- row[1]; layer <- row[2]; stat <- row[4]; v <- row[-(1:4)]
  spec <- xt32_tables[[id]]
  if (xt32_is_weighted_total(spec, layer)) return(invisible(NULL))
  d <- xt32_subset(spec, layer)
  lab <- sprintf("[%s %s] %s", id, if (nzchar(layer)) layer else "-", stat)
  cs <- function(...) xt32_call(chi_square, d, spec, ...)$results
  switch(stat,
    "Pearson Chi-Square" = {
      r <- cs()
      assert_spss_printed(r$pearson_chi_squared, v[1], paste(lab, "value"))
      assert_spss_printed(r$df, v[2], paste(lab, "df"))
      assert_spss_printed(r$pearson_p_value, v[3], paste(lab, "Sig."), what = "p_value")
    },
    "Continuity Correction" = {
      r <- cs(correct = TRUE)
      assert_spss_printed(r$chi_squared, v[1], paste(lab, "value"))
      assert_spss_printed(r$df, v[2], paste(lab, "df"))
      assert_spss_printed(r$p_value, v[3], paste(lab, "Sig."), what = "p_value")
    },
    "Fisher's Exact Test" = {
      r <- xt32_call(fisher_test, d, spec)$results
      assert_spss_printed(r$p_value, v[1], paste(lab, "Exact Sig. (2-sided)"),
                          what = "p_value")
    },
    "N of Valid Cases" = assert_spss_printed(cs()$n, v[1], lab),
    "Phi" = {
      r <- cs()
      assert_spss_printed(r$phi, v[1], paste(lab, "value"))
      assert_spss_printed(r$phi_p_value, v[2], paste(lab, "Sig."), what = "p_value")
    },
    "Cramer's V" = {
      r <- cs()
      assert_spss_printed(r$cramers_v, v[1], paste(lab, "value"))
      assert_spss_printed(r$cramers_v_p_value, v[2], paste(lab, "Sig."), what = "p_value")
    },
    "Gamma" = , "Gamma Zero-Order" = {
      r <- cs()
      assert_spss_printed(r$gamma, v[1], paste(lab, "value"))
      assert_spss_printed(r$gamma_p_value, v[4], paste(lab, "Sig."), what = "p_value")
    },
    "Kendall's tau-b" = {
      if (is.null(spec$weights)) {
        r <- xt32_call(kendall_tau, xt32_numeric(d, spec), spec)$correlations
        assert_spss_printed(r$tau, v[1], paste(lab, "value"))
      }
    },
    "Spearman Correlation" = {
      if (is.null(spec$weights)) {
        r <- xt32_call(spearman_rho, xt32_numeric(d, spec), spec)$correlations
        assert_spss_printed(r$rho, v[1], paste(lab, "value"))
        assert_spss_printed(r$t_stat, v[3], paste(lab, "Approximate T"))
        assert_spss_printed(r$p_value, v[4], paste(lab, "Sig."), what = "p_value")
      }
    },
    "Pearson's R" = {
      if (is.null(spec$weights)) {
        r <- xt32_call(pearson_cor, xt32_numeric(d, spec), spec)$correlations
        assert_spss_printed(r$correlation, v[1], paste(lab, "value"))
        assert_spss_printed(r$p_value, v[4], paste(lab, "Sig."), what = "p_value")
      }
    },
    stop(sprintf("assert_xt32_stat(): unknown statistic %s", stat))
  )
  invisible(NULL)
}

test_that("SPSS 32: CROSSTABS Chi-Square Tests and Symmetric Measures", {
  for (row in xt32_stats) assert_xt32_stat(row)
})

test_that("SPSS 32 S9d: cells with expected counts and adjusted residuals", {
  r <- crosstab(survey_data, gender, region)
  # reference_gaps_output.txt:312-319: count, expected count, adjusted residual
  ref_count <- rbind(c(238, 956), c(247, 1059))
  ref_expected <- rbind(c(231.6, 962.4), c(253.4, 1052.6))
  ref_adj <- rbind(c(0.6, -0.6), c(-0.6, 0.6))
  for (i in 1:2) for (j in 1:2) {
    assert_spss_count(r$table[i, j], ref_count[i, j],
                      label = sprintf("S9d count [%d,%d]", i, j))
    assert_spss(r$expected[i, j], ref_expected[i, j], tier = "display",
                precision = 1, label = sprintf("S9d expected [%d,%d]", i, j))
    assert_spss(r$adj_residuals[i, j], ref_adj[i, j], tier = "display",
                precision = 1, label = sprintf("S9d adjusted residual [%d,%d]", i, j))
  }
  for (k in 1:2) {
    assert_spss_count(r$row_totals[[k]], c(1194, 1306)[k], label = sprintf("S9d row total %d", k))
    assert_spss_count(r$col_totals[[k]], c(485, 2015)[k], label = sprintf("S9d column total %d", k))
    assert_spss(sum(r$expected[k, ]), c(1194, 1306)[k], tier = "display", precision = 1,
                label = sprintf("S9d expected row total %d", k))
    assert_spss(sum(r$expected[, k]), c(485, 2015)[k], tier = "display", precision = 1,
                label = sprintf("S9d expected column total %d", k))
  }
  assert_spss_count(r$total, 2500, label = "S9d total")
})

test_that("SPSS 32 S2a/S2c: weighted cells and percentages (/COUNT ROUND CELL)", {
  d <- xt32_data()
  # weights_parity_output.txt:210 (Case Processing Summary), 216-240
  r <- crosstab(d, education, gender, weights = w_wide, percentages = "all")
  assert_spss_printed(r$n_valid, "4250", "[S2a] valid N")
  assert_spss_printed(r$n_missing, "0", "[S2a] missing N")
  assert_spss_printed(r$n_total, "4250", "[S2a] total N")
  assert_xt_cells(r, list(
    count = c(694, 764, 1458, 482, 563, 1045, 546, 529, 1075, 318, 354, 672,
              2040, 2210, 4250),
    row_pct = c(47.6, 52.4, 46.1, 53.9, 50.8, 49.2, 47.3, 52.7, 48.0, 52.0),
    col_pct = c(34.0, 34.6, 34.3, 23.6, 25.5, 24.6, 26.8, 23.9, 25.3,
                15.6, 16.0, 15.8),
    total_pct = c(16.3, 18.0, 34.3, 11.3, 13.2, 24.6, 12.8, 12.4, 25.3,
                  7.5, 8.3, 15.8, 48.0, 52.0)
  ), "[S2a]")
  # weights_parity_output.txt:390-401 (counts asserted above in S2c/G1)
  r <- crosstab(d, gender, region, weights = sampling_weight, percentages = "all")
  assert_xt_cells(r, list(
    count = c(249, 945, 1194, 260, 1062, 1322, 509, 2007, 2516),
    row_pct = c(20.9, 79.1, 19.7, 80.3, 20.2, 79.8),
    col_pct = c(48.9, 47.1, 47.5, 51.1, 52.9, 52.5),
    total_pct = c(9.9, 37.6, 47.5, 10.3, 42.2, 52.5, 20.2, 79.8)
  ), "[S2c]")
})

test_that("SPSS 32 Tests 1.1/2.1: standardized and adjusted residuals", {
  # Standardized Residual = (O - E) / sqrt(E): chi_square()$residuals;
  # Adjusted Residual: crosstab()$adj_residuals. Rows Male, Female;
  # columns East, West.
  ref <- list(
    "1.1" = list(weights = NULL,
                 sres = rbind(c(.4, -.2), c(-.4, .2)),    # crosstab_output.txt:16, 24
                 ares = rbind(c(.6, -.6), c(-.6, .6))),   # crosstab_output.txt:17, 25
    "2.1" = list(weights = "sampling_weight",
                 sres = rbind(c(.5, -.2), c(-.5, .2)),    # crosstab_output.txt:346, 354
                 ares = rbind(c(.7, -.7), c(-.7, .7)))    # crosstab_output.txt:347, 355
  )
  for (id in names(ref)) {
    spec <- list(row = "gender", col = "region", weights = ref[[id]]$weights)
    d <- xt32_data()
    sres <- xt32_call(chi_square, d, spec)$results$residuals[[1]]
    ares <- xt32_call(crosstab, d, spec)$adj_residuals
    for (i in 1:2) for (j in 1:2) {
      assert_spss(unclass(sres)[i, j], ref[[id]]$sres[i, j], tier = "display", precision = 1,
                  label = sprintf("[%s] standardized residual [%d,%d]", id, i, j))
      assert_spss(unclass(ares)[i, j], ref[[id]]$ares[i, j], tier = "display", precision = 1,
                  label = sprintf("[%s] adjusted residual [%d,%d]", id, i, j))
    }
  }
})

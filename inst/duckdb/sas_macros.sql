-- DuckDB temporary macros implementing SAS 9.4 scalar function semantics
-- for numeric values (IEEE 754 doubles, SQL NULL = ordinary missing) and
-- UTF-8 character values.
--
-- Design invariants:
-- 1. Zero correlated scalar subqueries (no SELECT ... FROM ...): all local
--    bindings use list_transform([expr], lambda v: ...)[1] so DuckDB never
--    introduces DELIM_JOIN deduplication that can conflate +0.0 / -0.0 or
--    distinct NaN payloads across rows.
-- 2. Every numeric-input macro guards against special missing values (IEEE NaN
--    payloads: isnan(x)) and subnormal doubles (0 < |x| < 2.2250738585072014e-308),
--    flagging invalid = TRUE so sql_macro_finalize() routes only those sparse
--    rows to the R function layer.
-- 3. Character macros outside chr_wide_ok_fns (and byte-semantic / case macros)
--    flag non-ASCII inputs (strlen(s) <> length(s)) as invalid = TRUE so R
--    enforces strict-mode gates and byte semantics identically.
-- 4. Functions whose fn_policy has miss = "mv" / all_missing_mv flag missing
--    triggering arguments as invalid = TRUE so DATA-step NOTE counts match R.

-- ============================================================================
-- Internal scalar helpers (pure expressions and list lambdas; zero subqueries)
-- ============================================================================

-- TRUE when x is a subnormal IEEE 754 double (0 < |x| < DBL_MIN)
CREATE OR REPLACE TEMP MACRO _sas_is_subnormal(x) AS (
  x IS NOT NULL
  AND NOT isnan(CAST(x AS DOUBLE))
  AND CAST(x AS DOUBLE) <> 0.0::DOUBLE
  AND abs(CAST(x AS DOUBLE)) < 2.2250738585072014e-308::DOUBLE
);

-- TRUE when x is a SAS special missing (NaN payload) or a subnormal double
CREATE OR REPLACE TEMP MACRO _sas_num_bad(x) AS (
  x IS NOT NULL
  AND (
    isnan(CAST(x AS DOUBLE))
    OR (CAST(x AS DOUBLE) <> 0.0::DOUBLE AND abs(CAST(x AS DOUBLE)) < 2.2250738585072014e-308::DOUBLE)
  )
);

-- TRUE when any element of numeric list xs is NaN or subnormal
CREATE OR REPLACE TEMP MACRO _sas_nums_bad(xs) AS (
  coalesce(list_bool_or(list_transform(xs, lambda x: _sas_num_bad(x))), FALSE)
);

-- TRUE when string x contains any non-ASCII byte
CREATE OR REPLACE TEMP MACRO _sas_is_wide(x) AS (
  strlen(coalesce(x, '')) <> length(coalesce(x, ''))
);

-- TRUE when any element of character list xs contains a non-ASCII byte
CREATE OR REPLACE TEMP MACRO _sas_any_wide(xs) AS (
  coalesce(list_bool_or(list_transform(xs, lambda x: _sas_is_wide(x))), FALSE)
);

-- Escape RE2 character-class metacharacters (\, ], [, -, ^)
CREATE OR REPLACE TEMP MACRO _sas_re2_cc_escape(s) AS (
  replace(
    replace(
      replace(
        replace(
          replace(s, '\', '\\'),
          ']', '\]'
        ),
        '[', '\['
      ),
      '-', '\-'
    ),
    '^', '\^'
  )
);

-- FLOOR with SAS absolute fuzz (1.5e-12); zero result is +0
CREATE OR REPLACE TEMP MACRO _sas_floor_fuzz(x) AS (
  list_transform([CAST(x AS DOUBLE)], lambda v:
    CASE
      WHEN v IS NULL THEN NULL::DOUBLE
      ELSE (
        CASE
          WHEN (v - floor(v)) >= 1.0::DOUBLE - 1.5e-12::DOUBLE
            THEN floor(v) + 1.0::DOUBLE
          ELSE floor(v)
        END + 0.0::DOUBLE
      )
    END
  )[1]
);

-- SAS day (since 1960-01-01) to Gregorian day (years divisible by 4000 skip Feb 29)
CREATE OR REPLACE TEMP MACRO _sas_day_to_greg(d) AS (
  list_transform([CAST(d AS BIGINT)], lambda di:
    di
    + CASE WHEN di >= 745154 THEN 1 ELSE 0 END
    + CASE WHEN di >= 2206123 THEN 1 ELSE 0 END
    + CASE WHEN di >= 3667092 THEN 1 ELSE 0 END
    + CASE WHEN di >= 5128061 THEN 1 ELSE 0 END
    + CASE WHEN di >= 6589030 THEN 1 ELSE 0 END
  )[1]
);

-- Gregorian day (since 1960-01-01) to SAS day
CREATE OR REPLACE TEMP MACRO _sas_greg_to_day(g) AS (
  list_transform([CAST(g AS BIGINT)], lambda gi:
    gi
    - CASE WHEN gi >= 745155 THEN 1 ELSE 0 END
    - CASE WHEN gi >= 2206125 THEN 1 ELSE 0 END
    - CASE WHEN gi >= 3667095 THEN 1 ELSE 0 END
    - CASE WHEN gi >= 5128065 THEN 1 ELSE 0 END
    - CASE WHEN gi >= 6589035 THEN 1 ELSE 0 END
  )[1]
);

-- Gregorian day (since 1960-01-01) to civil (y, m, d)
CREATE OR REPLACE TEMP MACRO _sas_civil_ymd(g) AS (
  list_transform([CAST(g AS BIGINT) - 3653 + 719468], lambda z:
    list_transform([CAST(floor(CAST(z AS DOUBLE) / 146097.0) AS BIGINT)], lambda era:
      list_transform([z - era * 146097], lambda doe:
        list_transform([(doe - (doe // 1460) + (doe // 36524) - (doe // 146096)) // 365], lambda yoe:
          list_transform([doe - (365 * yoe + (yoe // 4) - (yoe // 100))], lambda doy:
            list_transform([(5 * doy + 2) // 153], lambda mp: {
              'y': CAST(yoe + era * 400 + CASE WHEN mp < 10 THEN 0 ELSE 1 END AS DOUBLE),
              'm': CAST(CASE WHEN mp < 10 THEN mp + 3 ELSE mp - 9 END AS DOUBLE),
              'd': CAST(doy - ((153 * mp + 2) // 5) + 1 AS DOUBLE)
            })[1]
          )[1]
        )[1]
      )[1]
    )[1]
  )[1]
);

-- SAS day `fd` (a whole number inside -138061 .. 6589335, as DOUBLE) to the
-- DuckDB DATE of the same civil day: the Gregorian day count of
-- _sas_day_to_greg() added to 1960-01-01 (DuckDB dates are proleptic
-- Gregorian), without the LIST bindings of _sas_civil_ymd()
CREATE OR REPLACE TEMP MACRO _sas_greg_date(fd) AS (
  DATE '1960-01-01' + CAST(
    CAST(fd AS BIGINT)
    + CASE WHEN fd >= 745154.0 THEN 1 ELSE 0 END
    + CASE WHEN fd >= 2206123.0 THEN 1 ELSE 0 END
    + CASE WHEN fd >= 3667092.0 THEN 1 ELSE 0 END
    + CASE WHEN fd >= 5128061.0 THEN 1 ELSE 0 END
    + CASE WHEN fd >= 6589030.0 THEN 1 ELSE 0 END
    AS INTEGER
  )
);

-- The smaller (larger) of two numbers in the order of MIN (MAX): a missing
-- value is skipped, the first value wins a tie; NULL when both are missing
CREATE OR REPLACE TEMP MACRO _sas_min2(a, b) AS (
  CASE
    WHEN b IS NULL THEN CAST(a AS DOUBLE)
    WHEN a IS NULL THEN CAST(b AS DOUBLE)
    WHEN CAST(b AS DOUBLE) < CAST(a AS DOUBLE) THEN CAST(b AS DOUBLE)
    ELSE CAST(a AS DOUBLE)
  END
);
CREATE OR REPLACE TEMP MACRO _sas_max2(a, b) AS (
  CASE
    WHEN b IS NULL THEN CAST(a AS DOUBLE)
    WHEN a IS NULL THEN CAST(b AS DOUBLE)
    WHEN CAST(b AS DOUBLE) > CAST(a AS DOUBLE) THEN CAST(b AS DOUBLE)
    ELSE CAST(a AS DOUBLE)
  END
);

-- Civil (y, m, d) to Gregorian day since 1960-01-01
CREATE OR REPLACE TEMP MACRO _sas_greg_days(y, m, d) AS (
  list_transform([CAST(y AS BIGINT) - CASE WHEN CAST(m AS BIGINT) <= 2 THEN 1 ELSE 0 END], lambda ya:
    list_transform([CAST(floor(CAST(ya AS DOUBLE) / 400.0) AS BIGINT)], lambda era:
      list_transform([ya - era * 400], lambda yoe:
        list_transform([(CAST(m AS BIGINT) + 9) % 12], lambda mp:
          era * 146097
          + (yoe * 365 + (yoe // 4) - (yoe // 100) + ((153 * mp + 2) // 5) + CAST(d AS BIGINT) - 1)
          - 719468 + 3653
        )[1]
      )[1]
    )[1]
  )[1]
);

-- ============================================================================
-- Missingness, counting, aggregation and selection macros
-- ============================================================================

-- sas_fn_missing | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_missing_num(x) AS (
  CASE
    WHEN _sas_num_bad(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN x IS NULL THEN {'value': 1.0::DOUBLE, 'invalid': FALSE}
    ELSE {'value': 0.0::DOUBLE, 'invalid': FALSE}
  END
);

-- sas_fn_missing | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_missing_chr(x) AS (
  CASE
    WHEN _sas_is_wide(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN x IS NULL OR rtrim(x, ' ') = '' THEN {'value': 1.0::DOUBLE, 'invalid': FALSE}
    ELSE {'value': 0.0::DOUBLE, 'invalid': FALSE}
  END
);

-- sas_fn_n | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_n(xs) AS (
  CASE
    WHEN _sas_nums_bad(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': CAST(len(list_filter(xs, lambda x: x IS NOT NULL)) AS DOUBLE), 'invalid': FALSE}
  END
);

-- sas_fn_nmiss | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_nmiss(xs) AS (
  CASE
    WHEN _sas_nums_bad(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': CAST(len(list_filter(xs, lambda x: x IS NULL)) AS DOUBLE), 'invalid': FALSE}
  END
);

-- sas_fn_cmiss | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_cmiss_num(xs) AS (
  CASE
    WHEN _sas_nums_bad(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': CAST(len(list_filter(xs, lambda x: x IS NULL)) AS DOUBLE), 'invalid': FALSE}
  END
);

-- sas_fn_cmiss | VARCHAR[]
CREATE OR REPLACE TEMP MACRO sas_fn_cmiss_chr(xs) AS (
  CASE
    WHEN _sas_any_wide(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': CAST(len(list_filter(xs, lambda x: x IS NULL OR rtrim(x, ' ') = '')) AS DOUBLE), 'invalid': FALSE}
  END
);

-- sas_fn_sum | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_sum(xs) AS (
  CASE
    WHEN _sas_nums_bad(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN len(list_filter(xs, lambda x: x IS NOT NULL)) = 0
      THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
    ELSE list_transform([
      list_reduce(
        list_transform(xs, lambda x: coalesce(CAST(x AS DOUBLE), 0.0::DOUBLE)),
        lambda acc, x: acc + x
      )
    ], lambda s:
      CASE
        WHEN (isinf(s) AND NOT coalesce(list_bool_or(list_transform(xs, lambda x: x IS NOT NULL AND isinf(CAST(x AS DOUBLE)))), FALSE))
          OR _sas_is_subnormal(s)
          THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
        ELSE {'value': s, 'invalid': FALSE}
      END
    )[1]
  END
), (a, b) AS (
  -- two and three arguments without LIST values: the same operations, in the
  -- same order, as the list form
  CASE
    WHEN _sas_num_bad(a) OR _sas_num_bad(b) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN a IS NULL AND b IS NULL THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
    WHEN (
        isinf(coalesce(CAST(a AS DOUBLE), 0.0::DOUBLE) + coalesce(CAST(b AS DOUBLE), 0.0::DOUBLE))
        AND NOT (
          (a IS NOT NULL AND isinf(CAST(a AS DOUBLE)))
          OR (b IS NOT NULL AND isinf(CAST(b AS DOUBLE)))
        )
      )
      OR _sas_is_subnormal(coalesce(CAST(a AS DOUBLE), 0.0::DOUBLE) + coalesce(CAST(b AS DOUBLE), 0.0::DOUBLE))
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': coalesce(CAST(a AS DOUBLE), 0.0::DOUBLE) + coalesce(CAST(b AS DOUBLE), 0.0::DOUBLE),
      'invalid': FALSE
    }
  END
), (a, b, c) AS (
  CASE
    WHEN _sas_num_bad(a) OR _sas_num_bad(b) OR _sas_num_bad(c)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN a IS NULL AND b IS NULL AND c IS NULL THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
    WHEN (
        isinf(
          coalesce(CAST(a AS DOUBLE), 0.0::DOUBLE) + coalesce(CAST(b AS DOUBLE), 0.0::DOUBLE)
          + coalesce(CAST(c AS DOUBLE), 0.0::DOUBLE)
        )
        AND NOT (
          (a IS NOT NULL AND isinf(CAST(a AS DOUBLE)))
          OR (b IS NOT NULL AND isinf(CAST(b AS DOUBLE)))
          OR (c IS NOT NULL AND isinf(CAST(c AS DOUBLE)))
        )
      )
      OR _sas_is_subnormal(
        coalesce(CAST(a AS DOUBLE), 0.0::DOUBLE) + coalesce(CAST(b AS DOUBLE), 0.0::DOUBLE)
        + coalesce(CAST(c AS DOUBLE), 0.0::DOUBLE)
      )
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': coalesce(CAST(a AS DOUBLE), 0.0::DOUBLE) + coalesce(CAST(b AS DOUBLE), 0.0::DOUBLE)
        + coalesce(CAST(c AS DOUBLE), 0.0::DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_min | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_min(xs) AS (
  CASE
    WHEN _sas_nums_bad(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([list_filter(list_transform(xs, lambda x: CAST(x AS DOUBLE)), lambda x: x IS NOT NULL)], lambda nn_list:
      CASE
        WHEN len(nn_list) = 0 THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
        ELSE {
          'value': list_reduce(nn_list, lambda acc, x: CASE WHEN x < acc THEN x ELSE acc END),
          'invalid': FALSE
        }
      END
    )[1]
  END
), (a, b) AS (
  -- two and three arguments without LIST values: the non-missing values
  -- compared in order, as the list form
  CASE
    WHEN _sas_num_bad(a) OR _sas_num_bad(b) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': _sas_min2(a, b), 'invalid': FALSE}
  END
), (a, b, c) AS (
  CASE
    WHEN _sas_num_bad(a) OR _sas_num_bad(b) OR _sas_num_bad(c)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CASE
        WHEN c IS NULL THEN _sas_min2(a, b)
        WHEN a IS NULL AND b IS NULL THEN CAST(c AS DOUBLE)
        WHEN CAST(c AS DOUBLE) < _sas_min2(a, b) THEN CAST(c AS DOUBLE)
        ELSE _sas_min2(a, b)
      END,
      'invalid': FALSE
    }
  END
);

-- sas_fn_max | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_max(xs) AS (
  CASE
    WHEN _sas_nums_bad(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([list_filter(list_transform(xs, lambda x: CAST(x AS DOUBLE)), lambda x: x IS NOT NULL)], lambda nn_list:
      CASE
        WHEN len(nn_list) = 0 THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
        ELSE {
          'value': list_reduce(nn_list, lambda acc, x: CASE WHEN x > acc THEN x ELSE acc END),
          'invalid': FALSE
        }
      END
    )[1]
  END
), (a, b) AS (
  -- two and three arguments without LIST values, as sas_fn_min()
  CASE
    WHEN _sas_num_bad(a) OR _sas_num_bad(b) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': _sas_max2(a, b), 'invalid': FALSE}
  END
), (a, b, c) AS (
  CASE
    WHEN _sas_num_bad(a) OR _sas_num_bad(b) OR _sas_num_bad(c)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CASE
        WHEN c IS NULL THEN _sas_max2(a, b)
        WHEN a IS NULL AND b IS NULL THEN CAST(c AS DOUBLE)
        WHEN CAST(c AS DOUBLE) > _sas_max2(a, b) THEN CAST(c AS DOUBLE)
        ELSE _sas_max2(a, b)
      END,
      'invalid': FALSE
    }
  END
);

-- sas_fn_range | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_range(xs) AS (
  CASE
    WHEN _sas_nums_bad(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([list_filter(list_transform(xs, lambda x: CAST(x AS DOUBLE)), lambda x: x IS NOT NULL)], lambda nn_list:
      CASE
        WHEN len(nn_list) = 0 THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
        ELSE list_transform([
          list_reduce(nn_list, lambda acc, x: CASE WHEN x > acc THEN x ELSE acc END)
        ], lambda mx:
          list_transform([
            list_reduce(nn_list, lambda acc, x: CASE WHEN x < acc THEN x ELSE acc END)
          ], lambda mn:
            list_transform([mx - mn], lambda diff:
              CASE
                WHEN (isinf(diff) AND NOT (isinf(mx) OR isinf(mn))) OR _sas_is_subnormal(diff)
                  THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
                ELSE {'value': diff, 'invalid': FALSE}
              END
            )[1]
          )[1]
        )[1]
      END
    )[1]
  END
);

-- sas_fn_mean | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_mean(xs) AS (
  CASE
    WHEN _sas_nums_bad(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([list_filter(list_transform(xs, lambda x: CAST(x AS DOUBLE)), lambda x: x IS NOT NULL)], lambda nn_list:
      CASE
        WHEN len(nn_list) = 0 THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
        ELSE list_transform([list_reduce(nn_list, lambda acc, x: acc + x)], lambda s:
          CASE
            WHEN isinf(s) AND NOT coalesce(list_bool_or(list_transform(nn_list, lambda x: isinf(x))), FALSE)
              THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
            WHEN coalesce(list_bool_and(list_transform(nn_list, lambda x: x = 0.0::DOUBLE)), FALSE)
              THEN {'value': nn_list[1], 'invalid': FALSE}
            ELSE list_transform([s / CAST(len(nn_list) AS DOUBLE)], lambda m:
              CASE
                WHEN _sas_is_subnormal(m) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
                ELSE {'value': m, 'invalid': FALSE}
              END
            )[1]
          END
        )[1]
      END
    )[1]
  END
);

-- sas_fn_coalesce | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_coalesce(xs) AS (
  CASE
    WHEN _sas_nums_bad(xs) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': list_filter(list_transform(xs, lambda x: CAST(x AS DOUBLE)), lambda x: x IS NOT NULL)[1],
      'invalid': FALSE
    }
  END
);

-- sas_fn_coalescec | VARCHAR[]
CREATE OR REPLACE TEMP MACRO sas_fn_coalescec(xs) AS (
  CASE
    WHEN _sas_any_wide(xs) THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    ELSE {
      'value': coalesce(
        list_filter(xs, lambda x: x IS NOT NULL AND rtrim(x, ' ') <> '')[1],
        ''
      ),
      'invalid': FALSE
    }
  END
);

-- ============================================================================
-- Numeric math, rounding and arithmetic macros
-- ============================================================================

-- sas_fn_abs | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_abs(x) AS (
  CASE
    WHEN _sas_num_bad(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': abs(CAST(x AS DOUBLE)), 'invalid': FALSE}
  END
);

-- sas_fn_int | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_int(x) AS (
  CASE
    WHEN _sas_num_bad(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN x IS NULL THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
    WHEN CAST(x AS DOUBLE) > 0.0::DOUBLE THEN {'value': _sas_floor_fuzz(x), 'invalid': FALSE}
    ELSE {'value': -_sas_floor_fuzz(-CAST(x AS DOUBLE)), 'invalid': FALSE}
  END
);

-- sas_fn_floor | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_floor(x) AS (
  CASE
    WHEN _sas_num_bad(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': _sas_floor_fuzz(x), 'invalid': FALSE}
  END
);

-- sas_fn_ceil | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_ceil(x) AS (
  CASE
    WHEN _sas_num_bad(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN x IS NULL THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
    ELSE {'value': -_sas_floor_fuzz(-CAST(x AS DOUBLE)), 'invalid': FALSE}
  END
);

-- sas_fn_floorz | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_floorz(x) AS (
  CASE
    WHEN _sas_num_bad(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': floor(CAST(x AS DOUBLE)), 'invalid': FALSE}
  END
);

-- sas_fn_ceilz | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_ceilz(x) AS (
  CASE
    WHEN _sas_num_bad(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': ceil(CAST(x AS DOUBLE)), 'invalid': FALSE}
  END
);

-- sas_fn_intz | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_intz(x) AS (
  CASE
    WHEN _sas_num_bad(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': trunc(CAST(x AS DOUBLE)), 'invalid': FALSE}
  END
);

-- sas_fn_sign | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_sign(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN CAST(x AS DOUBLE) > 0.0::DOUBLE THEN {'value': 1.0::DOUBLE, 'invalid': FALSE}
    WHEN CAST(x AS DOUBLE) < 0.0::DOUBLE THEN {'value': -1.0::DOUBLE, 'invalid': FALSE}
    ELSE {'value': 0.0::DOUBLE, 'invalid': FALSE}
  END
);

-- sas_fn_mod | DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_mod(a, b) AS (
  CASE
    WHEN a IS NULL OR b IS NULL OR _sas_num_bad(a) OR _sas_num_bad(b)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([CAST(a AS DOUBLE)], lambda aa:
      list_transform([CAST(b AS DOUBLE)], lambda bb:
        list_transform([
          bb <> 0.0::DOUBLE
          AND (aa = 0.0::DOUBLE OR (abs(aa) >= 1e-140::DOUBLE AND abs(aa) <= 1e140::DOUBLE))
          AND (abs(bb) >= 1e-140::DOUBLE AND abs(bb) <= 1e140::DOUBLE)
        ], lambda in_rng:
          CASE
            WHEN NOT in_rng THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
            ELSE list_transform([aa / bb], lambda qq:
              list_transform([aa - bb * trunc(qq)], lambda raw_r:
                list_transform([
                  abs(raw_r) < 1e-12::DOUBLE * greatest(abs(aa), abs(bb), 1.0::DOUBLE)
                  OR abs(abs(raw_r) - abs(bb)) < 1e-12::DOUBLE * greatest(abs(aa), abs(bb), 1.0::DOUBLE)
                ], lambda near_zero:
                  list_transform([
                    abs(aa) < 4398046511104.0::DOUBLE
                    AND abs(bb) < 4398046511104.0::DOUBLE
                    AND (aa * 1024.0::DOUBLE) = trunc(aa * 1024.0::DOUBLE)
                    AND (bb * 1024.0::DOUBLE) = trunc(bb * 1024.0::DOUBLE)
                  ], lambda dy_ok:
                    CASE
                      WHEN NOT (dy_ok OR near_zero) OR (qq = trunc(qq) AND NOT dy_ok)
                        THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
                      ELSE list_transform([CASE WHEN near_zero THEN 0.0::DOUBLE ELSE raw_r END], lambda r1:
                        list_transform([
                          CASE
                            WHEN abs(r1 - round(r1)) < 1e-12::DOUBLE * greatest(1.0::DOUBLE, abs(r1))
                              THEN round(r1)
                            ELSE r1
                          END
                        ], lambda r2:
                          CASE
                            WHEN _sas_is_subnormal(r2) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
                            WHEN r2 = 0.0::DOUBLE THEN {
                              'value': CASE
                                WHEN aa < 0.0::DOUBLE AND aa = trunc(aa) AND bb = trunc(bb) THEN -0.0::DOUBLE
                                ELSE 0.0::DOUBLE
                              END,
                              'invalid': FALSE
                            }
                            ELSE {'value': r2, 'invalid': FALSE}
                          END
                        )[1]
                      )[1]
                    END
                  )[1]
                )[1]
              )[1]
            )[1]
          END
        )[1]
      )[1]
    )[1]
  END
);

-- sas_fn_divide | DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_divide(a, b) AS (
  CASE
    WHEN _sas_num_bad(a) OR _sas_num_bad(b)
      THEN {'value': NULL::DOUBLE, 'miss_code': NULL::TINYINT, 'invalid': TRUE}
    WHEN a IS NULL OR b IS NULL
      THEN {'value': NULL::DOUBLE, 'miss_code': 1::TINYINT, 'invalid': FALSE}
    ELSE list_transform([CAST(a AS DOUBLE)], lambda aa:
      list_transform([CAST(b AS DOUBLE)], lambda bb:
        CASE
          WHEN bb = 0.0::DOUBLE AND aa = 0.0::DOUBLE
            THEN {'value': NULL::DOUBLE, 'miss_code': 1::TINYINT, 'invalid': FALSE}
          WHEN bb = 0.0::DOUBLE AND aa > 0.0::DOUBLE
            THEN {'value': NULL::DOUBLE, 'miss_code': 10::TINYINT, 'invalid': FALSE}
          WHEN bb = 0.0::DOUBLE AND aa < 0.0::DOUBLE
            THEN {'value': NULL::DOUBLE, 'miss_code': 14::TINYINT, 'invalid': FALSE}
          ELSE list_transform([aa / bb], lambda q:
            CASE
              WHEN _sas_is_subnormal(q)
                THEN {'value': NULL::DOUBLE, 'miss_code': NULL::TINYINT, 'invalid': TRUE}
              WHEN isinf(q) AND q > 0.0::DOUBLE
                THEN {'value': NULL::DOUBLE, 'miss_code': 10::TINYINT, 'invalid': FALSE}
              WHEN isinf(q) AND q < 0.0::DOUBLE
                THEN {'value': NULL::DOUBLE, 'miss_code': 14::TINYINT, 'invalid': FALSE}
              ELSE {'value': q, 'miss_code': NULL::TINYINT, 'invalid': FALSE}
            END
          )[1]
        END
      )[1]
    )[1]
  END
);

-- sas_fn_gcd | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_gcd(xs) AS (
  CASE
    WHEN len(xs) = 0 OR _sas_nums_bad(xs)
      OR coalesce(list_bool_or(list_transform(
        xs,
        lambda x: x IS NULL OR CAST(x AS DOUBLE) <> trunc(CAST(x AS DOUBLE)) OR abs(CAST(x AS DOUBLE)) >= 2147483648.0::DOUBLE
      )), FALSE)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(
        list_reduce(
          list_transform(
            xs,
            lambda x: CAST(CASE WHEN x IS NOT NULL AND NOT isnan(CAST(x AS DOUBLE)) AND abs(CAST(x AS DOUBLE)) < 2147483648.0 THEN abs(trunc(CAST(x AS DOUBLE))) ELSE 1.0 END AS BIGINT)
          ),
          lambda a, b: gcd(a, b)
        )
      AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_lcm | DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_lcm(xs) AS (
  CASE
    WHEN len(xs) = 0 OR _sas_nums_bad(xs)
      OR coalesce(list_bool_or(list_transform(
        xs,
        lambda x: x IS NULL OR CAST(x AS DOUBLE) = 0.0::DOUBLE OR CAST(x AS DOUBLE) <> trunc(CAST(x AS DOUBLE)) OR abs(CAST(x AS DOUBLE)) >= 1e15::DOUBLE
      )), FALSE)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([
      list_reduce(
        list_transform(
          xs,
          lambda x: CAST(CASE WHEN x IS NOT NULL AND NOT isnan(CAST(x AS DOUBLE)) AND abs(CAST(x AS DOUBLE)) < 1e15 THEN abs(trunc(CAST(x AS DOUBLE))) ELSE 1.0 END AS HUGEINT)
        ),
        lambda a, b: CASE WHEN a IS NULL OR b IS NULL OR a > 9007199254740992::HUGEINT OR b > 9007199254740992::HUGEINT THEN NULL::HUGEINT ELSE (a // gcd(a, b)) * b END
      )
    ], lambda res:
      CASE
        WHEN res IS NULL OR res > 9007199254740992::HUGEINT THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
        ELSE {'value': CAST(res AS DOUBLE), 'invalid': FALSE}
      END
    )[1]
  END
);

-- ============================================================================
-- Bitwise operations (unsigned 32-bit; negative fractions rejected pre-trunc)
-- ============================================================================

-- sas_fn_band | DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_band(a, b) AS (
  CASE
    WHEN a IS NULL OR b IS NULL OR _sas_num_bad(a) OR _sas_num_bad(b)
      OR CAST(a AS DOUBLE) < 0.0::DOUBLE OR CAST(a AS DOUBLE) >= 4294967296.0::DOUBLE
      OR CAST(b AS DOUBLE) < 0.0::DOUBLE OR CAST(b AS DOUBLE) >= 4294967296.0::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(
        CAST(CASE WHEN CAST(a AS DOUBLE) >= 0.0 AND CAST(a AS DOUBLE) < 4294967296.0 THEN trunc(CAST(a AS DOUBLE)) ELSE 0.0 END AS UBIGINT)
        & CAST(CASE WHEN CAST(b AS DOUBLE) >= 0.0 AND CAST(b AS DOUBLE) < 4294967296.0 THEN trunc(CAST(b AS DOUBLE)) ELSE 0.0 END AS UBIGINT)
      AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_bor | DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_bor(a, b) AS (
  CASE
    WHEN a IS NULL OR b IS NULL OR _sas_num_bad(a) OR _sas_num_bad(b)
      OR CAST(a AS DOUBLE) < 0.0::DOUBLE OR CAST(a AS DOUBLE) >= 4294967296.0::DOUBLE
      OR CAST(b AS DOUBLE) < 0.0::DOUBLE OR CAST(b AS DOUBLE) >= 4294967296.0::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(
        CAST(CASE WHEN CAST(a AS DOUBLE) >= 0.0 AND CAST(a AS DOUBLE) < 4294967296.0 THEN trunc(CAST(a AS DOUBLE)) ELSE 0.0 END AS UBIGINT)
        | CAST(CASE WHEN CAST(b AS DOUBLE) >= 0.0 AND CAST(b AS DOUBLE) < 4294967296.0 THEN trunc(CAST(b AS DOUBLE)) ELSE 0.0 END AS UBIGINT)
      AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_bxor | DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_bxor(a, b) AS (
  CASE
    WHEN a IS NULL OR b IS NULL OR _sas_num_bad(a) OR _sas_num_bad(b)
      OR CAST(a AS DOUBLE) < 0.0::DOUBLE OR CAST(a AS DOUBLE) >= 4294967296.0::DOUBLE
      OR CAST(b AS DOUBLE) < 0.0::DOUBLE OR CAST(b AS DOUBLE) >= 4294967296.0::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(
        xor(
          CAST(CASE WHEN CAST(a AS DOUBLE) >= 0.0 AND CAST(a AS DOUBLE) < 4294967296.0 THEN trunc(CAST(a AS DOUBLE)) ELSE 0.0 END AS UBIGINT),
          CAST(CASE WHEN CAST(b AS DOUBLE) >= 0.0 AND CAST(b AS DOUBLE) < 4294967296.0 THEN trunc(CAST(b AS DOUBLE)) ELSE 0.0 END AS UBIGINT)
        )
      AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_bnot | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_bnot(a) AS (
  CASE
    WHEN a IS NULL OR _sas_num_bad(a)
      OR CAST(a AS DOUBLE) < 0.0::DOUBLE OR CAST(a AS DOUBLE) >= 4294967296.0::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(
        4294967295::UBIGINT - CAST(CASE WHEN CAST(a AS DOUBLE) >= 0.0 AND CAST(a AS DOUBLE) < 4294967296.0 THEN trunc(CAST(a AS DOUBLE)) ELSE 0.0 END AS UBIGINT)
      AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_blshift | DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_blshift(a, n) AS (
  CASE
    WHEN a IS NULL OR n IS NULL OR _sas_num_bad(a) OR _sas_num_bad(n)
      OR CAST(a AS DOUBLE) < 0.0::DOUBLE OR CAST(a AS DOUBLE) >= 4294967296.0::DOUBLE
      OR CAST(n AS DOUBLE) < 0.0::DOUBLE OR CAST(n AS DOUBLE) > 31.0::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(
        (CAST(CASE WHEN CAST(a AS DOUBLE) >= 0.0 AND CAST(a AS DOUBLE) < 4294967296.0 THEN trunc(CAST(a AS DOUBLE)) ELSE 0.0 END AS UBIGINT)
          << CAST(CASE WHEN CAST(n AS DOUBLE) >= 0.0 AND CAST(n AS DOUBLE) <= 31.0 THEN trunc(CAST(n AS DOUBLE)) ELSE 0.0 END AS UBIGINT))
        & 4294967295::UBIGINT
      AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_brshift | DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_brshift(a, n) AS (
  CASE
    WHEN a IS NULL OR n IS NULL OR _sas_num_bad(a) OR _sas_num_bad(n)
      OR CAST(a AS DOUBLE) < 0.0::DOUBLE OR CAST(a AS DOUBLE) >= 4294967296.0::DOUBLE
      OR CAST(n AS DOUBLE) < 0.0::DOUBLE OR CAST(n AS DOUBLE) > 31.0::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(
        CAST(CASE WHEN CAST(a AS DOUBLE) >= 0.0 AND CAST(a AS DOUBLE) < 4294967296.0 THEN trunc(CAST(a AS DOUBLE)) ELSE 0.0 END AS UBIGINT)
          >> CAST(CASE WHEN CAST(n AS DOUBLE) >= 0.0 AND CAST(n AS DOUBLE) <= 31.0 THEN trunc(CAST(n AS DOUBLE)) ELSE 0.0 END AS UBIGINT)
      AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- ============================================================================
-- Conditional, lookup and order-statistic macros
-- ============================================================================

-- sas_fn_ifc | DOUBLE, VARCHAR, VARCHAR[, VARCHAR]
CREATE OR REPLACE TEMP MACRO sas_fn_ifc(cond, a, b) AS (
  CASE
    WHEN _sas_num_bad(cond) OR _sas_is_wide(a) OR _sas_is_wide(b)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN cond IS NOT NULL AND CAST(cond AS DOUBLE) <> 0.0::DOUBLE
      THEN {'value': coalesce(a, ''), 'invalid': FALSE}
    ELSE {'value': coalesce(b, ''), 'invalid': FALSE}
  END
), (cond, a, b, m) AS (
  CASE
    WHEN _sas_num_bad(cond) OR _sas_is_wide(a) OR _sas_is_wide(b) OR _sas_is_wide(m)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN cond IS NULL THEN {'value': coalesce(m, ''), 'invalid': FALSE}
    WHEN CAST(cond AS DOUBLE) <> 0.0::DOUBLE THEN {'value': coalesce(a, ''), 'invalid': FALSE}
    ELSE {'value': coalesce(b, ''), 'invalid': FALSE}
  END
);

-- sas_fn_ifn | DOUBLE, DOUBLE, DOUBLE[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_ifn(cond, a, b) AS (
  CASE
    WHEN _sas_num_bad(cond) OR _sas_num_bad(a) OR _sas_num_bad(b)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN cond IS NOT NULL AND CAST(cond AS DOUBLE) <> 0.0::DOUBLE
      THEN {'value': CAST(a AS DOUBLE), 'invalid': FALSE}
    ELSE {'value': CAST(b AS DOUBLE), 'invalid': FALSE}
  END
), (cond, a, b, m) AS (
  CASE
    WHEN _sas_num_bad(cond) OR _sas_num_bad(a) OR _sas_num_bad(b) OR _sas_num_bad(m)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN cond IS NULL THEN {'value': CAST(m AS DOUBLE), 'invalid': FALSE}
    WHEN CAST(cond AS DOUBLE) <> 0.0::DOUBLE THEN {'value': CAST(a AS DOUBLE), 'invalid': FALSE}
    ELSE {'value': CAST(b AS DOUBLE), 'invalid': FALSE}
  END
);

-- sas_fn_whichn | DOUBLE, DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_whichn(x, xs) AS (
  CASE
    WHEN _sas_num_bad(x) OR _sas_nums_bad(xs)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN x IS NULL THEN {'value': NULL::DOUBLE, 'invalid': FALSE}
    ELSE {
      'value': coalesce(
        CAST(list_position(list_transform(xs, lambda v: CAST(v AS DOUBLE)), CAST(x AS DOUBLE)) AS DOUBLE),
        0.0::DOUBLE
      ),
      'invalid': FALSE
    }
  END
);

-- sas_fn_whichc | VARCHAR, VARCHAR[]
CREATE OR REPLACE TEMP MACRO sas_fn_whichc(x, xs) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_any_wide(xs)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': coalesce(
        CAST(list_position(
          list_transform(xs, lambda v: rtrim(coalesce(v, ''), ' ')),
          rtrim(coalesce(x, ''), ' ')
        ) AS DOUBLE),
        0.0::DOUBLE
      ),
      'invalid': FALSE
    }
  END
);

-- sas_fn_choosen | DOUBLE, DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_choosen(k, xs) AS (
  CASE
    WHEN k IS NULL OR _sas_num_bad(k) OR _sas_nums_bad(xs)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN floor(CAST(k AS DOUBLE)) = 0.0::DOUBLE
      OR abs(floor(CAST(k AS DOUBLE))) > CAST(len(xs) AS DOUBLE)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(xs[
        CASE
          WHEN floor(CAST(k AS DOUBLE)) < 0.0::DOUBLE
            THEN len(xs) + CAST(CASE WHEN abs(floor(CAST(k AS DOUBLE))) <= CAST(len(xs) AS DOUBLE) THEN floor(CAST(k AS DOUBLE)) ELSE 0.0 END AS BIGINT) + 1
          ELSE CAST(CASE WHEN abs(floor(CAST(k AS DOUBLE))) <= CAST(len(xs) AS DOUBLE) THEN floor(CAST(k AS DOUBLE)) ELSE 1.0 END AS BIGINT)
        END
      ] AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_choosec | DOUBLE, VARCHAR[]
CREATE OR REPLACE TEMP MACRO sas_fn_choosec(k, xs) AS (
  CASE
    WHEN k IS NULL OR _sas_num_bad(k) OR _sas_any_wide(xs)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN floor(CAST(k AS DOUBLE)) = 0.0::DOUBLE
      OR abs(floor(CAST(k AS DOUBLE))) > CAST(len(xs) AS DOUBLE)
      THEN {'value': '', 'invalid': TRUE}
    ELSE {
      'value': coalesce(xs[
        CASE
          WHEN floor(CAST(k AS DOUBLE)) < 0.0::DOUBLE
            THEN len(xs) + CAST(CASE WHEN abs(floor(CAST(k AS DOUBLE))) <= CAST(len(xs) AS DOUBLE) THEN floor(CAST(k AS DOUBLE)) ELSE 0.0 END AS BIGINT) + 1
          ELSE CAST(CASE WHEN abs(floor(CAST(k AS DOUBLE))) <= CAST(len(xs) AS DOUBLE) THEN floor(CAST(k AS DOUBLE)) ELSE 1.0 END AS BIGINT)
        END
      ], ''),
      'invalid': FALSE
    }
  END
);

-- sas_fn_largest | DOUBLE, DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_largest(k, xs) AS (
  CASE
    WHEN k IS NULL OR _sas_num_bad(k) OR _sas_nums_bad(xs)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([list_filter(list_transform(xs, lambda x: CAST(x AS DOUBLE)), lambda x: x IS NOT NULL)], lambda nn_list:
      CASE
        WHEN len(nn_list) = 0
          OR CAST(k AS DOUBLE) <> trunc(CAST(k AS DOUBLE))
          OR CAST(k AS DOUBLE) < 1.0::DOUBLE
          OR CAST(k AS DOUBLE) > CAST(len(nn_list) AS DOUBLE)
          THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
        ELSE list_transform([
          list_reverse_sort(nn_list)[
            CAST(CASE WHEN CAST(k AS DOUBLE) >= 1.0 AND CAST(k AS DOUBLE) <= CAST(len(nn_list) AS DOUBLE) THEN CAST(k AS DOUBLE) ELSE 1.0 END AS BIGINT)
          ]
        ], lambda picked:
          CASE
            WHEN picked = 0.0::DOUBLE
              AND coalesce(list_bool_or(list_transform(nn_list, lambda x: x = 0.0::DOUBLE AND 1.0::DOUBLE / x > 0.0::DOUBLE)), FALSE)
              AND coalesce(list_bool_or(list_transform(nn_list, lambda x: x = 0.0::DOUBLE AND 1.0::DOUBLE / x < 0.0::DOUBLE)), FALSE)
              THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
            ELSE {'value': picked, 'invalid': FALSE}
          END
        )[1]
      END
    )[1]
  END
);

-- sas_fn_smallest | DOUBLE, DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_smallest(k, xs) AS (
  CASE
    WHEN k IS NULL OR _sas_num_bad(k) OR _sas_nums_bad(xs)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([list_filter(list_transform(xs, lambda x: CAST(x AS DOUBLE)), lambda x: x IS NOT NULL)], lambda nn_list:
      CASE
        WHEN len(nn_list) = 0
          OR CAST(k AS DOUBLE) <> trunc(CAST(k AS DOUBLE))
          OR CAST(k AS DOUBLE) < 1.0::DOUBLE
          OR CAST(k AS DOUBLE) > CAST(len(nn_list) AS DOUBLE)
          THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
        ELSE list_transform([
          list_sort(nn_list)[
            CAST(CASE WHEN CAST(k AS DOUBLE) >= 1.0 AND CAST(k AS DOUBLE) <= CAST(len(nn_list) AS DOUBLE) THEN CAST(k AS DOUBLE) ELSE 1.0 END AS BIGINT)
          ]
        ], lambda picked:
          CASE
            WHEN picked = 0.0::DOUBLE
              AND coalesce(list_bool_or(list_transform(nn_list, lambda x: x = 0.0::DOUBLE AND 1.0::DOUBLE / x > 0.0::DOUBLE)), FALSE)
              AND coalesce(list_bool_or(list_transform(nn_list, lambda x: x = 0.0::DOUBLE AND 1.0::DOUBLE / x < 0.0::DOUBLE)), FALSE)
              THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
            ELSE {'value': picked, 'invalid': FALSE}
          END
        )[1]
      END
    )[1]
  END
);

-- sas_fn_ordinal | DOUBLE, DOUBLE[]
CREATE OR REPLACE TEMP MACRO sas_fn_ordinal(k, xs) AS (
  CASE
    WHEN k IS NULL OR _sas_num_bad(k) OR _sas_nums_bad(xs)
      OR CAST(k AS DOUBLE) <> trunc(CAST(k AS DOUBLE))
      OR CAST(k AS DOUBLE) < 1.0::DOUBLE
      OR CAST(k AS DOUBLE) > CAST(len(xs) AS DOUBLE)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([
      list_sort(list_transform(xs, lambda x: CAST(x AS DOUBLE)), 'ASC', 'NULLS FIRST')[
        CAST(CASE WHEN CAST(k AS DOUBLE) >= 1.0 AND CAST(k AS DOUBLE) <= CAST(len(xs) AS DOUBLE) THEN trunc(CAST(k AS DOUBLE)) ELSE 1.0 END AS BIGINT)
      ]
    ], lambda picked:
      CASE
        WHEN picked = 0.0::DOUBLE
          AND coalesce(list_bool_or(list_transform(xs, lambda x: x IS NOT NULL AND CAST(x AS DOUBLE) = 0.0::DOUBLE AND 1.0::DOUBLE / CAST(x AS DOUBLE) > 0.0::DOUBLE)), FALSE)
          AND coalesce(list_bool_or(list_transform(xs, lambda x: x IS NOT NULL AND CAST(x AS DOUBLE) = 0.0::DOUBLE AND 1.0::DOUBLE / CAST(x AS DOUBLE) < 0.0::DOUBLE)), FALSE)
          THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
        ELSE {'value': picked, 'invalid': FALSE}
      END
    )[1]
  END
);

-- ============================================================================
-- Date, time and datetime macros (all flag missing args for DATA-step mv NOTE)
-- ============================================================================

-- sas_fn_year | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_year(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x)
      OR floor(CAST(x AS DOUBLE)) < -138061.0 OR floor(CAST(x AS DOUBLE)) > 6589335.0
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(year(_sas_greg_date(
        CASE
          WHEN floor(CAST(x AS DOUBLE)) >= -138061.0 AND floor(CAST(x AS DOUBLE)) <= 6589335.0
            THEN floor(CAST(x AS DOUBLE))
          ELSE 0.0
        END
      )) AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_month | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_month(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x)
      OR floor(CAST(x AS DOUBLE)) < -138061.0 OR floor(CAST(x AS DOUBLE)) > 6589335.0
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(month(_sas_greg_date(
        CASE
          WHEN floor(CAST(x AS DOUBLE)) >= -138061.0 AND floor(CAST(x AS DOUBLE)) <= 6589335.0
            THEN floor(CAST(x AS DOUBLE))
          ELSE 0.0
        END
      )) AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_day | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_day(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x)
      OR floor(CAST(x AS DOUBLE)) < -138061.0 OR floor(CAST(x AS DOUBLE)) > 6589335.0
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(day(_sas_greg_date(
        CASE
          WHEN floor(CAST(x AS DOUBLE)) >= -138061.0 AND floor(CAST(x AS DOUBLE)) <= 6589335.0
            THEN floor(CAST(x AS DOUBLE))
          ELSE 0.0
        END
      )) AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_qtr | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_qtr(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x)
      OR floor(CAST(x AS DOUBLE)) < -138061.0 OR floor(CAST(x AS DOUBLE)) > 6589335.0
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': floor((_sas_civil_ymd(_sas_day_to_greg(
        CASE
          WHEN floor(CAST(x AS DOUBLE)) >= -138061.0 AND floor(CAST(x AS DOUBLE)) <= 6589335.0
            THEN floor(CAST(x AS DOUBLE))
          ELSE 0.0
        END
      )).m - 1.0) / 3.0) + 1.0,
      'invalid': FALSE
    }
  END
);

-- sas_fn_weekday | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_weekday(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x)
      OR floor(CAST(x AS DOUBLE)) < -137774.0 OR floor(CAST(x AS DOUBLE)) > 6589335.0
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': CAST(
        (((CAST(
          CASE
            WHEN floor(CAST(x AS DOUBLE)) >= -137774.0 AND floor(CAST(x AS DOUBLE)) <= 6589335.0
              THEN floor(CAST(x AS DOUBLE))
            ELSE 0.0
          END
        AS BIGINT) + 5) % 7) + 7) % 7 + 1 AS DOUBLE),
      'invalid': FALSE
    }
  END
);

-- sas_fn_mdy | DOUBLE, DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_mdy(m, d, y) AS (
  CASE
    WHEN m IS NULL OR d IS NULL OR y IS NULL
      OR _sas_num_bad(m) OR _sas_num_bad(d) OR _sas_num_bad(y)
      OR abs(CAST(m AS DOUBLE)) >= 1e15 OR abs(CAST(d AS DOUBLE)) >= 1e15 OR abs(CAST(y AS DOUBLE)) >= 1e15
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([CAST(floor(CAST(y AS DOUBLE)) AS BIGINT)], lambda yr:
      list_transform([
        CASE
          WHEN yr >= 0 AND yr < 100 THEN CASE WHEN yr < 40 THEN 2000 + yr ELSE 1900 + yr END
          ELSE yr
        END
      ], lambda yi:
        list_transform([CAST(floor(CAST(m AS DOUBLE)) AS BIGINT)], lambda mi:
          list_transform([CAST(floor(CAST(d AS DOUBLE)) AS BIGINT)], lambda di:
            list_transform([
              CASE
                WHEN mi IN (1, 3, 5, 7, 8, 10, 12) THEN 31
                WHEN mi IN (4, 6, 9, 11) THEN 30
                WHEN mi = 2 THEN
                  CASE
                    WHEN (yi % 4 = 0 AND yi % 100 <> 0) OR (yi % 400 = 0 AND yi % 4000 <> 0) THEN 29
                    ELSE 28
                  END
                ELSE 0
              END
            ], lambda dim:
              CASE
                WHEN yi < 1582 OR yi > 20000 OR mi < 1 OR mi > 12 OR di < 1 OR di > dim
                  THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
                ELSE {'value': CAST(_sas_greg_to_day(_sas_greg_days(yi, mi, di)) AS DOUBLE), 'invalid': FALSE}
              END
            )[1]
          )[1]
        )[1]
      )[1]
    )[1]
  END
);

-- sas_fn_datepart | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_datepart(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x)
      OR floor(CAST(x AS DOUBLE) / 86400.0::DOUBLE) < -138061.0
      OR floor(CAST(x AS DOUBLE) / 86400.0::DOUBLE) > 6589335.0
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {'value': floor(CAST(x AS DOUBLE) / 86400.0::DOUBLE) + 0.0::DOUBLE, 'invalid': FALSE}
  END
);

-- sas_fn_timepart | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_timepart(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x)
      OR floor(CAST(x AS DOUBLE) / 86400.0::DOUBLE) < -138061.0
      OR floor(CAST(x AS DOUBLE) / 86400.0::DOUBLE) > 6589335.0
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([
      CAST(x AS DOUBLE) - floor(CAST(x AS DOUBLE) / 86400.0::DOUBLE) * 86400.0::DOUBLE
    ], lambda res:
      CASE
        WHEN _sas_is_subnormal(res) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
        ELSE {'value': res, 'invalid': FALSE}
      END
    )[1]
  END
);

-- sas_fn_hour | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_hour(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x) OR abs(CAST(x AS DOUBLE)) > 1e10::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE {
      'value': floor((CAST(x AS DOUBLE) - floor(CAST(x AS DOUBLE) / 86400.0::DOUBLE) * 86400.0::DOUBLE) / 3600.0::DOUBLE) + 0.0::DOUBLE,
      'invalid': FALSE
    }
  END
);

-- sas_fn_minute | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_minute(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x) OR abs(CAST(x AS DOUBLE)) > 1e10::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN CAST(x AS DOUBLE) = 0.0::DOUBLE
      THEN {'value': CAST(x AS DOUBLE), 'invalid': FALSE}
    ELSE {
      'value': floor((CAST(x AS DOUBLE) - floor(CAST(x AS DOUBLE) / 3600.0::DOUBLE) * 3600.0::DOUBLE) / 60.0::DOUBLE) + 0.0::DOUBLE,
      'invalid': FALSE
    }
  END
);

-- sas_fn_second | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_second(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x) OR abs(CAST(x AS DOUBLE)) > 1e10::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN CAST(x AS DOUBLE) = 0.0::DOUBLE
      THEN {'value': CAST(x AS DOUBLE), 'invalid': FALSE}
    ELSE list_transform([
      CAST(x AS DOUBLE) - floor(CAST(x AS DOUBLE) / 60.0::DOUBLE) * 60.0::DOUBLE
    ], lambda res:
      CASE
        WHEN _sas_is_subnormal(res) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
        ELSE {'value': res, 'invalid': FALSE}
      END
    )[1]
  END
);

-- sas_fn_hms | DOUBLE, DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_hms(h, m, s) AS (
  CASE
    WHEN h IS NULL OR m IS NULL OR s IS NULL
      OR _sas_num_bad(h) OR _sas_num_bad(m) OR _sas_num_bad(s)
      OR abs(CAST(h AS DOUBLE)) > 1e15::DOUBLE
      OR abs(CAST(m AS DOUBLE)) > 1e15::DOUBLE
      OR abs(CAST(s AS DOUBLE)) > 1e15::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([
      CAST(h AS DOUBLE) * 3600.0::DOUBLE + CAST(m AS DOUBLE) * 60.0::DOUBLE + CAST(s AS DOUBLE)
    ], lambda res:
      CASE
        WHEN res < 0.0::DOUBLE OR _sas_is_subnormal(res)
          THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
        ELSE {'value': res, 'invalid': FALSE}
      END
    )[1]
  END
);

-- sas_fn_dhms | DOUBLE, DOUBLE, DOUBLE, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_dhms(d, h, m, s) AS (
  CASE
    WHEN d IS NULL OR h IS NULL OR m IS NULL OR s IS NULL
      OR _sas_num_bad(d) OR _sas_num_bad(h) OR _sas_num_bad(m) OR _sas_num_bad(s)
      OR abs(CAST(d AS DOUBLE)) > 6589335.0::DOUBLE
      OR abs(CAST(h AS DOUBLE)) > 1e15::DOUBLE
      OR abs(CAST(m AS DOUBLE)) > 1e15::DOUBLE
      OR abs(CAST(s AS DOUBLE)) > 1e15::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([
      CAST(d AS DOUBLE) * 86400.0::DOUBLE + CAST(h AS DOUBLE) * 3600.0::DOUBLE + CAST(m AS DOUBLE) * 60.0::DOUBLE + CAST(s AS DOUBLE)
    ], lambda res:
      CASE
        WHEN _sas_is_subnormal(res) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
        ELSE {'value': res, 'invalid': FALSE}
      END
    )[1]
  END
);

-- sas_fn_datejul | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_datejul(j) AS (
  CASE
    WHEN j IS NULL OR _sas_num_bad(j)
      OR abs(CAST(j AS DOUBLE)) > 1e9::DOUBLE
      OR CAST(j AS DOUBLE) < 1.0::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([CAST(floor(CAST(j AS DOUBLE) / 1000.0::DOUBLE) AS BIGINT)], lambda y_raw:
      list_transform([
        CASE
          WHEN y_raw >= 0 AND y_raw < 100 THEN CASE WHEN y_raw < 40 THEN 2000 + y_raw ELSE 1900 + y_raw END
          ELSE y_raw
        END
      ], lambda yi:
        list_transform([CAST(j AS DOUBLE) - floor(CAST(j AS DOUBLE) / 1000.0::DOUBLE) * 1000.0::DOUBLE], lambda dd:
          CASE
            WHEN dd <> floor(dd)
              OR dd < 1.0::DOUBLE
              OR dd >= CASE WHEN (yi % 4 = 0 AND yi % 100 <> 0) OR (yi % 400 = 0 AND yi % 4000 <> 0) THEN 367.0::DOUBLE ELSE 366.0::DOUBLE END
              OR yi < 1582 OR yi > 20000
              THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
            ELSE {
              'value': CAST(_sas_greg_to_day(_sas_greg_days(yi, 1, 1)) AS DOUBLE) + dd - 1.0::DOUBLE,
              'invalid': FALSE
            }
          END
        )[1]
      )[1]
    )[1]
  END
);

-- sas_fn_juldate | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_juldate(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x)
      OR floor(CAST(x AS DOUBLE)) < -138061.0 OR floor(CAST(x AS DOUBLE)) > 6589335.0
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([CAST(floor(CAST(x AS DOUBLE)) AS BIGINT)], lambda di:
      list_transform([CAST(_sas_civil_ymd(_sas_day_to_greg(di)).y AS BIGINT)], lambda yi:
        list_transform([di - _sas_greg_to_day(_sas_greg_days(yi, 1, 1)) + 1], lambda yday: {
          'value': CAST(
            CASE WHEN yi >= 1940 AND yi < 2040 THEN (yi % 100) * 1000 + yday ELSE yi * 1000 + yday END
          AS DOUBLE),
          'invalid': FALSE
        })[1]
      )[1]
    )[1]
  END
);

-- sas_fn_juldate7 | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_juldate7(x) AS (
  CASE
    WHEN x IS NULL OR _sas_num_bad(x)
      OR floor(CAST(x AS DOUBLE)) < -138061.0 OR floor(CAST(x AS DOUBLE)) > 6589335.0
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([CAST(floor(CAST(x AS DOUBLE)) AS BIGINT)], lambda di:
      list_transform([CAST(_sas_civil_ymd(_sas_day_to_greg(di)).y AS BIGINT)], lambda yi:
        list_transform([di - _sas_greg_to_day(_sas_greg_days(yi, 1, 1)) + 1], lambda yday: {
          'value': CAST(yi * 1000 + yday AS DOUBLE),
          'invalid': FALSE
        })[1]
      )[1]
    )[1]
  END
);

-- ============================================================================
-- Character macros
-- ============================================================================

-- sas_fn_upcase | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_upcase(x) AS (
  CASE
    WHEN _sas_is_wide(x) THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    ELSE {'value': upper(coalesce(x, '')), 'invalid': FALSE}
  END
);

-- sas_fn_lowcase | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_lowcase(x) AS (
  CASE
    WHEN _sas_is_wide(x) THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    ELSE {'value': lower(coalesce(x, '')), 'invalid': FALSE}
  END
);

-- sas_fn_strip | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_strip(x) AS (
  trim(coalesce(x, ''), ' ')
);

-- sas_fn_trim | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_trim(x) AS (
  CASE
    WHEN rtrim(coalesce(x, ''), ' ') = '' THEN ' '
    ELSE rtrim(coalesce(x, ''), ' ')
  END
);

-- sas_fn_trimn | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_trimn(x) AS (
  CASE
    WHEN _sas_is_wide(x) THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    ELSE {'value': rtrim(coalesce(x, ''), ' '), 'invalid': FALSE}
  END
);

-- sas_fn_left | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_left(x) AS (
  ltrim(coalesce(x, ''), ' ')
  || repeat(' ', strlen(coalesce(x, '')) - strlen(ltrim(coalesce(x, ''), ' ')))
);

-- sas_fn_right | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_right(x) AS (
  repeat(' ', strlen(coalesce(x, '')) - strlen(rtrim(coalesce(x, ''), ' ')))
  || rtrim(coalesce(x, ''), ' ')
);

-- sas_fn_length | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_length(x) AS (
  CAST(greatest(strlen(rtrim(coalesce(x, ''), ' ')), 1) AS DOUBLE)
);

-- sas_fn_lengthn | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_lengthn(x) AS (
  CAST(strlen(rtrim(coalesce(x, ''), ' ')) AS DOUBLE)
);

-- sas_fn_lengthc | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_lengthc(x) AS (
  CAST(strlen(coalesce(x, '')) AS DOUBLE)
);

-- sas_fn_klength | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_klength(x) AS (
  CAST(length(rtrim(coalesce(x, ''), ' ')) AS DOUBLE)
);

-- sas_fn_index | VARCHAR, VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_index(x, s) AS (
  CASE
    WHEN x IS NULL OR s IS NULL THEN NULL::DOUBLE
    WHEN s = '' THEN 1.0::DOUBLE
    WHEN instr(x, s) = 0 THEN 0.0::DOUBLE
    ELSE CAST(strlen(substr(x, 1, instr(x, s) - 1)) + 1 AS DOUBLE)
  END
);

-- sas_fn_first | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_first(x) AS (
  CASE
    WHEN _sas_is_wide(x) THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN coalesce(x, '') = '' THEN {'value': ' ', 'invalid': FALSE}
    ELSE {'value': substr(x, 1, 1), 'invalid': FALSE}
  END
);

-- sas_fn_char | VARCHAR, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_char(x, pos) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_num_bad(pos)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN pos IS NULL
      THEN {'value': '', 'invalid': TRUE}
    WHEN trunc(CAST(pos AS DOUBLE)) < 1.0::DOUBLE
      OR CAST(pos AS DOUBLE) > CAST(length(coalesce(x, '')) AS DOUBLE)
      THEN {'value': ' ', 'invalid': FALSE}
    ELSE {
      'value': substr(
        coalesce(x, ''),
        CAST(CASE WHEN trunc(CAST(pos AS DOUBLE)) >= 1.0 AND CAST(pos AS DOUBLE) <= CAST(length(coalesce(x, '')) AS DOUBLE) THEN trunc(CAST(pos AS DOUBLE)) ELSE 1.0 END AS BIGINT),
        1
      ),
      'invalid': FALSE
    }
  END
);

-- sas_fn_reverse | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_reverse(x) AS (
  CASE
    WHEN _sas_is_wide(x) THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    ELSE {'value': reverse(coalesce(x, '')), 'invalid': FALSE}
  END
);

-- sas_fn_repeat | VARCHAR, DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_repeat(x, n) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_num_bad(n)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN n IS NULL OR CAST(n AS DOUBLE) < 0.0::DOUBLE
      THEN {'value': '', 'invalid': TRUE}
    WHEN CAST(n AS DOUBLE) > 1e15::DOUBLE AND CAST(n AS DOUBLE) < 1e300::DOUBLE
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN coalesce(x, '') = '' THEN {'value': '', 'invalid': FALSE}
    ELSE {
      'value': substr(
        repeat(
          x,
          CAST(least(trunc(CAST(n AS DOUBLE)), ceil(32767.0::DOUBLE / CAST(length(x) AS DOUBLE))) AS BIGINT) + 1
        ),
        1,
        32767
      ),
      'invalid': FALSE
    }
  END
);

-- sas_fn_compbl | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_compbl(x) AS (
  regexp_replace(coalesce(x, ''), ' {2,}', ' ', 'g')
);

-- sas_fn_dequote | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_dequote(x) AS (
  CASE
    WHEN _sas_is_wide(x) THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN starts_with(coalesce(x, ''), '''') THEN {
      'value': replace(
        regexp_extract(substr(x, 2), '^((?:[^'']|'''')*)', 1),
        '''''',
        ''''
      ),
      'invalid': FALSE
    }
    WHEN starts_with(coalesce(x, ''), '"') THEN {
      'value': replace(
        regexp_extract(substr(x, 2), '^((?:[^"]|"")*)', 1),
        '""',
        '"'
      ),
      'invalid': FALSE
    }
    ELSE {'value': coalesce(x, ''), 'invalid': FALSE}
  END
);

-- sas_fn_quote | VARCHAR[, VARCHAR]
CREATE OR REPLACE TEMP MACRO sas_fn_quote(x) AS (
  CASE
    WHEN _sas_is_wide(x) THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN strlen(rtrim(coalesce(x, ''), ' ')) + 2 + (strlen(rtrim(coalesce(x, ''), ' ')) - strlen(replace(rtrim(coalesce(x, ''), ' '), '"', ''))) > 200
      THEN {'value': '', 'invalid': TRUE}
    ELSE {'value': '"' || replace(coalesce(x, ''), '"', '""') || '"', 'invalid': FALSE}
  END
), (x, q) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_is_wide(q) THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN strlen(rtrim(coalesce(x, ''), ' ')) + 2 + (strlen(rtrim(coalesce(x, ''), ' ')) - strlen(replace(rtrim(coalesce(x, ''), ' '), CASE WHEN substr(coalesce(q, ''), 1, 1) = '''' THEN '''' ELSE '"' END, ''))) > 200
      THEN {'value': '', 'invalid': TRUE}
    WHEN substr(coalesce(q, ''), 1, 1) = ''''
      THEN {'value': '''' || replace(coalesce(x, ''), '''', '''''') || '''', 'invalid': FALSE}
    ELSE {'value': '"' || replace(coalesce(x, ''), '"', '""') || '"', 'invalid': FALSE}
  END
);

-- sas_fn_rank | VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_rank(x) AS (
  CASE
    WHEN _sas_is_wide(x) THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN coalesce(x, '') = '' THEN {'value': 32.0::DOUBLE, 'invalid': FALSE}
    ELSE {'value': CAST(ascii(substr(x, 1, 1)) AS DOUBLE), 'invalid': FALSE}
  END
);

-- sas_fn_byte | DOUBLE
CREATE OR REPLACE TEMP MACRO sas_fn_byte(n) AS (
  CASE
    WHEN n IS NULL OR _sas_num_bad(n)
      OR CAST(n AS DOUBLE) < 1.0::DOUBLE
      OR CAST(n AS DOUBLE) >= 128.0::DOUBLE
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    ELSE {
      'value': chr(CAST(CASE WHEN CAST(n AS DOUBLE) >= 1.0 AND CAST(n AS DOUBLE) < 128.0 THEN trunc(CAST(n AS DOUBLE)) ELSE 32.0 END AS INTEGER)),
      'invalid': FALSE
    }
  END
);

-- sas_fn_tranwrd | VARCHAR, VARCHAR, VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_tranwrd(x, from_s, to_s) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_is_wide(from_s) OR _sas_is_wide(to_s)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN coalesce(from_s, '') = ''
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    ELSE {
      'value': replace(coalesce(x, ''), from_s, CASE WHEN coalesce(to_s, '') = '' THEN ' ' ELSE to_s END),
      'invalid': FALSE
    }
  END
);

-- sas_fn_transtrn | VARCHAR, VARCHAR, VARCHAR
CREATE OR REPLACE TEMP MACRO sas_fn_transtrn(x, from_s, to_s) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_is_wide(from_s) OR _sas_is_wide(to_s)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN coalesce(from_s, '') = '' THEN {'value': coalesce(x, ''), 'invalid': FALSE}
    ELSE {'value': replace(coalesce(x, ''), from_s, coalesce(to_s, '')), 'invalid': FALSE}
  END
);

-- sas_fn_substrn | VARCHAR, DOUBLE[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_substrn(x, pos) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_num_bad(pos)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN pos IS NULL OR CAST(pos AS DOUBLE) <= -1e300::DOUBLE
      THEN {'value': '', 'invalid': TRUE}
    WHEN abs(CAST(pos AS DOUBLE)) > 2147483648.0::DOUBLE AND abs(CAST(pos AS DOUBLE)) < 1e300::DOUBLE
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN trunc(CAST(pos AS DOUBLE)) > CAST(length(coalesce(x, '')) AS DOUBLE)
      THEN {'value': '', 'invalid': FALSE}
    ELSE {
      'value': substr(
        coalesce(x, ''),
        CAST(greatest(1.0::DOUBLE, CASE WHEN abs(CAST(pos AS DOUBLE)) <= 2147483648.0 THEN trunc(CAST(pos AS DOUBLE)) ELSE 1.0 END) AS BIGINT)
      ),
      'invalid': FALSE
    }
  END
), (x, pos, len_v) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_num_bad(pos) OR _sas_num_bad(len_v)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN pos IS NULL OR len_v IS NULL OR CAST(pos AS DOUBLE) <= -1e300::DOUBLE
      THEN {'value': '', 'invalid': TRUE}
    WHEN (abs(CAST(pos AS DOUBLE)) > 2147483648.0::DOUBLE AND abs(CAST(pos AS DOUBLE)) < 1e300::DOUBLE)
      OR (abs(CAST(len_v AS DOUBLE)) > 2147483648.0::DOUBLE AND abs(CAST(len_v AS DOUBLE)) < 1e300::DOUBLE)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN CAST(len_v AS DOUBLE) <= 0.0::DOUBLE
      OR trunc(CAST(pos AS DOUBLE)) > CAST(length(coalesce(x, '')) AS DOUBLE)
      OR trunc(CAST(pos AS DOUBLE)) + trunc(CAST(len_v AS DOUBLE)) - 1.0::DOUBLE < 1.0::DOUBLE
      THEN {'value': '', 'invalid': FALSE}
    ELSE {
      'value': substr(
        coalesce(x, ''),
        CAST(greatest(1.0::DOUBLE, CASE WHEN abs(CAST(pos AS DOUBLE)) <= 2147483648.0 THEN trunc(CAST(pos AS DOUBLE)) ELSE 1.0 END) AS BIGINT),
        CAST(
          least(
            CAST(length(coalesce(x, '')) AS DOUBLE),
            CASE WHEN abs(CAST(pos AS DOUBLE)) <= 2147483648.0 THEN trunc(CAST(pos AS DOUBLE)) ELSE 0.0 END
            + CASE
                WHEN abs(CAST(len_v AS DOUBLE)) <= 2147483648.0 THEN trunc(CAST(len_v AS DOUBLE))
                WHEN CAST(len_v AS DOUBLE) > 0.0 THEN CAST(length(coalesce(x, '')) AS DOUBLE)
                ELSE 0.0
              END
            - 1.0::DOUBLE
          )
          - greatest(1.0::DOUBLE, CASE WHEN abs(CAST(pos AS DOUBLE)) <= 2147483648.0 THEN trunc(CAST(pos AS DOUBLE)) ELSE 1.0 END)
          + 1.0::DOUBLE
        AS BIGINT)
      ),
      'invalid': FALSE
    }
  END
);

-- sas_fn_substr | VARCHAR, DOUBLE[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_substr(x, pos) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_num_bad(pos)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN pos IS NULL
      OR trunc(CAST(pos AS DOUBLE)) < 1.0::DOUBLE
      OR trunc(CAST(pos AS DOUBLE)) > CAST(length(coalesce(x, '')) AS DOUBLE)
      THEN {'value': '', 'invalid': TRUE}
    ELSE {
      'value': substr(
        coalesce(x, ''),
        CAST(CASE WHEN trunc(CAST(pos AS DOUBLE)) >= 1.0 AND trunc(CAST(pos AS DOUBLE)) <= CAST(length(coalesce(x, '')) AS DOUBLE) THEN trunc(CAST(pos AS DOUBLE)) ELSE 1.0 END AS BIGINT)
      ),
      'invalid': FALSE
    }
  END
), (x, pos, len_v) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_num_bad(pos) OR _sas_num_bad(len_v)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN pos IS NULL
      OR trunc(CAST(pos AS DOUBLE)) < 1.0::DOUBLE
      OR trunc(CAST(pos AS DOUBLE)) > CAST(length(coalesce(x, '')) AS DOUBLE)
      THEN {'value': '', 'invalid': TRUE}
    WHEN len_v IS NULL
      OR trunc(CAST(len_v AS DOUBLE)) <= 0.0::DOUBLE
      OR (trunc(CAST(pos AS DOUBLE)) + trunc(CAST(len_v AS DOUBLE)) - 1.0::DOUBLE > CAST(length(coalesce(x, '')) AS DOUBLE))
      THEN {
        'value': substr(
          coalesce(x, ''),
          CAST(CASE WHEN trunc(CAST(pos AS DOUBLE)) >= 1.0 AND trunc(CAST(pos AS DOUBLE)) <= CAST(length(coalesce(x, '')) AS DOUBLE) THEN trunc(CAST(pos AS DOUBLE)) ELSE 1.0 END AS BIGINT)
        ),
        'invalid': TRUE
      }
    ELSE {
      'value': substr(
        coalesce(x, ''),
        CAST(CASE WHEN trunc(CAST(pos AS DOUBLE)) >= 1.0 AND trunc(CAST(pos AS DOUBLE)) <= CAST(length(coalesce(x, '')) AS DOUBLE) THEN trunc(CAST(pos AS DOUBLE)) ELSE 1.0 END AS BIGINT),
        CAST(CASE WHEN trunc(CAST(len_v AS DOUBLE)) >= 1.0 AND trunc(CAST(len_v AS DOUBLE)) <= CAST(length(coalesce(x, '')) AS DOUBLE) THEN trunc(CAST(len_v AS DOUBLE)) ELSE 1.0 END AS BIGINT)
      ),
      'invalid': FALSE
    }
  END
);

-- sas_fn_ksubstr | VARCHAR, DOUBLE[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_ksubstr(x, pos) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_num_bad(pos)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN pos IS NOT NULL AND abs(CAST(pos AS DOUBLE)) > 32767.0::DOUBLE AND abs(CAST(pos AS DOUBLE)) < 1e300::DOUBLE
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN pos IS NULL
      OR abs(CAST(pos AS DOUBLE)) >= 1e300::DOUBLE
      OR trunc(CAST(pos AS DOUBLE)) < 1.0::DOUBLE
      OR trunc(CAST(pos AS DOUBLE)) > CAST(length(coalesce(x, '')) AS DOUBLE)
      THEN {'value': '', 'invalid': TRUE}
    ELSE {
      'value': substr(
        coalesce(x, ''),
        CAST(CASE WHEN trunc(CAST(pos AS DOUBLE)) >= 1.0 AND trunc(CAST(pos AS DOUBLE)) <= CAST(length(coalesce(x, '')) AS DOUBLE) THEN trunc(CAST(pos AS DOUBLE)) ELSE 1.0 END AS BIGINT)
      ),
      'invalid': FALSE
    }
  END
), (x, pos, len_v) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_num_bad(pos) OR _sas_num_bad(len_v)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN (pos IS NOT NULL AND abs(CAST(pos AS DOUBLE)) > 32767.0::DOUBLE AND abs(CAST(pos AS DOUBLE)) < 1e300::DOUBLE)
      OR (len_v IS NOT NULL AND abs(CAST(len_v AS DOUBLE)) > 32767.0::DOUBLE AND abs(CAST(len_v AS DOUBLE)) < 1e300::DOUBLE)
      OR (len_v IS NOT NULL AND CAST(len_v AS DOUBLE) > 0.0::DOUBLE AND CAST(len_v AS DOUBLE) < 1.0::DOUBLE)
      THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN pos IS NULL OR len_v IS NULL
      OR abs(CAST(pos AS DOUBLE)) >= 1e300::DOUBLE
      OR abs(CAST(len_v AS DOUBLE)) >= 1e300::DOUBLE
      OR trunc(CAST(pos AS DOUBLE)) < 1.0::DOUBLE
      OR trunc(CAST(pos AS DOUBLE)) > CAST(length(coalesce(x, '')) AS DOUBLE)
      OR CAST(len_v AS DOUBLE) <= 0.0::DOUBLE
      THEN {'value': '', 'invalid': TRUE}
    ELSE {
      'value': substr(
        coalesce(x, ''),
        CAST(CASE WHEN trunc(CAST(pos AS DOUBLE)) >= 1.0 AND trunc(CAST(pos AS DOUBLE)) <= CAST(length(coalesce(x, '')) AS DOUBLE) THEN trunc(CAST(pos AS DOUBLE)) ELSE 1.0 END AS BIGINT),
        CAST(CASE WHEN trunc(CAST(len_v AS DOUBLE)) >= 1.0 AND trunc(CAST(len_v AS DOUBLE)) <= 32767.0 THEN trunc(CAST(len_v AS DOUBLE)) ELSE 1.0 END AS BIGINT)
      ),
      'invalid': FALSE
    }
  END
);

-- ============================================================================
-- CAT family (all support optional target width max_len; default 200)
-- ============================================================================

CREATE OR REPLACE TEMP MACRO _sas_cat_fit(res, has_wide, max_len) AS (
  CASE
    WHEN has_wide THEN {'value': NULL::VARCHAR, 'invalid': TRUE}
    WHEN max_len IS NOT NULL AND (
      _sas_num_bad(max_len)
      OR strlen(res) > CAST(max_len AS BIGINT)
      OR (CAST(max_len AS BIGINT) > 200 AND strlen(res) > 200)
    ) THEN {'value': '', 'invalid': TRUE}
    ELSE {'value': res, 'invalid': FALSE}
  END
);

-- sas_fn_cats | VARCHAR[][, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_cats(xs) AS (
  _sas_cat_fit(
    array_to_string(list_transform(xs, lambda x: trim(coalesce(x, ''), ' ')), ''),
    _sas_any_wide(xs),
    200.0
  )
), (xs, max_len) AS (
  _sas_cat_fit(
    array_to_string(list_transform(xs, lambda x: trim(coalesce(x, ''), ' ')), ''),
    _sas_any_wide(xs),
    max_len
  )
);

-- sas_fn_catt | VARCHAR[][, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_catt(xs) AS (
  _sas_cat_fit(
    array_to_string(list_transform(xs, lambda x: rtrim(coalesce(x, ''), ' ')), ''),
    _sas_any_wide(xs),
    200.0
  )
), (xs, max_len) AS (
  _sas_cat_fit(
    array_to_string(list_transform(xs, lambda x: rtrim(coalesce(x, ''), ' ')), ''),
    _sas_any_wide(xs),
    max_len
  )
);

-- sas_fn_cat | VARCHAR[][, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_cat(xs) AS (
  _sas_cat_fit(
    array_to_string(list_transform(xs, lambda x: coalesce(x, '')), ''),
    _sas_any_wide(xs),
    200.0
  )
), (xs, max_len) AS (
  _sas_cat_fit(
    array_to_string(list_transform(xs, lambda x: coalesce(x, '')), ''),
    _sas_any_wide(xs),
    max_len
  )
);

-- Internal helper: CATX with explicit target buffer length
CREATE OR REPLACE TEMP MACRO _sas_catx(sep, xs, max_len) AS (
  list_transform([
    list_filter(
      list_transform(xs, lambda x: trim(coalesce(x, ''), ' ')),
      lambda x: x <> ''
    )
  ], lambda kept:
    _sas_cat_fit(
      CASE
        WHEN len(kept) = 0 THEN ''
        ELSE list_reduce(kept, lambda acc, x: acc || coalesce(sep, '') || x)
      END,
      _sas_is_wide(sep) OR _sas_any_wide(xs),
      max_len
    )
  )[1]
);

-- sas_fn_catx | VARCHAR, VARCHAR[][, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_catx(sep, xs) AS (
  _sas_catx(sep, xs, 200.0)
), (sep, xs, max_len) AS (
  _sas_catx(sep, xs, max_len)
);

-- ============================================================================
-- Character-class (ANY*/NOT*), COUNT, VERIFY and INDEXC macros
-- ============================================================================

-- Internal helper: ASCII character-class search (forward if start > 0, backward if start < 0)
CREATE OR REPLACE TEMP MACRO _sas_any_class(x, start_pos, pat) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_num_bad(start_pos)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN start_pos IS NOT NULL AND abs(CAST(start_pos AS DOUBLE)) >= 2147483648.0::DOUBLE
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([coalesce(x, '')], lambda s:
      list_transform([length(s)], lambda n:
        list_transform([
          CASE
            WHEN start_pos IS NULL THEN 1::BIGINT
            ELSE CAST(trunc(CAST(start_pos AS DOUBLE)) AS BIGINT)
          END
        ], lambda st:
          CASE
            WHEN st = 0 OR st > n OR n = 0
              THEN {'value': 0.0::DOUBLE, 'invalid': FALSE}
            WHEN st > 0 THEN
              list_transform([regexp_split_to_array(substr(s, st), pat)], lambda sp:
                CASE
                  WHEN len(sp) >= 2
                    THEN {'value': CAST(st + length(sp[1]) AS DOUBLE), 'invalid': FALSE}
                  ELSE {'value': 0.0::DOUBLE, 'invalid': FALSE}
                END
              )[1]
            ELSE
              list_transform([regexp_split_to_array(reverse(substr(s, 1, least(-st, n))), pat)], lambda sp:
                CASE
                  WHEN len(sp) >= 2
                    THEN {'value': CAST(least(-st, n) - length(sp[1]) AS DOUBLE), 'invalid': FALSE}
                  ELSE {'value': 0.0::DOUBLE, 'invalid': FALSE}
                END
              )[1]
          END
        )[1]
      )[1]
    )[1]
  END
);

-- sas_fn_anyalnum | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_anyalnum(x) AS (
  _sas_any_class(x, 1.0, '[A-Za-z0-9]')
), (x, s) AS (
  _sas_any_class(x, s, '[A-Za-z0-9]')
);

-- sas_fn_anyalpha | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_anyalpha(x) AS (
  _sas_any_class(x, 1.0, '[A-Za-z]')
), (x, s) AS (
  _sas_any_class(x, s, '[A-Za-z]')
);

-- sas_fn_anydigit | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_anydigit(x) AS (
  _sas_any_class(x, 1.0, '[0-9]')
), (x, s) AS (
  _sas_any_class(x, s, '[0-9]')
);

-- sas_fn_anylower | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_anylower(x) AS (
  _sas_any_class(x, 1.0, '[a-z]')
), (x, s) AS (
  _sas_any_class(x, s, '[a-z]')
);

-- sas_fn_anyupper | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_anyupper(x) AS (
  _sas_any_class(x, 1.0, '[A-Z]')
), (x, s) AS (
  _sas_any_class(x, s, '[A-Z]')
);

-- sas_fn_anyprint | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_anyprint(x) AS (
  _sas_any_class(x, 1.0, '[\x20-\x7e]')
), (x, s) AS (
  _sas_any_class(x, s, '[\x20-\x7e]')
);

-- sas_fn_anypunct | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_anypunct(x) AS (
  _sas_any_class(x, 1.0, '[!"#$%&''()*+,\-./:;<=>?@\[\\\]^_`{|}~]')
), (x, s) AS (
  _sas_any_class(x, s, '[!"#$%&''()*+,\-./:;<=>?@\[\\\]^_`{|}~]')
);

-- sas_fn_anyspace | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_anyspace(x) AS (
  _sas_any_class(x, 1.0, '[ \t\n\r\f\v]')
), (x, s) AS (
  _sas_any_class(x, s, '[ \t\n\r\f\v]')
);

-- sas_fn_notalnum | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_notalnum(x) AS (
  _sas_any_class(x, 1.0, '[^A-Za-z0-9]')
), (x, s) AS (
  _sas_any_class(x, s, '[^A-Za-z0-9]')
);

-- sas_fn_notalpha | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_notalpha(x) AS (
  _sas_any_class(x, 1.0, '[^A-Za-z]')
), (x, s) AS (
  _sas_any_class(x, s, '[^A-Za-z]')
);

-- sas_fn_notdigit | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_notdigit(x) AS (
  _sas_any_class(x, 1.0, '[^0-9]')
), (x, s) AS (
  _sas_any_class(x, s, '[^0-9]')
);

-- sas_fn_notlower | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_notlower(x) AS (
  _sas_any_class(x, 1.0, '[^a-z]')
), (x, s) AS (
  _sas_any_class(x, s, '[^a-z]')
);

-- sas_fn_notupper | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_notupper(x) AS (
  _sas_any_class(x, 1.0, '[^A-Z]')
), (x, s) AS (
  _sas_any_class(x, s, '[^A-Z]')
);

-- sas_fn_notprint | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_notprint(x) AS (
  _sas_any_class(x, 1.0, '[^\x20-\x7e]')
), (x, s) AS (
  _sas_any_class(x, s, '[^\x20-\x7e]')
);

-- sas_fn_notpunct | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_notpunct(x) AS (
  _sas_any_class(x, 1.0, '[^!"#$%&''()*+,\-./:;<=>?@\[\\\]^_`{|}~]')
), (x, s) AS (
  _sas_any_class(x, s, '[^!"#$%&''()*+,\-./:;<=>?@\[\\\]^_`{|}~]')
);

-- sas_fn_notspace | VARCHAR[, DOUBLE]
CREATE OR REPLACE TEMP MACRO sas_fn_notspace(x) AS (
  _sas_any_class(x, 1.0, '[^ \t\n\r\f\v]')
), (x, s) AS (
  _sas_any_class(x, s, '[^ \t\n\r\f\v]')
);

-- Internal helper: COUNT with optional modifiers ('i', 't')
CREATE OR REPLACE TEMP MACRO _sas_count(x, sub, mods) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_is_wide(sub) OR _sas_is_wide(mods) OR sub IS NULL
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    ELSE list_transform([
      CASE WHEN instr(lower(coalesce(mods, '')), 't') > 0 THEN rtrim(coalesce(x, ''), ' ') ELSE coalesce(x, '') END
    ], lambda s0:
      list_transform([
        CASE WHEN instr(lower(coalesce(mods, '')), 't') > 0 THEN rtrim(coalesce(sub, ''), ' ') ELSE coalesce(sub, '') END
      ], lambda b0:
        list_transform([
          CASE WHEN instr(lower(coalesce(mods, '')), 'i') > 0 THEN lower(s0) ELSE s0 END
        ], lambda s:
          list_transform([
            CASE WHEN instr(lower(coalesce(mods, '')), 'i') > 0 THEN lower(b0) ELSE b0 END
          ], lambda b:
            CASE
              WHEN b = '' THEN {'value': 0.0::DOUBLE, 'invalid': FALSE}
              ELSE {'value': CAST((length(s) - length(replace(s, b, ''))) // length(b) AS DOUBLE), 'invalid': FALSE}
            END
          )[1]
        )[1]
      )[1]
    )[1]
  END
);

-- sas_fn_count | VARCHAR, VARCHAR[, VARCHAR]
CREATE OR REPLACE TEMP MACRO sas_fn_count(x, sub) AS (
  _sas_count(x, sub, '')
), (x, sub, mods) AS (
  _sas_count(x, sub, mods)
);

-- sas_fn_verify | VARCHAR, VARCHAR[] (linear-time O(L) RE2 prefix scan)
CREATE OR REPLACE TEMP MACRO sas_fn_verify(x, xs) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_any_wide(xs)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN coalesce(x, '') = ''
      THEN {'value': 0.0::DOUBLE, 'invalid': FALSE}
    ELSE list_transform([
      CASE WHEN len(xs) = 0 THEN '' ELSE array_to_string(list_transform(xs, lambda s: coalesce(s, '')), '') END
    ], lambda chars:
      CASE
        WHEN chars = '' THEN {'value': 1.0::DOUBLE, 'invalid': FALSE}
        ELSE list_transform([regexp_extract(x, '^[' || _sas_re2_cc_escape(chars) || ']*')], lambda m: {
          'value': CASE WHEN length(m) = length(x) THEN 0.0::DOUBLE ELSE CAST(length(m) + 1 AS DOUBLE) END,
          'invalid': FALSE
        })[1]
      END
    )[1]
  END
);

-- sas_fn_indexc | VARCHAR, VARCHAR[] (linear-time O(L) RE2 prefix scan)
CREATE OR REPLACE TEMP MACRO sas_fn_indexc(x, xs) AS (
  CASE
    WHEN _sas_is_wide(x) OR _sas_any_wide(xs)
      THEN {'value': NULL::DOUBLE, 'invalid': TRUE}
    WHEN coalesce(x, '') = ''
      THEN {'value': 0.0::DOUBLE, 'invalid': FALSE}
    ELSE list_transform([
      CASE WHEN len(xs) = 0 THEN '' ELSE array_to_string(list_transform(xs, lambda s: coalesce(s, '')), '') END
    ], lambda chars:
      CASE
        WHEN chars = '' THEN {'value': 0.0::DOUBLE, 'invalid': FALSE}
        ELSE list_transform([regexp_extract(x, '^[^' || _sas_re2_cc_escape(chars) || ']*')], lambda m: {
          'value': CASE WHEN length(m) = length(x) THEN 0.0::DOUBLE ELSE CAST(length(m) + 1 AS DOUBLE) END,
          'invalid': FALSE
        })[1]
      END
    )[1]
  END
);

-- sim.data random-draw macros.
--
-- Every draw is a pure function of the run seed, an event id and a draw
-- name. The seed is the only substitution: an engine puts the seed as text in
-- place of the token below, with its single quotes doubled, before running
-- this file. The token may stand only inside single quotes, never in a
-- comment: a seed with a line break would end the comment and run as SQL.
-- Nothing else in this file is templated.
--
-- Portable SQL: these macros use only md5_number_lower, a shift, a division
-- by 2^53, addition and multiplication, so DuckDB on any platform (native or
-- WebAssembly) returns the same doubles in any row order.

-- u: a uniform draw in [0, 1).
CREATE OR REPLACE MACRO u(ds_id, ds_draw) AS
  (md5_number_lower('{{seed}}' || '|' || CAST(ds_id AS VARCHAR) || '|' || CAST(ds_draw AS VARCHAR)) >> 11)
  / 9007199254740992.0;

-- u_int: an integer from lo to hi, both inclusive. NULL when hi < lo.
CREATE OR REPLACE MACRO u_int(ds_id, ds_draw, ds_lo, ds_hi) AS
  CASE WHEN ds_hi >= ds_lo
       THEN CAST(ds_lo + floor(u(ds_id, ds_draw) * (ds_hi - ds_lo + 1)) AS INTEGER) END;

-- u_norm: an approximately normal draw (Irwin-Hall: the sum of twelve
-- uniforms minus six), scaled to the given mean and standard deviation.
CREATE OR REPLACE MACRO u_norm(ds_id, ds_draw, ds_mean, ds_sd) AS
  ds_mean + ds_sd * (
      u(ds_id, CAST(ds_draw AS VARCHAR) || '#1')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#2')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#3')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#4')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#5')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#6')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#7')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#8')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#9')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#10')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#11')
    + u(ds_id, CAST(ds_draw AS VARCHAR) || '#12')
    - 6.0);

-- u_date: a date from d0 to d1, both inclusive. NULL when d1 < d0.
CREATE OR REPLACE MACRO u_date(ds_id, ds_draw, ds_d0, ds_d1) AS
  CAST(CAST(ds_d0 AS DATE)
       + u_int(ds_id, ds_draw, 0, CAST(datediff('day', CAST(ds_d0 AS DATE), CAST(ds_d1 AS DATE)) AS INTEGER))
       AS DATE);

-- arm_draw: the draw that picks a participant's arm, by the participant's event
-- id. It is named by the randomization event, which a participant who is never
-- enrolled does not have.
CREATE OR REPLACE MACRO arm_draw(ds_id) AS u(CAST(ds_id AS VARCHAR) || '/enrollment:1/randomization:1', 'arm');

-- plan_offset: the days from first dose at which a visit is planned. A visit
-- with a study day has day 1 on the day of first dose and day -1 the day
-- before it; there is no day 0. A visit without one is a whole number of
-- visit gaps after first dose. NULL when it has neither.
CREATE OR REPLACE MACRO plan_offset(ds_day, ds_gaps, ds_gap_days) AS
  CAST(CASE WHEN ds_day > 0 THEN ds_day - 1
            WHEN ds_day IS NOT NULL THEN ds_day
            ELSE ds_gaps * ds_gap_days END AS INTEGER);

-- visit_key: what a visit's event id ends in, and so what its draws follow.
-- In a plan by study day that is the visit's name, so a visit put in or moved
-- leaves the draws of the others as they were; / and % are written as in an
-- address, since an event id is a path. In a plan by visit gaps it is the
-- visit's number.
CREATE OR REPLACE MACRO visit_key(ds_day, ds_n, ds_name) AS
  CASE WHEN ds_day IS NULL THEN CAST(ds_n AS VARCHAR)
       ELSE replace(replace(ds_name, '%', '%25'), '/', '%2F') END;

-- liver_level: a liver test on one day of a liver course, in multiples of the
-- upper limit of normal. From 1 on the first day it climbs by equal factors a
-- day to its peak, and then halves every ds_half days. 0 before the course.
-- It uses pow, whose last bit may differ between platforms: round the result.
CREATE OR REPLACE MACRO liver_level(ds_day, ds_start, ds_peak_day, ds_peak, ds_half) AS
  CASE WHEN ds_day < ds_start THEN 0
       WHEN ds_day <= ds_peak_day THEN pow(ds_peak, (ds_day - ds_start) / (ds_peak_day - ds_start))
       ELSE ds_peak * pow(0.5, (ds_day - ds_peak_day) / ds_half) END;

-- ramp: how far along a change is, from 0 on the first day to 1 after ds_full
-- days, in a straight line, and 1 from then on. 0 for no days.
CREATE OR REPLACE MACRO ramp(ds_days, ds_full) AS
  CASE WHEN ds_days > 0 THEN least(1.0, CAST(ds_days AS DOUBLE) / ds_full) ELSE 0 END;

-- lab_grade: the toxicity grade of a lab result by how far it lies beyond the
-- normal range on the test's abnormal side, in units of ds_unit: 0 inside the
-- range, 1 up to 0.4 units, 2 up to 0.7, 3 up to 1, and 4 from there.
CREATE OR REPLACE MACRO lab_grade(ds_value, ds_side, ds_lo, ds_hi, ds_unit) AS
  CASE WHEN ds_side = 'L' AND ds_value < ds_lo
         THEN 1 + CAST(least(3, floor(greatest(0, (ds_lo - ds_value) / ds_unit - 0.1) / 0.3)) AS INTEGER)
       WHEN ds_side = 'H' AND ds_value > ds_hi
         THEN 1 + CAST(least(3, floor(greatest(0, (ds_value - ds_hi) / ds_unit - 0.1) / 0.3)) AS INTEGER)
       ELSE 0 END;

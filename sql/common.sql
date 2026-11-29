-- Plausibility limits, one value per minute, arterial mean pressure preferred over cuff.
create or replace table v as
select id, t, k, median(v) v from v0
where (k = 'hr' and v between 20 and 250) or (k = 'sat' and v between 50 and 100)
   or (k in ('rr', 'rs') and v between 3 and 70) or (k in ('art', 'cuff') and v between 20 and 200)
   or (k = 'fio2' and v between 21 and 100)
group by id, t, k;

create or replace table bp as
select id, t, coalesce(max(v) filter (where k = 'art'), max(v) filter (where k = 'cuff')) v
from v where k in ('art', 'cuff') group by id, t;

-- Hourly medians in ICU hours 0-5 ([0, 360) min).
create or replace table hourly as
select id, t // 60 h, k, median(v) v
from (select * from v where k in ('rr', 'sat', 'rs', 'hr', 'fio2') union all select id, t, 'map' k, v from bp)
where t >= 0 and t < 360
group by id, h, k;

create or replace table vsum as
select id,
       count(*) filter (where k = 'rr') nr, count(*) filter (where k = 'sat') ns,
       avg(v) filter (where k = 'rr') rr, min(v) filter (where k = 'sat') minsat,
       avg(v) filter (where k = 'hr') hr, avg(v) filter (where k = 'sat') sat,
       avg(v) filter (where k = 'map') map, avg(v) filter (where k = 'rs') setrr,
       count(*) filter (where k = 'hr') nh, avg(v) filter (where k = 'fio2') fio2
from hourly group by id;

-- Hourly SpO2 in ICU hours 6-23 for the desaturation outcome.
create or replace table later as
select id, count(*) late_hours, min(sat) late_min
from (select id, t // 60 h, median(v) sat from v where k = 'sat' and t >= 360 and t < 1440 group by id, h)
group by id;

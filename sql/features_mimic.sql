-- Oxygen support in hours 0-5: 2 invasive ventilation (endotracheal or tracheostomy tube, or a set ventilator rate),
-- 1 mask, high-flow or noninvasive ventilation, 0 none, room air or nasal cannula.
create or replace table o2 as
select u.id,
       case when bool_or(d.dev in ('endotracheal tube', 'tracheostomy tube')) or max(v.setrr) is not null then 2
            when bool_or(d.dev in ('medium conc mask', 'face tent', 'aerosol-cool', 'venti mask', 'non-rebreather', 'bipap mask',
                                   'cpap mask', 'high flow neb', 'high flow nasal cannula', 'trach mask', 'oxymizer')) then 1
            else 0 end o2lvl
from u left join dev d using (id) left join vsum v using (id) group by u.id;

-- Patient sent from the ICU to the operating room in ICU hours 0-5 (procedureevents 225470, OR Sent).
create or replace table orsent as
select distinct u.id from u join {{icu/procedureevents}} op on op.stay_id = u.id::varchar
where op.itemid = '225470' and op.starttime::timestamp >= u.z and op.starttime::timestamp < u.z + interval '6 hours';

-- Vasopressor infusion running at any time in hours 0-5 (norepinephrine, epinephrine, dopamine, vasopressin, phenylephrine).
create or replace table vaso as
select distinct u.id from u join {{icu/inputevents}} ie on ie.stay_id = u.id::varchar
where ie.itemid in ('221906', '221289', '221662', '222315', '221749')
  and ie.starttime::timestamp < u.z + interval '6 hours' and ie.endtime::timestamp > u.z;

-- Last creatinine (50912), hemoglobin (51222), white cell count (51301) in the 24 h before ICU entry;
-- serum bicarbonate (50882) closest to ICU entry within -24 h to +6 h.
create or replace table labs as
with obs as (
  select u.id, dict.k, epoch(l.charttime::timestamp - u.z) / 60 t, try_cast(l.valuenum as double) v
  from {{hosp/labevents}} l
  join u on l.hadm_id = u.enc
  join (values ('cr', '50912', 0.1, 30), ('hb', '51222', 1, 25), ('wbc', '51301', 0.1, 250), ('bic', '50882', 2, 60)) dict(k, label, lo, hi)
    on l.itemid = dict.label
  where t >= -1440 and t < 360 and v between dict.lo and dict.hi),
at_time as (select id, k, t, median(v) v from obs group by id, k, t)
select id, arg_max(v, t) filter (where k = 'cr' and t < 0) cr, arg_max(v, t) filter (where k = 'hb' and t < 0) hb,
       arg_max(v, t) filter (where k = 'wbc' and t < 0) wbc, arg_min(v, abs(t)) filter (where k = 'bic') bic
from at_time group by id;

create or replace table features as
select u.*, v.* exclude (id), l.* exclude (id), o2.o2lvl,
       u.pacu or exists (select 1 from {{icu/procedureevents}} op
                         where op.stay_id = u.id::varchar and op.itemid = '225469'
                           and lower(coalesce(op.statusdescription, '')) not like '%rewrit%'
                           and op.starttime::timestamp between u.z - interval '1 hour' and u.z + interval '1 hour') direct,
       u.id in (select id from orsent) orsent,
       u.id in (select id from vaso) vaso,
       (upper(admission_type) = 'ELECTIVE')::int case_mix
from u left join vsum v using (id) left join later l using (id) left join o2 using (id);

create or replace table chronic as
select id,
       max(regexp_matches(code, '^(49[126]|j4[134])')::int) copd,
       max(regexp_matches(code, '^(585|n18)')::int) ckd,
       max(regexp_matches(code, '^(428|i50)')::int) chf
from (select u.id, lower(d.icd_code) code from u join {{hosp/diagnoses_icd}} d on u.enc = d.hadm_id)
group by id;

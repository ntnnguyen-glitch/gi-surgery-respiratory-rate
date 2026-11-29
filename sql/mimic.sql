-- MIMIC-IV v3.1: first adult ICU stay per patient, coded gastrointestinal operation on the ICU admission date.
create or replace table cohort0 as
select i.stay_id::bigint id, i.hadm_id enc, i.intime::timestamp z, i.outtime::timestamp e,
       date_diff('minute', z, e) dur,
       least(91, p.anchor_age::int + year(z) - p.anchor_year::int) age,
       p.gender sex, 1 site, h.hospital_expire_flag::int death,
       h.deathtime::timestamp between z and e as died_icu,
       epoch(h.deathtime::timestamp - z) / 60 death_min,
       i.first_careunit, h.admission_type,
       h.deathtime::timestamp <= z + interval '6 hours' as earlydeath
from {{icu/icustays}} i
join {{hosp/patients}} p using (subject_id)
join {{hosp/admissions}} h using (hadm_id)
where age >= 18
qualify row_number() over (partition by i.subject_id order by z, id) = 1;

-- Primary definition (gi): ICD-10-PCS resection 0DT or repair 0DQ, open or percutaneous endoscopic approach, stomach to rectum;
-- ICD-9-CM 43.5-43.9, 45.6-45.8, 46.71/46.73/46.75, 48.4-48.6, 48.71.
-- Expanded definition (gi_ext, sensitivity analysis): adds ICD-10-PCS excision 0DB with the same approaches and body parts,
-- excluding diagnostic excisions (seventh character X).
create or replace table ops as
select u.id,
       bool_or((d.icd_version = '10' and left(d.icd_code, 3) in ('0DT', '0DQ') and substr(d.icd_code, 5, 1) in ('0', '4')
                and regexp_matches(lower(d.long_title), 'stomach|intestine|colon|rectum|cecum|duodenum|jejunum|ileum|sigmoid'))
               or (d.icd_version = '9' and regexp_matches(d.icd_code, '^(43[5-9]|45[678]|467[135]|48[456]|4871)'))) gi,
       bool_or(d.icd_version = '10' and left(d.icd_code, 3) = '0DB' and substr(d.icd_code, 5, 1) in ('0', '4')
               and substr(d.icd_code, 7, 1) <> 'X'
               and regexp_matches(lower(d.long_title), 'stomach|intestine|colon|rectum|cecum|duodenum|jejunum|ileum|sigmoid')) excision
from cohort0 u
join {{hosp/procedures_icd}} op on op.hadm_id = u.enc and op.chartdate::date = u.z::date
join {{hosp/d_icd_procedures}} d using (icd_code, icd_version)
group by 1;

-- Care unit immediately before the ICU stay.
create or replace table origin as
select u.id, arg_max(tr.careunit, tr.intime::timestamp) prior_unit
from cohort0 u
join {{hosp/transfers}} tr on tr.hadm_id = u.enc and tr.intime::timestamp < u.z
 and tr.outtime::timestamp between u.z - interval '1 hour' and u.z + interval '1 hour'
where tr.careunit is not null
group by 1;

create or replace table u as
select u.*, ops.gi, (ops.gi or ops.excision) gi_ext, coalesce(prior_unit = 'PACU', false) pacu
from cohort0 u join ops using (id) left join origin using (id)
where ops.gi or ops.excision;

-- Bedside charting, ICU hours 0-24. 220277 SpO2, 220045 heart rate, 220210 respiratory rate, 224688 set ventilator rate,
-- 220052 arterial mean pressure, 220181 non-invasive mean pressure, 223835 FiO2, 226732 oxygen delivery device.
create or replace table ce0 as
select u.id, x.itemid, date_diff('minute', z, x.charttime::timestamp) t, try_cast(x.valuenum as double) v, x.value txt
from (select stay_id, itemid, charttime, valuenum, value, warning from {{icu/chartevents}}
      where itemid in ('220277', '220210', '220045', '224688', '220052', '220181', '223835', '226732')) x
join u on u.id = try_cast(x.stay_id as bigint)
where coalesce(x.warning, '0') <> '1'
  and x.charttime::timestamp between u.z and least(u.e, u.z + interval '24 hours');

create or replace table v0 as
select id, t,
       case itemid when '220277' then 'sat' when '220045' then 'hr' when '220210' then 'rr' when '224688' then 'rs'
                   when '220052' then 'art' when '220181' then 'cuff' when '223835' then 'fio2' end k,
       case when itemid = '223835' and v <= 1 then v * 100 else v end v
from ce0 where itemid <> '226732';

create or replace table dev as
select id, t, lower(txt) dev from ce0 where itemid = '226732' and t >= 0 and t < 360;

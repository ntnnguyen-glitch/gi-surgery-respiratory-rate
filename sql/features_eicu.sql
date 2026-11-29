-- Oxygen support in hours 0-5: 2 invasive ventilation (ventilator settings charted, ventilator or T-piece recorded as the
-- oxygen device, or the APACHE day-1 intubation or ventilation flag), 1 mask, high-flow or noninvasive ventilation, 0 otherwise.
create or replace table aps as
select patientunitstayid::bigint id, max(try_cast(intubated as int)) intubated, max(try_cast(vent as int)) vent
from {{apacheApsVar}} where patientunitstayid::bigint in (select id from u) group by 1;

create or replace table o2 as
select u.id,
       case when u.id in (select id from ventlab) or coalesce(a.intubated, 0) = 1 or coalesce(a.vent, 0) = 1
                 or bool_or(regexp_matches(coalesce(d.dev, ''), 'ventilator|^vent$|t-piece')) then 2
            when u.id in (select id from nivlab)
                 or bool_or(regexp_matches(coalesce(d.dev, ''), 'mask|non-rebreather|nrb|venturi|aerosol|face tent|hfnc|high flow|bipap|bi-pap|cpap|oxymask|oximask')) then 1
            else 0 end o2lvl
from u left join dev d using (id) left join aps a using (id) group by u.id, a.intubated, a.vent;

-- Vasopressor infusion started in hours 0-5.
create or replace table vaso as
select distinct u.id from u join {{infusionDrug}} x on u.id = x.patientunitstayid::bigint
where x.infusionoffset::int >= 0 and x.infusionoffset::int < 360
  and regexp_matches(lower(x.drugname), 'norepi|levophed|epinephrine|vasopressin|dopamine|phenylephrine|neosynephrine');

create or replace table labs as
with obs as (
  select u.id, dict.k, l.labresultoffset::int t, try_cast(l.labresult as double) v
  from {{lab}} l
  join u on l.patientunitstayid::bigint = u.id
  join (values ('cr', 'creatinine', 0.1, 30), ('hb', 'hgb', 1, 25), ('wbc', 'wbc x 1000', 0.1, 250), ('bic', 'bicarbonate', 2, 60)) dict(k, label, lo, hi)
    on lower(l.labname) = dict.label
  where t >= -1440 and t < 360 and v between dict.lo and dict.hi),
at_time as (select id, k, t, median(v) v from obs group by id, k, t)
select id, arg_max(v, t) filter (where k = 'cr' and t < 0) cr, arg_max(v, t) filter (where k = 'hb' and t < 0) hb,
       arg_max(v, t) filter (where k = 'wbc' and t < 0) wbc, arg_min(v, abs(t)) filter (where k = 'bic') bic
from at_time group by id;

create or replace table features as
select u.*, v.* exclude (id), l.* exclude (id), o2.o2lvl, true direct, false orsent,
       u.id in (select id from vaso) vaso,
       (coalesce(lower(apacheadmissiondx), '') like 'cancer%')::int case_mix
from u left join vsum v using (id) left join later l using (id) left join o2 using (id);

-- Chronic conditions: past history (present on ICU admission) or ICD-9 diagnoses recorded by ICU hour 6.
create or replace table chronic as
with dx as (
  select u.id, lower(replace(trim(k), '.', '')) code
  from u join {{diagnosis}} d on u.id = d.patientunitstayid::bigint
  cross join unnest(string_split(icd9code, ',')) as a(k)
  where d.diagnosisoffset::int <= 360),
dxf as (
  select id, max(regexp_matches(code, '^(49[126]|j4[134])')::int) copd, max(regexp_matches(code, '^(585|n18)')::int) ckd,
         max(regexp_matches(code, '^(428|i50)')::int) chf from dx group by id),
ph as (
  select u.id, max(regexp_matches(lower(pasthistorypath), '/pulmonary/copd/')::int) copd,
         max(regexp_matches(lower(pasthistorypath), '/renal insufficiency/|/renal failure/')::int) ckd,
         max(regexp_matches(lower(pasthistorypath), '/congestive heart failure/')::int) chf
  from u join {{pastHistory}} p on u.id = p.patientunitstayid::bigint group by u.id)
select u.id, greatest(coalesce(dxf.copd, 0), coalesce(ph.copd, 0)) copd, greatest(coalesce(dxf.ckd, 0), coalesce(ph.ckd, 0)) ckd,
       greatest(coalesce(dxf.chf, 0), coalesce(ph.chf, 0)) chf
from u left join dxf using (id) left join ph using (id);

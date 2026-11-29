-- eICU-CRD v2.0: first unit stay per patient, operative gastrointestinal admission diagnosis, admitted from the operating or recovery room.
create or replace table cohort0 as
select patientunitstayid::bigint id, hospitalid::int site, unitdischargeoffset::int dur,
       case when trim(age) = '> 89' then 91 else try_cast(age as int) end age,
       case gender when 'Female' then 'F' when 'Male' then 'M' end sex,
       case hospitaldischargestatus when 'Expired' then 1 when 'Alive' then 0 end death,
       case unitdischargestatus when 'Expired' then true when 'Alive' then false end died_icu,
       unittype, unitadmitsource, apacheadmissiondx,
       case when hospitaldischargestatus = 'Expired' then hospitaldischargeoffset::int end death_min,
       coalesce(hospitaldischargestatus = 'Expired' and hospitaldischargeoffset::int <= 360, false) earlydeath
from {{patient}}
where (try_cast(age as int) >= 18 or trim(age) = '> 89') and unitvisitnumber = '1'
  and nullif(trim(uniquepid), '') is not null
qualify row_number() over (partition by uniquepid order by hospitaldischargeyear, md5(patienthealthsystemstayid), id) = 1;

create or replace table ops as
select patientunitstayid::bigint id,
       bool_or(admitdxpath ilike '%|Operative|Diagnosis|Gastrointestinal|%'
               and regexp_matches(lower(admitdxpath),
                 'cancer-(colon/rectal|small intestinal|stomach)|gi obstruction, surgery|gi perforation/rupture, surgery|gi vascular ischemia, surgery')) gi0
from {{admissionDx}}
group by 1;

create or replace table u as
select u.*, true gi, true gi_ext from cohort0 u join ops using (id)
where gi0 and unitadmitsource in ('Operating Room', 'Recovery Room', 'PACU');

create or replace table period as
select u.id, observationoffset::int t, try_cast(heartrate as double) hr, try_cast(sao2 as double) sat,
       try_cast(respiration as double) rr, try_cast(systemicmean as double) art
from {{vitalPeriodic}} x join u on u.id = x.patientunitstayid::bigint
where t between 0 and least(u.dur, 1440);

create or replace table cuff as
select u.id, observationoffset::int t, 'cuff' k, try_cast(noninvasivemean as double) v
from {{vitalAperiodic}} x join u on u.id = x.patientunitstayid::bigint
where t between 0 and least(u.dur, 1440);

create or replace table rc as
select u.id, respchartoffset::int t, lower(trim(respchartvaluelabel)) lab, respchartvalue val
from {{respiratoryCharting}} x join u on u.id = x.patientunitstayid::bigint
where respchartoffset::int between 0 and least(u.dur, 1440);

create or replace table resp as
select id, t, case when lab in ('vent rate', 'adult con setting set rr') then 'rs' else 'fio2' end k,
       case when lab in ('vent rate', 'adult con setting set rr') then try_cast(val as double)
            when try_cast(val as double) <= 1 then 100 * try_cast(val as double) else try_cast(val as double) end v
from rc where lab in ('vent rate', 'adult con setting set rr', 'fio2', 'fio2 (%)', 'set fraction of inspired oxygen (fio2)');

-- Invasive ventilation documented in hours 0-5 (broad definition): ventilator settings in respiratory charting.
create or replace table ventlab as
select distinct id from rc
where t >= 0 and t < 360
  and lab in ('vent rate', 'adult con setting set rr', 'tidal volume (set)', 'adult con setting set vt', 'plateau pressure',
              'mechanical ventilator mode', 'ventilator support mode', 'set fraction of inspired oxygen (fio2)');

-- Noninvasive pressure support charted in hours 0-5.
create or replace table nivlab as
select distinct id from rc where t >= 0 and t < 360 and lab in ('peep/cpap', 'pressure support');

-- Oxygen delivery device, hours 0-5 (nursing and respiratory charting).
create or replace table dev as
select u.id, nursingchartoffset::int t, lower(trim(nursingchartvalue)) dev
from {{nurseCharting}} x join u on u.id = x.patientunitstayid::bigint
where nursingchartcelltypevalname = 'O2 Admin Device' and nursingchartoffset::int >= 0 and nursingchartoffset::int < 360
union all
select id, t, lower(trim(val)) dev from rc where lab = 'o2 device' and t >= 0 and t < 360;

create or replace table v0 as
select * from resp
union all select * from cuff
union all select id, t, k, v from (unpivot period on sat, rr, art, hr into name k value v);

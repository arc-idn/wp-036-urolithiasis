## ==========================================================================
## ARC1C - Urolitiasis / Batu Saluran Kemih dalam JKN Indonesia
## ENGINE: build on schema `reguler` (true 1% household sample -> unbiased trends
## + population rates). Case universe = N20 (batu ginjal/ureter), N21 (batu sal.
## kemih bawah), N23 (kolik renal tak spesifik), link N13 (uropati obstruktif).
## Cost field = FKL48 (biaya verifikasi / verified-paid). Disease-cost scope =
## FKRTL claims carrying the theme ICD in FKL15A/FKL16/FKL18/SDX (claim-level),
## so demand/supply report the SAME quantity. Weighted by PSTV15. dev/render in RMD.
## Field gotchas: bit64 for bigint counts; FKL15A clinical dx (not FKL17A);
## FKP15 FKTP dx; geo NA sanitize; reguler member = General-Pop denominator.
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
## Output folder: the analysis/ folder of this project (run from the project root, or from analysis/ itself).
OUT <- if (dir.exists("analysis")) "analysis" else "."
LOG <- file.path(OUT,"engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- SQL fragments (SWAP POINTS) -------------------------------------------
## Urolithiasis active set: N20 (calculus of kidney/ureter), N21 (calculus of
## lower urinary tract), N23 (unspecified renal colic). N13 (obstructive uropathy)
## is the obstruction COMPLICATION; included in the case universe but flagged.
## 3-char on primary dx, 4-char-prefix on SDX.
nc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '^N2[013]' OR upper(left(trim(%s),3))='N13' THEN upper(left(trim(%s),3)) END", col, col, col)
URO_DX_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from 'N(2[013]|13)'))",
                        nc('"FKL15A"'), nc('"FKL17A"'), nc('"FKL16"'), nc('"FKL18"'))
## STONE-only (excludes N13) boolean for the active stone case-def
STONE_BOOL <- "(upper(\"FKL15A\") ~ '^N2[013]' OR upper(\"FKL16\") ~ '^N2[013]' OR upper(\"FKL17A\") ~ '^N2[013]' OR upper(\"FKL18\") ~ '^N2[013]' OR upper(\"SDX\") ~ '(^|[^A-Z])N2[013]')"
## Obstruction (N13) - complication marker
N13_BOOL   <- "(upper(\"FKL15A\") ~ '^N13' OR upper(\"FKL16\") ~ '^N13' OR upper(\"SDX\") ~ '(^|[^A-Z])N13')"
## Full case-def: stone OR obstruction-coded-with-stone-context (we restrict the
## cohort scan to stone OR N13; N13-only patients are flagged but kept as the
## obstruction tail of the stone-disease universe).
URO_DX_BOOL <- sprintf("(%s OR %s)", STONE_BOOL, N13_BOOL)
## disease-cost SCOPE: a claim "of the urolithiasis disease" = it carries a uro ICD
## in any dx field/SDX. This is the consistent claim-level scope (NOT "all claims
## of stone patients"). Used for ALL financing so demand/supply match.
URO_CLAIM_SCOPE <- URO_DX_BOOL

## --- INTERVENTION / MODALITY from INA-CBG (FKL19A). Verified against the live
## CBG taxonomy: ESWL = 'EXTRACORPOREAL SHOCKWAVE LITHOTRIPSY'; URS/endoscopic =
## 'TRANSURETRA' or 'ENDOSKOPI PADA SALURAN KEMIH'; upper-tract / open / PCNL =
## 'SALURAN URIN ATAS' procedure; the rest = conservative/medical/imaging.
ESWL_CBG <- "(upper(\"FKL19A\") ~ 'LITHOTRIPSY|ESWL')"
URS_CBG  <- "(upper(\"FKL19A\") ~ 'TRANSURETRA' OR upper(\"FKL19A\") ~ 'ENDOSKOPI PADA SALURAN KEMIH' OR upper(\"FKL19A\") ~ 'ENDOSKOPI.*KEMIH')"
OPEN_CBG <- "(upper(\"FKL19A\") ~ 'SALURAN URIN ATAS')"
PROC_ANY <- sprintf("(%s OR %s OR %s)", ESWL_CBG, URS_CBG, OPEN_CBG)
INTERVENTION <- sprintf("CASE
   WHEN %s THEN 'ESWL (litotripsi non-invasif)'
   WHEN %s THEN 'Endoskopik/URS (transuretra)'
   WHEN %s THEN 'Bedah saluran atas (PCNL/terbuka)'
   ELSE 'Konservatif/medikamentosa/diagnostik' END", ESWL_CBG, URS_CBG, OPEN_CBG)

## stone-site subgroup from the 3-char code (severity/anatomy rank)
grank <- function(code) sprintf("CASE WHEN %1$s='N20' THEN 1 WHEN %1$s='N21' THEN 2 WHEN %1$s='N23' THEN 3 WHEN %1$s='N13' THEN 4 ELSE 9 END", code)
RANK_LAB <- c("Batu ginjal/ureter (N20)","Batu saluran kemih bawah (N21)","Kolik renal tak spesifik (N23)","Uropati obstruktif (N13)","Lainnya")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=4, RANK_LAB[r], "Lainnya")

## detailed 4-char stone site label (N20.0 kidney, N20.1 ureter, N20.2 both, N21.0 bladder, N21.1 urethra)
SITE4 <- "CASE
   WHEN upper(left(trim(\"FKL16\"),4))='N200' THEN 'Batu ginjal (N20.0)'
   WHEN upper(left(trim(\"FKL16\"),4))='N201' THEN 'Batu ureter (N20.1)'
   WHEN upper(left(trim(\"FKL16\"),4))='N202' THEN 'Batu ginjal+ureter (N20.2)'
   WHEN upper(left(trim(\"FKL16\"),4))='N209' THEN 'Batu sal. kemih atas tak spesifik (N20.9)'
   WHEN upper(left(trim(\"FKL16\"),4))='N210' THEN 'Batu kandung kemih (N21.0)'
   WHEN upper(left(trim(\"FKL16\"),4))='N211' THEN 'Batu uretra (N21.1)'
   WHEN upper(left(trim(\"FKL16\"),4))='N218' THEN 'Batu sal. kemih bawah lain (N21.8)'
   WHEN upper(left(trim(\"FKL16\"),4))='N219' THEN 'Batu sal. kemih bawah tak spesifik (N21.9)'
   WHEN upper(left(trim(\"FKL16\"),3))='N23'  THEN 'Kolik renal tak spesifik (N23)'
   WHEN upper(left(trim(\"FKL16\"),3))='N13'  THEN 'Uropati obstruktif (N13)'
   ELSE NULL END"

## visit typology
VTYPE <- sprintf("CASE
   WHEN %s THEN 'ESWL (litotripsi)'
   WHEN %s THEN 'Endoskopik/URS'
   WHEN %s THEN 'Bedah saluran atas'
   WHEN \"FKL10\"=2 THEN 'Rawat inap batu (non-prosedur)'
   ELSE 'Rawat jalan batu (medis/diagnostik)' END", ESWL_CBG, URS_CBG, OPEN_CBG)
URO_STRICT <- URO_DX_BOOL

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")
## climate zone (lowland-hot/dry vs highland/cooler) - honest proxy for the
## heat/dehydration "stone belt" hypothesis. Indonesia is uniformly tropical; the
## modest gradient = lowland hot provinces vs cooler highland/eastern. Coarse, labelled.
clim_lu <- tibble::tribble(~prov,~zona_iklim,
 11,"Pesisir panas",12,"Pesisir panas",13,"Pesisir panas",14,"Pesisir panas (kering)",15,"Pesisir panas",
 16,"Pesisir panas",17,"Pesisir panas",18,"Pesisir panas",19,"Kepulauan panas",21,"Kepulauan panas",
 31,"Metropolitan panas",32,"Dataran campuran",33,"Dataran campuran",34,"Dataran sejuk",35,"Dataran campuran",36,"Dataran campuran",
 51,"Pesisir panas",52,"Kering/semi-arid",53,"Kering/semi-arid",
 61,"Dataran lembap",62,"Dataran lembap",63,"Dataran lembap",64,"Dataran lembap",65,"Dataran lembap",
 71,"Pesisir panas",72,"Pesisir panas",73,"Pesisir panas",74,"Pesisir panas",75,"Pesisir panas",76,"Pesisir panas",
 81,"Kepulauan panas",82,"Kepulauan panas",91,"Kepulauan panas",94,"Campuran (dataran tinggi)",95,"Kepulauan panas",
 96,"Pesisir panas",97,"Campuran (dataran tinggi)",98,"Dataran tinggi sejuk")

## ===========================================================================
## Define case pids: scan reguler.fkrtl once, materialize the uro visit universe.
## ===========================================================================
lg("define case pids (reguler.fkrtl scan)")
ex("DROP TABLE IF EXISTS uropid")
ex(sprintf("CREATE TEMP TABLE uropid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s", URO_DX_BOOL))
ex("CREATE INDEX ON uropid(pid)"); ex("ANALYZE uropid")
ncase <- as.numeric(q("SELECT count(*) n FROM uropid")$n); lg("case pids:", ncase)

lg("materialize urortl (all fkrtl claims of cases)")
ex("DROP TABLE IF EXISTS urortl")
ex("CREATE TEMP TABLE urortl AS SELECT f.* FROM reguler.fkrtl f JOIN uropid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON urortl((\"PSTV01\"::bigint))"); ex("ANALYZE urortl")

## discover FKTP partitions for reguler (7)
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
## FKTP uro case rows (FKP15 dx N20/21/23/13) for case pids
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr, 'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) code, 'FKTP: layanan primer' vtype, 'Konservatif/medikamentosa/diagnostik' intervention,
    true uro_strict, false eswl, false urs, false open_s, false proc_any, NULL::text site4
  FROM reguler.%s ftp JOIN uropid up ON (ftp.\"PSTV01\"::bigint)::text=up.pid
  WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND (upper(left(trim(\"FKP15\"),3)) ~ '^N2[013]' OR upper(left(trim(\"FKP15\"),3))='N13')", fktp_tabs), collapse="\n  UNION ALL\n  ")

lg("build temp mh")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, 'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
    %s code, %s vtype, %s intervention, %s uro_strict, %s eswl, %s urs, %s open_s, %s proc_any, %s site4
  FROM urortl WHERE %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  URO_DX_FKRTL, VTYPE, INTERVENTION, URO_STRICT, ESWL_CBG, URS_CBG, OPEN_CBG, PROC_ANY, SITE4,
  URO_CLAIM_SCOPE, fktp_union, grank("code")))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", as.numeric(nmh$n), " distinct pid:", as.numeric(nmh$p))  # bigint counts must be converted before printing
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

## ---- CANONICAL per-patient weight (ONE weight per unique patient) -----------
## Prevalence/incidence must weight each unique patient ONCE. The claim-row
## PSTV15 can differ across a patient's member-history; taking max(w) per pid,yr
## from the claim rows over-counts (~10% inflation). Resolve the canonical weight
## via DISTINCT ON pid member-join (latest member_year), falling back to the
## patient's claim-row weight only when absent from reguler.member.
lg("uwt canonical per-patient weight (DISTINCT ON pid member-join)")
ex("DROP TABLE IF EXISTS memw")
ex("CREATE TEMP TABLE memw AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text)
   (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("CREATE INDEX ON memw(pid)"); ex("ANALYZE memw")
ex("DROP TABLE IF EXISTS uwt")
ex("CREATE TEMP TABLE uwt AS
   SELECT p.pid, COALESCE(m.w, c.w) w
   FROM mhpid p
   LEFT JOIN memw m USING(pid)
   LEFT JOIN (SELECT pid, max(w) w FROM mh GROUP BY pid) c USING(pid)")
ex("CREATE INDEX ON uwt(pid)"); ex("ANALYZE uwt")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien urolitiasis = >=1 klaim FKRTL dengan kode N20/N21/N23 (batu) atau N13 (uropati obstruktif) di FKL15A/16/17A/18/SDX; FKTP: FKP15 N20/21/23/13. Diagnosis klinis di FKL15A (bukan FKL17A).",
  cost_def="Biaya = FKL48 (biaya verifikasi / dibayar). Cakupan biaya penyakit = klaim FKRTL ber-kode urolitiasis (FKL15A/16/18/SDX), level-klaim, agar demand & supply melaporkan kuantitas yang SAMA. miliar = FKL48*PSTV15/1e9.",
  modality_def="Modalitas intervensi dari INA-CBG (FKL19A): ESWL (litotripsi), Endoskopik/URS (transuretra), Bedah saluran atas (PCNL/terbuka), Konservatif/medikamentosa.",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh WHERE %s) uro_dx_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE proc_any) proc_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_uro_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort",
  "uro_strict AND src='FKRTL' AND code IS NOT NULL"))

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT mh.pid, max(uwt.w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  count(*) FILTER (WHERE eswl) n_eswl, count(*) FILTER (WHERE urs) n_urs,
  count(*) FILTER (WHERE open_s) n_open, count(*) FILTER (WHERE proc_any) n_proc,
  bool_or(eswl) any_eswl, bool_or(urs) any_urs, bool_or(open_s) any_open, bool_or(proc_any) any_proc,
  bool_or(grank=4) any_n13,
  count(DISTINCT yr) FILTER (WHERE code IS NOT NULL OR proc_any) n_active_years,
  sum(cost) total_cost, sum(cost) FILTER (WHERE proc_any) proc_cost, min(grank) primary_rank
  FROM mh JOIN uwt USING(pid) GROUP BY mh.pid")
lg("patients:", nrow(pt))
pt <- pt |> mutate(across(c(any_eswl,any_urs,any_open,any_proc,any_n13), ~coalesce(.x, FALSE)),
  across(c(n_eswl,n_urs,n_open,n_proc), ~coalesce(.x,0L)))
## defuse integer64 from count(DISTINCT yr) before logical/median ops
pt$n_active_years <- as.numeric(pt$n_active_years)
pt$total_cost <- as.numeric(pt$total_cost); pt$proc_cost <- as.numeric(pt$proc_cost)
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,17,39,59,Inf),labels=c("<18","18-39","40-59",">=60")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  ## intervention modality at patient level (most-invasive wins for the headline mix)
  modality=case_when(any_open~"Bedah saluran atas (PCNL/terbuka)", any_urs~"Endoskopik/URS",
                     any_eswl~"ESWL (litotripsi)", TRUE~"Konservatif/medikamentosa"),
  ## recurrence proxy: >=2 distinct years with an active stone/procedure claim
  recurrent=n_active_years>=2,
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0)
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
lg("A prev/inc/geo")
## prevalence: ONE canonical weight per unique patient per year (member-join uwt),
## NOT max claim-row weight per pid,yr (which over-counts ~10%).
A$prev_year <- q("WITH vr AS (SELECT m.pid, m.yr, min(m.grank) grank FROM mh m GROUP BY m.pid, m.yr)
  SELECT vr.yr, vr.grank, count(*) raw_pts, round(sum(u.w)) wt_pts
  FROM vr JOIN uwt u USING(pid) GROUP BY vr.yr,vr.grank ORDER BY vr.yr,vr.grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
lg("prev 2024 (member-join, case-restricted): raw=",
   as.numeric(A$prev_year_total$raw_pts[A$prev_year_total$yr==2024]),   # bigint count converted before printing
   " wt=", as.numeric(A$prev_year_total$wt_pts[A$prev_year_total$yr==2024]))
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
## procedure (intervention) prevalent & sessions per year
A$proc_year <- q("SELECT yr, count(*) FILTER (WHERE eswl) raw_eswl, count(*) FILTER (WHERE urs) raw_urs,
  count(*) FILTER (WHERE open_s) raw_open, count(*) FILTER (WHERE proc_any) raw_proc,
  round(sum(w) FILTER (WHERE proc_any)) wt_proc, count(DISTINCT pid) FILTER (WHERE proc_any) raw_pts
  FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr")
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))
## stable cohort (debias accrual)
A$stable_prev <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid),
  st AS (SELECT pid FROM fl WHERE fy<=2016 AND ly>=2023),
  py AS (SELECT DISTINCT m.pid,m.yr FROM mh m JOIN st USING(pid))
  SELECT py.yr, count(*) raw_pts, round(sum(u.w)) wt_pts
  FROM py JOIN uwt u USING(pid) GROUP BY py.yr ORDER BY py.yr")
A$stable_n <- as.numeric(q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid)
  SELECT count(*) n FROM fl WHERE fy<=2016 AND ly>=2023")$n)

## ---- STONE SITE distribution + INTERVENTION modality -----------------------
lg("site + modality")
## per-patient detailed site (most-specific recorded N20/N21 4-char)
A$site_dist <- q("WITH s AS (
  SELECT (\"PSTV01\"::bigint)::text pid, max(\"PSTV15\") w,
    (array_agg(upper(left(trim(\"FKL16\"),4)) ORDER BY (CASE WHEN upper(left(trim(\"FKL16\"),4)) ~ 'N(20|21)[0-2]' THEN 0 ELSE 1 END)))[1] s4
  FROM urortl WHERE year BETWEEN 2015 AND 2024 AND (upper(left(trim(\"FKL16\"),3)) ~ '^N2[013]' OR upper(left(trim(\"FKL16\"),3))='N13') GROUP BY 1)
  SELECT CASE
     WHEN s4='N200' THEN 'Batu ginjal (N20.0)' WHEN s4='N201' THEN 'Batu ureter (N20.1)'
     WHEN s4='N202' THEN 'Batu ginjal+ureter (N20.2)' WHEN s4='N209' THEN 'Batu sal. atas tak spesifik (N20.9)'
     WHEN s4='N210' THEN 'Batu kandung kemih (N21.0)' WHEN s4='N211' THEN 'Batu uretra (N21.1)'
     WHEN left(s4,3)='N21' THEN 'Batu sal. bawah lain (N21.x)'
     WHEN left(s4,3)='N23' THEN 'Kolik renal tak spesifik (N23)'
     WHEN left(s4,3)='N13' THEN 'Uropati obstruktif (N13)'
     ELSE 'Tak terklasifikasi' END site, count(*) raw_pts, round(sum(w)) wt_pts
  FROM s GROUP BY 1 ORDER BY raw_pts DESC")
A$site_dist <- A$site_dist |> mutate(pct=round(100*raw_pts/sum(raw_pts),1))
A$modality <- pt |> filter(any_proc | TRUE) |> count(modality,wt=w,name="wt_pts") |>
  left_join(count(pt,modality,name="raw_pts"),by="modality") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$modality_proc <- pt |> filter(any_proc) |> count(modality,wt=w,name="wt_pts") |>
  left_join(count(filter(pt,any_proc),modality,name="raw_pts"),by="modality") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
## proportion of stone patients who ever received any procedure
A$proc_share <- pt |> summarise(n_pts=n(), wt_pts=round(sum(w)),
  proc_pts=sum(any_proc), wt_proc=round(sum(w[any_proc])),
  pct_proc=round(100*mean(any_proc),1))
## recurrence
A$recurrence <- data.frame(n_pts=nrow(pt), recurrent=sum(pt$recurrent),
  wt_rec=round(sum(pt$w[pt$recurrent])),
  pct_recurrent=round(100*mean(pt$recurrent),1),
  median_active_years=as.numeric(median(pt$n_active_years)),
  max_active_years=as.numeric(max(pt$n_active_years)))
A$recurrence_dist <- pt |> mutate(band=cut(n_active_years,c(-Inf,1,2,3,Inf),labels=c("1 tahun aktif","2 tahun","3 tahun","4+ tahun"))) |>
  count(band, wt=w, name="wt_pts") |> left_join(count(pt,band=cut(n_active_years,c(-Inf,1,2,3,Inf),labels=c("1 tahun aktif","2 tahun","3 tahun","4+ tahun")),name="raw_pts"),by="band") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1))
## obstruction (N13) tail
A$obstruction <- pt |> summarise(n_pts=n(), n13_pts=sum(any_n13), wt_n13=round(sum(w[any_n13])),
  pct_n13=round(100*mean(any_n13),1))

## ---- PILLAR B: FKTP ---------------------------------------------------------
lg("B FKTP")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM mh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND uro_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND uro_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))
## intervention by hospital class (which RS class does ESWL/URS)
A$proc_by_class <- q("SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
   count(*) FILTER(WHERE eswl) n_eswl, count(*) FILTER(WHERE urs) n_urs, count(*) FILTER(WHERE open_s) n_open
   FROM mh WHERE src='FKRTL' AND proc_any GROUP BY 1 ORDER BY (count(*) FILTER(WHERE proc_any)) DESC")

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM urortl WHERE year BETWEEN 2015 AND 2024 GROUP BY yr ORDER BY yr")
A$referrer_type <- q("SELECT \"FKL28\"::int code, count(*) raw FROM urortl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC") |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM urortl WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98")

## ---- PILLAR E: member <-> facility geography -------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL GROUP BY 1 HAVING count(*)>=50")

## ---- PILLAR F: process / outcome / mortality -------------------------------
lg("F outcome/mortality")
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear,wt=w,name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear")
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct=round(100*sum(!is.na(pt$dyear))/nrow(pt),2))
A$cfr_inp <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct FROM mh WHERE lvl='fkrtl_inp' AND uro_strict")
## obstruction / sepsis-complication proxy: N13 admits + inpatient LOS
A$n13_inp <- q("SELECT count(*) n_inp_n13, round(avg((dis-d))::numeric,1) mean_los
  FROM mh WHERE lvl='fkrtl_inp' AND grank=4 AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365")

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
lg("G comorbidity")
N_URO <- nrow(pt); A$n_uro_pts <- N_URO
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s dm, %s ht, %s gout, %s uti, %s ckd, %s obesity, %s hyperpara, %s ihd
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM urortl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN mhpid p USING (pid)",
   cmd('E1[0-4]'),cmd('I1[0-5]'),cmd('M10'),cmd('N3[09]'),cmd('N1[789]'),cmd('E6[56]'),cmd('E21'),cmd('I2[0-5]'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, dm="Diabetes (E10-14)", ht="Hipertensi (I10-15)",
    gout="Gout/asam urat (M10)", uti="ISK (N30/N39)", ckd="Penyakit Ginjal Kronik (N17-19)",
    obesity="Obesitas (E65-66)", hyperpara="Hiperparatiroid (E21)", ihd="Penyakit Jantung Iskemik (I20-25)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_URO,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
## A term with NULL fields on every claim of a patient is "no diagnosis" (0), not NULL: a NULL sum used to fall into the ELSE branch, "3+" (fixed in edition 3).
A$comorbid_count <- q("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   coalesce(max((f.\"FKL15A\" ~ '^E1[0-4]' OR f.\"SDX\" ~ '(^|[^A-Z])E1[0-4]')::int),0)+
   coalesce(max((f.\"FKL15A\" ~ '^I1[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I1[0-5]')::int),0)+
   coalesce(max((f.\"FKL15A\" ~ '^M10' OR f.\"SDX\" ~ '(^|[^A-Z])M10')::int),0)+
   coalesce(max((f.\"FKL15A\" ~ '^N1[789]' OR f.\"SDX\" ~ '(^|[^A-Z])N1[789]')::int),0)+
   coalesce(max((f.\"FKL15A\" ~ '^N3[09]' OR f.\"SDX\" ~ '(^|[^A-Z])N3[09]')::int),0) ncc
  FROM urortl f JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1") |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))

## ---- PILLAR H: economics (FKL48 verified-paid) -----------------------------
lg("H economics (FKL48)")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
## intervention cost trend (procedure cost) vs all-uro cost
A$proc_cost_year <- q("SELECT yr, round(sum(cost*w) FILTER(WHERE proc_any)/1e9,1) proc_bil,
  round(sum(cost*w)/1e9,1) all_uro_bil, count(*) FILTER(WHERE proc_any) n_proc_claims
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_setting <- q("SELECT CASE WHEN eswl THEN 'ESWL (litotripsi)' WHEN urs THEN 'Endoskopik/URS'
   WHEN open_s THEN 'Bedah saluran atas' WHEN lvl='fkrtl_inp' THEN 'Rawat inap batu (non-prosedur)'
   ELSE 'Rawat jalan batu (medis/diagnostik)' END kategori,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' AND cost IS NOT NULL GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
## per procedure cost (ESWL vs URS vs open per-claim)
A$proc_unit_cost <- q("SELECT CASE WHEN eswl THEN 'ESWL (litotripsi)' WHEN urs THEN 'Endoskopik/URS'
   WHEN open_s THEN 'Bedah saluran atas' END modalitas,
   count(*) n_claims, round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost,
   round(sum(cost*w)/1e9,2) total_bil_idr
   FROM mh WHERE src='FKRTL' AND proc_any AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
## Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
A$proc_cost_total_bil <- round(sum(pt$proc_cost*pt$w,na.rm=TRUE)/1e9,1)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop) ====
## ===========================================================================
lg("Table 1 + General Pop genm")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18-39' WHEN age<60 THEN '40-59' ELSE '>=60' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
o  <- col_long(pt,TRUE)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp),TRUE)  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop ==========================
## ===========================================================================
lg("I equity")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, uro_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  left_join(clim_lu, by="prov") |>
  mutate(zona_iklim=coalesce(zona_iklim,"Tak diketahui"),
         rate_per100k=round(uro_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
uro_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="uro_wt")
A$ses_gradient <- uro_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(uro_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
## procedure served-rate by segment (the high-cost service - equity matters)
proc_seg <- pt |> filter(seg %in% 1:5, any_proc) |> count(seg, wt=w, name="proc_wt")
A$ses_gradient_proc <- proc_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per100k=round(proc_wt/genpop_wt*1e5,1)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(uro_wt=sum(uro_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per100k=round(uro_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
## climate-zone served-rate (the heat/dehydration overlay, honestly framed)
A$served_rate_climate <- A$served_rate_prov |> group_by(zona_iklim) |>
  summarise(uro_wt=sum(uro_wt), genpop_wt=sum(genpop_wt), n_prov=n(), .groups="drop") |>
  mutate(rate_per100k=round(uro_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
## sex gradient served-rate (urolithiasis male-predominant - verify in served pop)
gp_sex <- q("SELECT sex, round(sum(w)) wt FROM genm WHERE sex IN (1,2) GROUP BY sex")
uro_sex <- pt |> filter(sex %in% 1:2) |> count(sex, wt=w, name="uro_wt")
A$served_rate_sex <- uro_sex |> left_join(gp_sex |> select(sex, genpop_wt=wt), by="sex") |>
  mutate(sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan"),
         rate_per100k=round(uro_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
## age gradient served-rate
gp_age <- q("SELECT CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18-39' WHEN age<60 THEN '40-59' ELSE '>=60' END ak, round(sum(w)) wt FROM genm WHERE age BETWEEN 0 AND 110 GROUP BY 1")
uro_age <- pt |> filter(!is.na(age_kat)) |> count(ak=as.character(age_kat), wt=w, name="uro_wt")
A$served_rate_age <- uro_age |> left_join(gp_age, by="ak") |>
  mutate(rate_per100k=round(uro_wt/wt*1e5,0)) |>
  mutate(ak=factor(ak,levels=c("<18","18-39","40-59",">=60"))) |> arrange(ak)

## ---- save A$pt LAST (after island col + all derived cols) ------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"uro_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$strata_patient); print(A$modality)
cat("prevalent 2024:\n"); print(A$prev_year_total[A$prev_year_total$yr==2024,])
cat("cost/year (FKL48 miliar):\n"); print(A$cost_year)
cat("total uro cost (miliar):", A$cost_total_bil, " procedure cost (miliar):", A$proc_cost_total_bil, "\n")
print(A$proc_share); print(A$recurrence); print(head(A$served_rate_climate))
cat("DONE\n")

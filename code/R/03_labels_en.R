# NCD-X-02: English display labels. Needs A and pt (R/01_bundle.R, R/02_corrections.R).
# The engine carries Indonesian category labels. Only the displayed text of category columns is recoded; numbers, variable
# names and structure are unchanged (labels only; grouping and weights are not touched). The segment columns seg_lab (pt) and
# segmen (A$ses_gradient, A$ses_gradient_proc) keep their canonical Indonesian names, because the Concentration Index method
# (R/arc_equity.R) recognises only those; the report shows them through seg_en().
EN_LAB <- c(
  # diagnostic groups
  "Batu ginjal/ureter (N20)" = "Kidney/ureteric stone (N20)",
  "Batu saluran kemih bawah (N21)" = "Lower urinary tract stone (N21)",
  "Kolik renal tak spesifik (N23)" = "Unspecified renal colic (N23)",
  "Uropati obstruktif (N13)" = "Obstructive uropathy (N13)",
  "Lainnya" = "Other", "Tidak diketahui" = "Unknown", "Tak diketahui" = "Unknown", "Tak terklasifikasi" = "Unclassified",
  # service levels, setting, ownership, hospital class, referrer
  "FKTP (Primer)" = "FKTP (Primary)", "FKRTL Rawat Jalan" = "FKRTL Outpatient", "FKRTL Rawat Inap" = "FKRTL Inpatient",
  "Rawat Jalan (RJTL)" = "Outpatient (RJTL)", "Rawat Inap (RITL)" = "Inpatient (RITL)",
  "FKRTL saja" = "FKRTL only", "Publik" = "Public", "Swasta" = "Private",
  "RS Kelas A" = "Hospital class A", "RS Kelas B" = "Hospital class B", "RS Kelas C" = "Hospital class C",
  "RS Kelas D" = "Hospital class D", "RS Khusus/Lain" = "Special/other hospital",
  "Rumah Sakit" = "Hospital", "Puskesmas" = "Puskesmas (community health centre)", "Klinik Pratama" = "Primary clinic",
  "Dokter Umum" = "General practitioner", "Klinik Utama" = "Main clinic", "Apotik" = "Pharmacy", "Laboratorium" = "Laboratory",
  "Pemerintah" = "Government",
  # modality and cost categories
  "Konservatif/medikamentosa" = "Conservative/medical management", "Endoskopik/URS" = "Endoscopic/URS",
  "Bedah saluran atas (PCNL/terbuka)" = "Upper tract surgery (PCNL/open)", "Bedah saluran atas" = "Upper tract surgery",
  "ESWL (litotripsi)" = "ESWL (lithotripsy)",
  "Rawat inap batu (non-prosedur)" = "Stone inpatient stay (non-procedure)",
  "Rawat jalan batu (medis/diagnostik)" = "Stone outpatient visit (medical/diagnostic)",
  # stone location
  "Batu ginjal (N20.0)" = "Kidney stone (N20.0)", "Batu ureter (N20.1)" = "Ureteric stone (N20.1)",
  "Batu ginjal+ureter (N20.2)" = "Kidney and ureter stone (N20.2)",
  "Batu sal. atas tak spesifik (N20.9)" = "Unspecified upper tract stone (N20.9)",
  "Batu kandung kemih (N21.0)" = "Bladder stone (N21.0)", "Batu uretra (N21.1)" = "Urethral stone (N21.1)",
  "Batu sal. bawah lain (N21.x)" = "Other lower tract stone (N21.x)",
  # recurrence bands
  "1 tahun aktif" = "1 active year", "2 tahun" = "2 years", "3 tahun" = "3 years", "4+ tahun" = "4+ years",
  # comorbidities
  "Hipertensi (I10-15)" = "Hypertension (I10-15)", "ISK (N30/N39)" = "Urinary tract infection (N30/N39)",
  "Diabetes (E10-14)" = "Diabetes (E10-14)", "Penyakit Ginjal Kronik (N17-19)" = "Chronic kidney disease (N17-19)",
  "Penyakit Jantung Iskemik (I20-25)" = "Ischaemic heart disease (I20-25)", "Gout/asam urat (M10)" = "Gout/uric acid (M10)",
  "Obesitas (E65-66)" = "Obesity (E65-66)", "Hiperparatiroid (E21)" = "Hyperparathyroidism (E21)",
  # Table 1 headings and levels
  "Jenis Kelamin" = "Sex", "Kelompok Usia" = "Age group", "Segmentasi (Membership)" = "Membership segment",
  "Kelas Rawat" = "Ward class", "Pulau" = "Island", "Kelompok Diagnostik" = "Diagnostic group",
  "Laki-laki" = "Male", "Perempuan" = "Female", "Kelas I" = "Class I", "Kelas II" = "Class II", "Kelas III" = "Class III",
  "Jawa" = "Java", "Sumatera" = "Sumatra", "Bukan Pekerja" = "Non-worker", "PBPU (Mandiri)" = "PBPU (self-paying)",
  "PBI (disubsidi)" = "PBI (subsidised)", "PBI (Disubsidi)" = "PBI (subsidised)",
  # climate zones (coarse proxy of the engine)
  "Pesisir panas" = "Hot coastal", "Pesisir panas (kering)" = "Hot coastal (dry)", "Kepulauan panas" = "Hot islands",
  "Metropolitan panas" = "Hot metropolitan", "Dataran campuran" = "Mixed lowland", "Dataran lembap" = "Humid lowland",
  "Dataran sejuk" = "Cool plain", "Dataran tinggi sejuk" = "Cool highland", "Kering/semi-arid" = "Dry/semi-arid",
  "Campuran (dataran tinggi)" = "Mixed (highland)",
  # INA-CBG groups (official Indonesian names; severity RINGAN = minor, SEDANG = moderate); numeric codes are pre-2017 groups
  "PROSEDUR PADA URETRA DAN TRANSURETRA RINGAN" = "PROCEDURE ON URETHRA AND TRANSURETHRAL, MINOR",
  "PROSEDUR PADA URETRA DAN TRANSURETRA SEDANG" = "PROCEDURE ON URETHRA AND TRANSURETHRAL, MODERATE",
  "EXTRACORPOREAL SHOCKWAVE LITHOTRIPSY (ESWL) PADA SALURAN KEMIH" = "EXTRACORPOREAL SHOCKWAVE LITHOTRIPSY (ESWL) OF THE URINARY TRACT",
  "PROSEDUR SALURAN URIN ATAS RINGAN" = "PROCEDURE ON UPPER URINARY TRACT, MINOR",
  "PROSEDUR SALURAN URIN ATAS SEDANG" = "PROCEDURE ON UPPER URINARY TRACT, MODERATE",
  "BATU URIN RINGAN" = "URINARY STONE, MINOR", "BATU URIN SEDANG" = "URINARY STONE, MODERATE",
  "PENYAKIT KRONIS KECIL LAIN-LAIN" = "OTHER MINOR CHRONIC DISEASE", "PROSEDUR ULTRASOUND LAIN-LAIN" = "OTHER ULTRASOUND PROCEDURE",
  "CT SCAN LAIN-LAIN" = "OTHER CT SCAN",
  "PROSEDUR KANDUNG KEMIH DAN SALURAN URIN BAWAH RINGAN" = "PROCEDURE ON BLADDER AND LOWER URINARY TRACT, MINOR",
  "PENGANGKATAN PROSTAT MELALUI URETRA SEDANG" = "PROSTATE REMOVAL VIA URETHRA, MODERATE",
  "SALURAN KEMIH AKUT" = "ACUTE URINARY TRACT CONDITION",
  "599" = "599 (pre-2017 numeric group)", "631" = "631 (pre-2017 numeric group)"
)
SEG_EN <- c("Bukan Pekerja" = "Non-worker", "PBPU (Mandiri)" = "PBPU (self-paying)", "PBI APBN" = "PBI APBN", "PBI APBD" = "PBI APBD", "PPU" = "PPU")
seg_en <- function(x) { x <- as.character(x); i <- x %in% names(SEG_EN); x[i] <- unname(SEG_EN[x[i]]); x }
KEEP_CANONICAL <- c("seg_lab", "segmen", "pid", "lvl", "code")
.relab <- function(x) {
  if (is.factor(x)) {
    lv <- levels(x); hit <- lv %in% names(EN_LAB)
    if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }
    x
  } else if (is.character(x)) {
    hit <- !is.na(x) & x %in% names(EN_LAB)
    if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]])
    x
  } else {
    x
  }
}
.relab_df <- function(d) {
  if (is.data.frame(d)) for (cn in setdiff(names(d), KEEP_CANONICAL)) d[[cn]] <- .relab(d[[cn]])
  d
}
A <- lapply(A, .relab_df)
A$pt <- .relab_df(A$pt)
pt <- A$pt

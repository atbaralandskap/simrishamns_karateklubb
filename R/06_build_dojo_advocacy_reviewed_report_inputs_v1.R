suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tibble)
  library(stringr)
})

dir.create(file.path("data", "features"), recursive = TRUE, showWarnings = FALSE)

metrics_path <- file.path("data", "features", "dojo_advocacy_brief_metrics_v1.csv")
benchmark_top_path <- file.path("data", "features", "dojo_advocacy_brief_benchmark_top_v1.csv")
benchmark_summary_path <- file.path("data", "features", "dojo_advocacy_brief_benchmark_summary_v1.csv")
drift_context_path <- file.path("data", "features", "dojo_advocacy_brief_driftbidrag_context_v1.csv")

required_paths <- c(metrics_path, benchmark_top_path, benchmark_summary_path, drift_context_path)
missing_paths <- required_paths[!file.exists(required_paths)]
if (length(missing_paths) > 0) {
  stop(sprintf(
    "Missing required inputs for reviewed report: %s",
    paste(missing_paths, collapse = ", ")
  ))
}

metrics <- readr::read_csv(metrics_path, show_col_types = FALSE)

metric_num <- function(id) {
  metrics %>% filter(metric_id == id) %>% pull(value_num) %>% .[[1]]
}

metric_text <- function(id) {
  metrics %>% filter(metric_id == id) %>% pull(value_text) %>% .[[1]]
}

local_sources <- tibble(
  source_id = c("D1", "D2", "D3", "D4", "D5", "D6"),
  source_type = c("lokal primärdata", "lokal primärdata", "lokal primärdata", "lokalt regelverk", "lokalt styrdokument", "lokalt dokument"),
  title = c(
    "Dojo mm 2024.xlsx",
    "LOK 2023 och 2024 - Ifylld av Simrishamns kommun.xls",
    "driftbidrag 2023 och 2024.xlsx",
    "Kommunens regler för LOK stöd.docx",
    "Simrishamns kommuns budget 2025.pdf",
    "Anläggningsenkäten.pdf"
  ),
  path_or_url = c(
    "data/raw/google_drive/Dojo/Dojo mm 2024.xlsx",
    "data/raw/google_drive/Dojo/LOK 2023 och 2024 - Ifylld av Simrishamns kommun.xls",
    "data/raw/google_drive/Dojo/driftbidrag 2023 och 2024.xlsx",
    "data/raw/google_drive/Dojo/Kommunens regler för LOK stöd.docx",
    "data/raw/google_drive/Dojo/Simrishamns kommuns budget 2025.pdf",
    "data/raw/google_drive/Anläggningsenkäten.pdf"
  ),
  evidence_summary = c(
    sprintf(
      "Ger klubbens benchmarkvärden: %s medlemmar, %s medlemmar per 10 000 invånare, placering %s och status 'ingen egen dojo'.",
      metric_text("members_2024"),
      metric_text("members_per_10000"),
      metric_text("rank_members_per_10000")
    ),
    sprintf(
      "Visar att klubben finns i både statligt och kommunalt LOK-stöd 2023 och 2024: statligt %s -> %s kr, kommunalt %s -> %s kr.",
      metric_text("state_lok_2023"),
      metric_text("state_lok_2024"),
      metric_text("municipal_lok_2023"),
      metric_text("municipal_lok_2024")
    ),
    "Visar att klubben inte återfinns i de driftbidragsrader som finns i filen för 2023 eller 2024.",
    "Anger att lokalt aktivitetsstöd gäller bidragsberättigad verksamhet i Simrishamns kommun för barn och unga 7-25 år.",
    "Innehåller formuleringar om satsningar på barn och unga samt målet om ett varierat och rikt utbud inom kultur och fritid.",
    "Är en tom enkätmall från RF om anläggningsfrågor, inte klubbens ifyllda svar."
  ),
  can_be_used_as_core_evidence = c("ja", "ja", "ja", "ja", "ja, men som policykontext", "nej"),
  notes = c(
    "Starkaste källan för medlemsnivå och jämförelse med andra klubbar.",
    "Starkaste källan för dokumenterad aktivitet som kommunen redan stödjer.",
    "Kan visa frånvaro i underlaget, men inte varför frånvaron finns.",
    "Styrker att kommunalt aktivitetsstöd är kopplat till lokal verksamhet för barn och unga.",
    "Styrker politisk inriktning, inte ett beslut om dojo.",
    "Ska inte användas som bevis om faktiska lokalbehov utan ifyllda svar."
  )
)

external_sources <- tibble(
  source_id = c("E1", "E2", "E3", "E4", "E5", "E6"),
  title = c(
    "Kolada Jämföraren-länk",
    "YouTube-länk (video-id yfErqGlWHi0)",
    "Sport & Affärer: Kommunrankingen",
    "Skånesport 2026-01-16 om Lund som breddidrottskommun",
    "Svenska Karateförbundet: rapport om jämlik, jämställd och trygg karate",
    "Österlenmagasinet 2024-12-12 (bild från användaren)"
  ),
  url_or_reference = c(
    "https://www.kolada.se/verktyg/jamforaren/?focus=16660&report=92539",
    "https://www.youtube.com/watch?v=yfErqGlWHi0",
    "https://www.sportaffarer.se/?sida=kommunrankingen",
    "https://skanesport.se/2026/01/16/lund-ar-sveriges-framsta-breddidrottskommun-var-roll-ar-att-stotta-och-skapa-goda-forutsattningar-for-foreningslivet/",
    "https://www.karatesweden.se/nyheter/nu-finns-rapporten-om-jamlik-jamstalld-trygg-karate/",
    "Skärmbild bifogad i användarens meddelande"
  ),
  content_summary = c(
    "Dynamisk jämförelsesida i Kolada. Kan sannolikt användas för kommunjämförelser, men exakt indikatorinnehåll kunde inte extraheras i denna genomgång.",
    "Video länkad av användaren. Exakt titel eller innehåll kunde inte hämtas i denna miljö och därför inte bedömas sakligt.",
    "Sida om en återkommande rankning av Sveriges idrottskommuner. Relevanta nyckelord på sidan handlar om kommuners förutsättningar för idrott och föreningsliv.",
    "Nyhetsartikel om att Lund rankats högt som breddidrottskommun och om kommunens roll att stötta föreningslivet och skapa goda förutsättningar.",
    "Förbundssida som länkar till rapport om jämlik, jämställd och trygg karate. Relevant för trygghets- och inkluderingsperspektiv inom karate som idrott.",
    "Lokal artikelbild som beskriver klubbens tillväxt, trångboddhet i nuvarande lokal och ambitionen att skapa ett Kampsportens hus."
  ),
  relevance_for_purpose = c(
    "Potentiellt hög för kommunbenchmark om indikatorerna exporteras.",
    "Okänd tills videoidentifiering eller transkript finns.",
    "Medelhög som kontext om vad som lyfts fram i kommunrankningar.",
    "Medelhög som kommunpolitisk kontext, inte lokal bevisning.",
    "Medelhög som stöd för att karate kan ramas in som trygg och inkluderande verksamhet.",
    "Medelhög som lokal kontext om klubbens kommunicerade lokalbehov."
  ),
  evidential_weight = c(
    "inte användbar ännu",
    "inte användbar ännu",
    "sekundär kontextkälla",
    "sekundär kontextkälla",
    "sekundär men relevant fackkälla",
    "sekundär lokal kontextkälla"
  ),
  recommended_use = c(
    "Använd först efter manuell export eller skärmdump av indikatorer.",
    "Använd först efter att videon identifierats eller transkriberats.",
    "Använd bara för att visa hur andra bedömare värderar goda idrottsförutsättningar.",
    "Använd som exempel på hur en kommun kan tala om sin roll gentemot föreningslivet.",
    "Använd som stödjande kontext om trygghet och inkludering i karate, inte som lokal effektmätning.",
    "Använd försiktigt och tydligt som presskontext, inte som primärdata."
  )
)

review_findings <- tibble(
  finding_id = c("F1", "F2", "F3", "F4", "F5"),
  severity = c("hög", "medel", "medel", "medel", "låg"),
  area = c("driftbidrag", "benchmark", "budgettolkning", "beviskedja", "anläggningsenkät"),
  previous_text = c(
    "Driftbidrag formulerades som stöd till föreningar med egna anläggningar.",
    "Sambandet mellan dojo och större verksamhet riskerade att läsas som orsakssamband.",
    "Budget 2025 användes nära ett investeringsargument för dojo.",
    "Frånvaro i driftbidrag kunde läsas som att klubben nekats stöd.",
    "Anläggningsenkäten kunde uppfattas som underlag om klubbens faktiska situation."
  ),
  reviewer_finding = c(
    "Underlaget visar mottagare av driftbidrag, men inte säkert anläggningsägande för varje mottagare.",
    "Benchmarkfilen visar ett mönster, men inte att dojo i sig orsakar medlemsökning.",
    "Budgeten visar kommunala prioriteringar, inte ett öronmärkt åtagande för ett dojo.",
    "Filen visar bara att klubben inte återfinns i det tillgängliga driftbidragsunderlaget för 2023-2024.",
    "PDF-filen är en tom enkätmall och kan inte användas som bevis utan ifyllda svar."
  ),
  revision_action = c(
    "Skriv om till att klubben inte syns i driftbidragsfilen och att detta pekar på ett möjligt stödglapp.",
    "Beskriv detta uttryckligen som ett samband eller en indikation.",
    "Använd budgeten endast som policykontext och inte som bevis för finansiering.",
    "Markera tydligt att frånvaro i filen inte förklarar orsak eller formella beslut.",
    "Lista dokumentet men markera att det inte används i huvudargumentet."
  )
)

claim_register <- tibble(
  claim_id = c("C1", "C2", "C3", "C4", "C5", "C6", "C7", "C8", "C9", "C10"),
  claim_type = c(
    "direkt observation",
    "direkt observation",
    "direkt observation",
    "direkt observation",
    "direkt observation",
    "direkt observation",
    "tolkning",
    "tolkning",
    "extern kontext",
    "extern kontext"
  ),
  claim_text = c(
    sprintf(
      "Simrishamns Karateklubb redovisas med %s medlemmar 2024 och %s medlemmar per 10 000 invånare i benchmarkunderlaget.",
      metric_text("members_2024"),
      metric_text("members_per_10000")
    ),
    sprintf(
      "Klubben ligger %s i benchmarken och saknar egen dojo i samma underlag.",
      metric_text("rank_members_per_10000")
    ),
    sprintf(
      "Klubben finns i både statligt och kommunalt LOK-stöd 2023 och 2024, och båda nivåerna ökade mellan åren."
    ),
    "Klubben återfinns inte i driftbidragsfilen för 2023 eller 2024.",
    "Kommunens LOK-regler kopplar stödet till bidragsberättigad verksamhet i Simrishamns kommun för barn och unga 7-25 år.",
    "Kommunens budget 2025 innehåller skrivningar om satsningar på barn och unga samt ett varierat och rikt utbud inom kultur och fritid.",
    sprintf(
      "Eftersom klubben har dokumenterad aktivitet men inte syns i driftbidragsfilen kan man tala om ett möjligt stödglapp mellan aktivitetsstöd och lokalsituation."
    ),
    sprintf(
      "Benchmarken antyder att klubbar med dojoåtkomst i snitt är större än klubbar utan egen dojo (%s mot %s medlemmar), men detta är inte bevis för orsakssamband.",
      metric_text("avg_members_with_dojo_access"),
      metric_text("avg_members_without_dojo")
    ),
    "Externa källor om kommunrankningar kan användas för att visa hur andra aktörer beskriver goda kommunala förutsättningar för idrott och föreningsliv.",
    "Externa källor om trygg och inkluderande karate kan användas för att ge bredare kontext om sportens sociala värden, men inte som lokal effektmätning."
  ),
  source_ids = c(
    "D1",
    "D1",
    "D2",
    "D3",
    "D4",
    "D5",
    "D2; D3; D4",
    "D1",
    "E3; E4; eventuellt E1",
    "E5"
  ),
  can_use_in_main_report = c("ja", "ja", "ja", "ja", "ja", "ja", "ja, som tolkning", "ja, som försiktig tolkning", "ja, men bara som kontext", "ja, men bara som kontext")
)

readr::write_csv(local_sources, file.path("data", "features", "dojo_advocacy_local_sources_v1.csv"))
readr::write_csv(external_sources, file.path("data", "features", "dojo_advocacy_external_sources_v1.csv"))
readr::write_csv(review_findings, file.path("data", "features", "dojo_advocacy_review_findings_v1.csv"))
readr::write_csv(claim_register, file.path("data", "features", "dojo_advocacy_claim_register_v1.csv"))

message("Built reviewed report inputs:")
message("- data/features/dojo_advocacy_local_sources_v1.csv")
message("- data/features/dojo_advocacy_external_sources_v1.csv")
message("- data/features/dojo_advocacy_review_findings_v1.csv")
message("- data/features/dojo_advocacy_claim_register_v1.csv")

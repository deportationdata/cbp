# List each local dashboard CSV with its CBP release date.
cbp_benchmarks <- tibble::tribble(
  ~benchmark_id, ~release_date, ~filename,
  "fy20_fy23", as.Date("2023-11-07"),
  "nationwide-encounters-fy20-fy23-aor.csv",

  "fy21_fy24", as.Date("2024-10-17"),
  "nationwide-encounters-fy21-fy24-aor.csv",

  "fy22_fy25", as.Date("2025-10-15"),
  "nationwide-encounters-fy22-fy25-aor.csv",

  "fy23_fy26_july", as.Date("2026-08-05"),
  "nationwide-encounters-fy23-fy26-jul-aor.csv",

  "fy24_fy27_oct", as.Date("2026-11-05"),
  "nationwide-encounters-fy24-fy27-oct-aor.csv"
)

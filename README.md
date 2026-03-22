# Extreme Rainfall Detection System — Haskell Capstone

A full-stack analytical dashboard for detecting extreme rainfall events using IMD and NOAA GHCN data, powered by a pure Haskell backend.

## Project Structure

```
.
├── app/
│   └── Main.hs            ← WAI/Warp web server, API routes
├── src/
│   ├── Types.hs           ← ADTs, newtypes, Aeson JSON instances
│   └── Analytics.hs       ← Folds, recursion, pipeline (CAPSTONE CODE)
├── index.html             ← Single-file dark-mode glowy dashboard
├── rainfall-detector.cabal
├── stack.yaml
└── README.md
```

---

## Prerequisites

| Tool      | Version     | Download |
|-----------|-------------|----------|
| GHC       | 9.6.x       | via GHCup |
| Stack     | ≥ 2.13      | [haskellstack.org](https://docs.haskellstack.org) |
| cabal-install | ≥ 3.10  | bundled with GHCup |

### Install GHCup (Windows PowerShell)

```powershell
Set-ExecutionPolicy Bypass -Scope Process -Force
[System.Net.ServicePointManager]::SecurityProtocol = [System.Net.ServicePointManager]::SecurityProtocol -bor 3072
Invoke-WebRequest -Uri "https://www.haskell.org/ghcup/sh/bootstrap-haskell.ps1" -UseBasicParsing | Select-Object -Expand Content | powershell
```

When prompted, choose **Yes** to install Stack.

---

## Build & Run (Stack — recommended)

```powershell
# 1. Navigate to the project folder
cd "c:\College\Sem IV\PFL\New folder"

# 2. First-time setup: download GHC 9.6 and build all deps (~5–10 min on first run)
stack setup
stack build

# 3. Run the server
stack exec rainfall-detector

# 4. Open in browser
start http://localhost:8080
```

---

## Build & Run (Cabal)

```powershell
# 1. Navigate to the project folder
cd "c:\College\Sem IV\PFL\New folder"

# 2. Update package list and build
cabal update
cabal build

# 3. Run the server
cabal run rainfall-detector

# 4. Open in browser
start http://localhost:8080
```

---

## API Endpoints

| Method | Path            | Description                                    |
|--------|-----------------|------------------------------------------------|
| GET    | `/`             | Serves the HTML dashboard (`index.html`)       |
| GET    | `/api/summary`  | `AnalysisSummary` JSON (stats + chart data)    |
| GET    | `/api/events`   | `[ExtremeEvent]` JSON (top 50 extreme events)  |
| GET    | `/api/stations` | `[Station]` JSON (all 7 monitoring stations)   |

---

## Capstone Academic Requirements — Quick Reference

| Requirement | File | Tag to search |
|-------------|------|---------------|
| **Strong Typing** — Newtypes | `src/Types.hs` | `newtype` |
| **Strong Typing** — ADTs | `src/Types.hs` | `data DatasetSource`, `data SeverityLevel` |
| **Fold** — `foldl'` (mean, max, anomalies) | `src/Analytics.hs` | `FOLD (foldl')` |
| **Fold** — `foldMap` (multi-source aggregation) | `src/Analytics.hs` | `FOLD (foldMap)` |
| **Recursion** — date generation | `src/Analytics.hs` | `RECURSION (explicit): Build a list` |
| **Recursion** — record generation | `src/Analytics.hs` | `RECURSION (explicit): Generate` |
| **Recursion** — CSV parser | `src/Analytics.hs` | `RECURSION (explicit): Tokenise` |
| **Recursion** — data cleaning | `src/Analytics.hs` | `RECURSION (explicit): Traverse and clean` |

---

## Dataset Notes

This prototype uses a **deterministic mock data generator** (see `Analytics.hs`) instead of the full 100 GB+ IMD and NOAA GHCN datasets. The mock generator uses a reproducible LCG formula to produce realistic rainfall distributions across 7 stations over a 90-day window. The CSV parser (`parseCSVRows` / `parseCSVLine`) is ready to process an actual IMD daily rainfall CSV by dropping it into the project root.

### Real Data Sources (for future integration)
- **IMD**: [imdpune.gov.in](https://www.imdpune.gov.in/cmpg/Griddata/Rainfall_25_NetCDF.html)
- **NOAA GHCN**: [ncei.noaa.gov/products/land-based-station/global-historical-climatology-network-daily](https://www.ncei.noaa.gov/products/land-based-station/global-historical-climatology-network-daily)

---

## Troubleshooting

| Problem | Solution |
|---------|----------|
| `stack setup` times out | Try `stack setup --allow-different-user` or use a VPN |
| Port 8080 in use | Change `let port = 8080` in `app/Main.hs` to another port (e.g., 9090) |
| Dashboard shows "Failed to load" | Ensure the Haskell server is running before opening the browser |
| GHC not found | Run `ghcup tui` and install GHC 9.6 |

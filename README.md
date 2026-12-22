# 🌿 FABLE Calculator — Scenario Comparison (Brazil)

An interactive app for exploring how Brazil's land use, agriculture and emissions could evolve up to 2050 under different scenarios — and how those scenarios compare with what has actually been observed since the 1990s.

This version shows the two scenarios of the **UP52 calibration of the FABLE Calculator** — *Current Trends* and *NDC Commitments*.
## ⚙️ Installation — step by step

Follow the four steps in order. You only need to do steps 1 to 3 once.

### Step 1 — Install R first

The app runs on **R, version 4.1 or newer**. Download and install it **before anything else**, from the official site: **<https://cran.r-project.org/>** → click your system (*Download R for Windows / macOS / Linux*) and run the installer with the default options.

### Step 2 — Download the app

1. Open the project page: **<https://github.com/wscosta/fable-scenario-comparison-brazil>**
2. Click the green **`< > Code`** button and then **Download ZIP**.
   Or download the zip directly: **<https://github.com/wscosta/fable-scenario-comparison-brazil/archive/refs/heads/main.zip>**
3. Extract the zip (Windows: right-click the file → **Extract All…**; macOS: double-click it). Always extract it — do not run the app from inside the zip. You get a folder called `fable-scenario-comparison-brazil-main`.

*(If you use Git, you can instead run `git clone https://github.com/wscosta/fable-scenario-comparison-brazil.git`.)*

### Step 3 — Install the R packages

1. Open **R** (Windows: Start menu → *R*; macOS: Applications → *R*; Linux: type `R` in a terminal). A window called the *R console* opens.
2. Copy the code below, paste it into the console and press **Enter**. It downloads the packages and takes a few minutes; if R asks you to choose a mirror or whether to use a personal library, accept the default.

```r
install.packages(c("readxl", "dplyr", "tidyr", "shiny", "plotly", "bslib",
                   "terra", "RColorBrewer", "remotes"))
remotes::install_github("mattflor/chorddiag")
```

The last line installs `chorddiag`, which is only available from GitHub. This step needs an internet connection.

| Package | What it is used for |
|---------|---------------------|
| `shiny`, `bslib` | The web app and its look and feel |
| `plotly`, `chorddiag` | Interactive charts and the Chord diagram |
| `readxl`, `dplyr`, `tidyr` | Reading and preparing the FABLE Calculator data |
| `terra`, `RColorBrewer` | The Maps tab |
| `remotes` | Installing `chorddiag` from GitHub |

### Step 4 — Open the app

Open the extracted folder and double-click the file for your system (details in *Opening the app* below): `open_app_windows.bat` on Windows, `open_app_mac.command` on macOS, `open_app_ubuntu.sh` on Ubuntu. The app opens in your web browser. The first launch prepares the data and can take a few minutes.

> The launchers do **not** install R or the packages for you — that is why steps 1 and 3 come first.


## 📋 What is this?

The [FABLE Calculator](https://fableconsortium.org/tools/fablecalculators/) is a modelling tool developed by the FABLE Consortium to explore pathways toward sustainable food and land-use systems. This app takes the Calculator's results for Brazil and lets you compare several scenarios side by side, next to observed historical data — without opening a single spreadsheet.

Everything is interactive: switch scenarios on and off, hover over a chart for exact values, change the time window, and download any table.

### The scenarios

There are two kinds of pathway:

- **Current Trends** — business as usual: what happens if today's trends continue.
- **NDC Commitments** — what happens if Brazil delivers on its climate commitments under the Paris Agreement (its *Nationally Determined Contribution*).

Each pathway comes in **calibrations**: a calibration is a version of the model's setup, refined over time. This version uses the newest one, **UP52**.

| Calibration | Current Trends | NDC Commitments |
|-------------|:--------------:|:---------------:|
| UP52 | ✅ | ✅ |

When the app opens, both scenarios are switched on.

### Quick glossary

| Term | Meaning |
|------|---------|
| **Calibration** | The period (2000–2020) in which the model is checked against observed data. After 2020 the lines are projections. |
| **Mha** | Million hectares |
| **Mt** | Million tonnes |
| **MtCO₂e** | Million tonnes of CO₂ equivalent — all greenhouse gases expressed in one common unit |
| **AFOLU** | Agriculture, Forestry and Other Land Use |
| **NDC** | Nationally Determined Contribution — a country's climate commitment under the Paris Agreement |

## ▶️ Opening the app

Double-click the file for your computer — no terminal needed. The app opens in your web browser.

| System | File |
|--------|------|
| **Windows** | `open_app_windows.bat` |
| **macOS** | `open_app_mac.command` (first time: right-click → Open) |
| **Ubuntu** | `open_app_ubuntu.sh` |

The first launch prepares the data and maps, which can take several minutes. After that it opens quickly. Whenever a new scenario (or new map data) is added, the next launch creates just the maps that are missing, so you never have to do it by hand.

## 🧭 A tour of the app

The app has ten tabs along the top. On each one, the controls are in the panel on the left.

**Controls you will see on most tabs**

- **Scenario** — one on/off switch per scenario. Any number can be on at the same time. The selection is shared between the chart tabs, so a scenario you switch on in one tab is on in the others too. *(The two map tabs have their own controls.)*
- **Years** — the **Calibration Only** switch shows 2000–2020 (model vs. observed data); off shows the full 2000–2050.
- **Chart type** — the small icon button switches between line, bar and area charts.
- **Start y-axis at zero** — tick it to start the vertical axis at zero, untick it to zoom in on the data.
- **CSV** — the button next to a table downloads exactly what is on screen.

### 🌿 Land Use

How much land each class occupies over time: **Cropland, Pasture, Forest, Other Land and Urban**. Each selected scenario is drawn as a line, with the observed historical series on top (black).

When you tick **Calibration Only**, two extra tables appear showing how far each scenario is from the observed data — in absolute terms and as a percentage. The percentage is colour-coded: <font color="#009C3B">**green**</font> up to 10% off, <font color="#cc6600">**orange**</font> up to 20%, <font color="#cc0000">**red**</font> beyond that.

*Other Land* includes land that was recently converted to "other" uses, so it can grow substantially in the projections.

### 🔄 Land Use Change

Instead of how much land each class has, this tab shows **where land moves to**. Pick a period with the slider and a diagram type:

- **Sankey** *(default)* — a flow diagram: classes on the left at the start of the period, on the right at the end, with a ribbon for every conversion.
- **Chord** — a circular diagram where each class is an arc and each conversion a band between arcs.
- **Stacked Bar** — one bar per 5 years showing the net gain (above zero) or loss (below zero) of each class.

Sankey and Chord also show land that **stayed** in its class, so you can see each class's full starting area and not only the part that changed. One diagram is shown per selected scenario.

### 🌫️ Emissions

Greenhouse-gas emissions from agriculture and land use, in MtCO₂e: **CO₂ from AFOLU, methane from cattle digestion, methane from rice, and nitrous oxide from agriculture**. Observed emissions come from SEEG (Brazil's national emissions estimates).

CO₂ AFOLU starts in 2005, and it can go **below zero** when forests and land absorb more carbon than is emitted (a net carbon sink) — in that case a dashed line marks zero.

### 🌾 Crops

**Soybeans, Corn, Sugarcane, Rice, Dry Beans and Cassava** — choose whether to see **Area** (Mha), **Production** (Mt) or **Yield** (tonnes per hectare). Observed data come from IBGE.

### 🐄 Livestock

**Beef, Milk, Chicken and Pork production** (Mt), the **Cattle Herd** (million head) and the **Cattle Stocking Rate** (livestock units per hectare). Observed data come from IBGE; the stocking rate has no observed series, so only the scenarios are shown.

### 🚢 Trade

**Exports** (soybeans — in total, as grain, cake or oil —, corn and beef) and **Imports** (wheat), in Mt. Observed data come from Comex, Brazil's official foreign-trade statistics.

When you look all the way to 2050, a separate series of salmon-coloured diamonds shows the **Ministry of Agriculture's (MAPA) own projections** for 2025, 2030 and 2035, plus a 2050 point extended from that trend (marked as an extrapolation when you hover over it). These are forecasts, not observations, so they are kept apart from the historical line.

### 🍽️ Food

Average **food consumption** per person (kilocalories per person per day) for each scenario.

### 🔁 Transition Matrix

Another way to read land-use change: a **grid of "from → to"**. Each row is what the land was at the start of the period, each column is what it became, and each cell is how much area (Mha) moved between the two. The darker the cell, the more land moved.

The diagonal (land that did not change) is left blank, crossed by a "/", so only real change shows. Transitions the model does not allow appear as 0.

One grid is shown per selected scenario, and **all grids use the same colour scale** — so shades can be compared directly between scenarios, and the scale updates automatically as you add or remove a scenario or move the period slider.

### 🌎 Maps

Maps of **where** land-use change happens across Brazil, for the scenarios that have been spatially downscaled (both UP52 scenarios). Both maps are shown when the tab opens.

- **Map Type** — *Land Cover* (area of a class in each year), *Outflows* (area lost by a class) or *Transitions* (area converted from one class to another).
- **New Forest** — a Land Cover class of its own: land afforested under the NDC pathway (12 Mha by 2030, drawn in the same green and on the same scale as Forest, so each cell holds little and the map looks pale). It shows as empty on Current Trends. There is no Outflows map for it, since afforested land is not converted back. Under *Transitions* you can see where it comes from (Pasture, Cropland or Other Land → New Forest); each year shows the area converted in that 5-year step, so the maps are empty after 2030.
- **Scenario** — choose up to two. When both belong to the same calibration, a third map shows the **difference** between them (blue = the second scenario has more, red = less).
- **Year** — 2020 to 2050, using the `◀` `▶` buttons or the year bar.

On Land Cover maps, each scenario's header also shows the FABLE Calculator's own national total for that class and year, as a quick check on the map.

### 🕰️ Historical Maps

Maps of what has actually been **observed** in Brazil — not scenario results — from **IBGE** (cropland) and **MapBiomas Collection 10** (land cover). The maps were converted to a 0.5° grid.

- **Source** — choose **IBGE** (which shows Cropland) or **MapBiomas C10**, one at a time. The tab opens on IBGE.
- **MapBiomas classes** — once MapBiomas is selected, a switch appears for each of its 32 classes. **Forest Formation** is shown first; switch on more classes to see them side by side. The maps resize to fit however many you choose.
- **Timeline** — 1995 to 2020, every 5 years. Some classes did not exist in every year (cotton only from 2000, for example); those years say so instead of showing a map.

## 📚 Where the historical data come from

| Topic | Source |
|-------|--------|
| Land use | MapBiomas and IBGE (Pasture uses the "MapBiomasIBGE approach"; LAPIG is kept in the data file but not plotted) |
| Crop area and production | IBGE |
| Livestock | IBGE |
| Trade | Comex (observed) · MAPA (projections to 2035) |
| Emissions | SEEG |

## 🔧 For maintainers

**Launchers on macOS/Ubuntu.** If a launcher won't run, make it executable once from a terminal in the project folder (`chmod +x open_app_mac.command` or `chmod +x open_app_ubuntu.sh`).

**Running without the launchers.** From the project folder: `Rscript app.R`, or open the project in RStudio and click *Run App*. On the first run the app reads the spreadsheets and caches the results in `data/processed/`; it refreshes that cache by itself whenever a source file changes.

**Adding a scenario.** Put the new `.xlsx` in `data/xlsx/` and add one row to `data/xlsx/scenarios.csv` (`file`, `label`, and an optional `up` number — only the highest `up` starts switched on; a revision of an existing calibration can use a decimal such as `51.1`). No code changes are needed, and the row order sets the display order and colours.

**Map data.**
- The *Maps* tab reads PNGs that `04_generate_maps.R` builds from the downscaled files in `data/luc/` (`downscaled_LUC_UP<n>_<ct|ndc>.rds`). The launchers run it on every start in "missing only" mode (`Rscript 04_generate_maps.R missing`: skips every scenario and difference whose maps are already complete, so it is instant when nothing is new); to rebuild everything by hand: `Rscript 04_generate_maps.R`. The UP52 maps ship with the repository. Existing maps are never overwritten in this mode, so after replacing a downscaled file, delete that scenario's folder under `data/maps/` (and the matching one under `data/maps/diff/`) and launch the app again. Scenarios without a downscaled file simply show "Map data not available".
- The *Historical Maps* tab reads the ready-made PNGs in `data/historical_maps/` (copied from the MAgPIE scenario viewer; they are not generated here).

**Historical observations** live in `data/csv/histdatabrazil.csv` (`type`, `source`, `year`, `value`, `unit`).

**Word report.** `Rscript 03_generate_report.R` writes `FABLE_Report_BRA.docx`: a cover, a table of contents (in Word: Ctrl+A, then F9 to update it), one landscape page per variable (Land Use, Emissions, Crops, Livestock, Trade, Food) with a chart and a table comparing Current Trends, NDC Commitments and the observed data, and a **Maps** section with one subsection per land-use class (Forest, New Forest, Cropland, Pasture, Other Land, Urban). Each class shows every year from 2020 to 2050, two years per page, with the maps of both scenarios and their difference (2020, the calibration year, has no difference map). New Forest exists only under NDC Commitments, so where a scenario has none its slot says so. It needs `ggplot2`, `officer` and `flextable` (`install.packages(c("ggplot2", "officer", "flextable"))`) and the maps already generated.

---

👤 **Author**
Wanderson Costa (wcosta.comp@gmail.com)

🤖 This application was developed with the assistance of [Claude Code](https://claude.ai/code).

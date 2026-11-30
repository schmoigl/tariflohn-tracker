---
title: Collective Wage Tracker
---

```js
import {trackerInputs, trackerState, trackerChart, downloadButton, scenarioData, scenarioFacts, scenarioChart, pct} from "../components/tracker.js";

const TLI = FileAttachment("../data/TLI.csv").csv();
const VPI = FileAttachment("../data/VPI.csv").csv();
const PROD = FileAttachment("../data/PROD.csv").csv();
const logoUrl = FileAttachment("../assets/wifo-logo-chart.png").url();
```

```js
const inputs = trackerInputs({TLI, VPI, PROD, lang: "en"});
const Sparte = Generators.input(inputs.Sparte);
const checkboxes = Generators.input(inputs.checkboxes);
const Glättung = Generators.input(inputs.Glättung);
const Methode = Generators.input(inputs.Methode);
const Index = Generators.input(inputs.Index);
const Zeit = Generators.input(inputs.Zeit);
const Einheit = Generators.input(inputs.Einheit);
const Sektor = Generators.input(inputs.Sektor);
const Produktgruppe = Generators.input(inputs.Produktgruppe);
```

```js
const tracker = trackerState({TLI, VPI, PROD, Sparte, checkboxes, Glättung, Methode, Index, Zeit, Einheit, Sektor, Produktgruppe, lang: "en"});
```

```js
// Scenario "Metalworkers' Negotiations": the figures in the story below are read from the chart data.
const scenario = scenarioData({TLI, VPI, PROD});
const f = scenarioFacts(scenario);
const p = (value, sign = false) => pct(value, {lang: "en", sign});
```

<div class="page-header">
  <a class="lang-toggle en" href="../" aria-label="Zur deutschen Version wechseln"><span>DE</span><span class="active">EN</span></a>
  <a class="logo" href="https://www.wifo.ac.at/"><img src="../assets/logo-100.svg" alt="WIFO"></a>
</div>

<h1>Collective Wage Tracker</h1>

<h2>The Interactive Tool To Understand Austrias Collective Bargaining</h2>

In the run-up to the autumn wage round, WIFO's interactive wage tracker enables a comparison of productivity, collective wages and consumer prices. The explorative tool offers a variety of setting options. On the one hand, in addition to the development of collective wages as a whole, sectors and selected collective agreements can also be viewed individually.

Secondly, under "Index" it is possible to select which indicators are to be displayed in the main panel. In addition to the indices mentioned, the "Benya index" or the real wage index can also be selected there. The former is the addition of the consumer price index and the productivity index, i.e., a hypothetical wage development in which both price increases and productivity gains would (always) completely determine the wage development. The real wage index merely reflects what remains of the collective wage increases after deducting inflation.

As the indices are subject to seasonal fluctuations, they are shown by default as a moving average over the last 12 months, but this can be switched off under the option "Smoothing". In this case it is easy to see, for example, for individual sectors and collective agreements, at which point in time the collective wage increases took place.

Furthermore, under "Index base" it can be determined whether the average values of the first 12 months of the selected period (starting year) or the first month shown (starting month) of the indices should be set to 100. Together with the selection of the observation period, it can thus be excluded that the choice of the index base influences the observed results. Under "Values" you can also set whether the development of the indices or their change compared to the same month of the previous year should be shown. For those who are particularly keen to experiment, there is also the option below the graph to vary the productivity and consumer price index.

<div class="inner-div">${inputs.Sparte}</div>
<div class="inner-div">${inputs.checkboxes}</div>
<div class="inner-div">${inputs.Glättung}</div>
<div class="inner-div">${inputs.Methode}</div>
<div class="inner-div">${inputs.Index}</div>
<div class="inner-div">${inputs.Zeit}</div>
<div class="inner-div">${trackerChart(tracker, logoUrl)}</div>
<div class="inner-div">${inputs.Einheit}</div>
<!-- Productivity index select (inputs.Sektor) hidden for now: only "Gesamt (VGR-Daten; Alle Sektoren)" is available. To show it again, add back an inner-div with inputs.Sektor. -->
<div class="inner-div">${inputs.Produktgruppe}</div>
<div class="inner-div download">${downloadButton(tracker)}</div>

The "Metalworkers' Negotiations" scenario shows, by way of example for the metal industry (Fachverband Bergwerke und Stahl), the development of the Collective Wage Index (TLI), the Consumer Price Index (CPI), current real wages and the components of the Benya formula over the last six wage rounds (72 months from October 2020). It thus covers the collective agreements from November 2020 to November 2025 (data as of August 2026).

The index values for the TLI and the CPI show that the consumer price index has increased by ${p(f.growth("Verbraucherpreisindex"))} and the collectively agreed wage index by ${p(f.growth("Tariflohnindex"))} since October 2020. Consumer prices are rising steadily over time. In contrast, collective agreement wages are only increased once a year, during the collective bargaining negotiations in November.

This produces a sawtooth pattern of real wages (red line) in the graph on the bottom right: with each agreement in November they jump up, and then fall again with ongoing price increases until the next wage round. The wage development is shown as a green area, the CPI price increases as a blue area. Until the end of 2021, real wages moved around their October 2020 starting level. With the surge in inflation, they fell to ${p(f.real("2022-10-01"), true)} by October 2022. The agreements in November 2022 and 2023 made up for most of this loss, and in November 2024 real wages briefly returned to their starting level (${p(f.real("2024-11-01"), true)}). Since then they have been falling again: after the November 2025 agreement they stood at ${p(f.real("2025-11-01"), true)}, and in August 2026 at ${p(f.real(), true)} compared with October 2020.

<div class="inner-div">${scenarioChart(scenario, {lang: "en"})}</div>

The trade unions base their wage negotiations on the Benya formula, the development of which is shown in the graph on the left below. This is not based on the current inflation rate, but on the average of the last 12 monthly rates ("rolling inflation"). Added to this is the medium-term overall economic labour productivity (real GDP per hour worked according to the national accounts) – in our Collective Wage Monitor the average of the last 48 months. In November 2020, the increase of ${p(f.wage("2020-11-01"), true)} compensated for rolling inflation (${p(f.inflation("2020-11-01"))}), but not for productivity gains (${p(f.productivity("2020-11-01"))}). In the November 2021 wage negotiations, the wage increase (${p(f.wage("2021-11-01"), true)}) matched the Benya formula, i.e. the sum of rolling inflation (${p(f.inflation("2021-11-01"))}) and productivity growth (${p(f.productivity("2021-11-01"))}). In November 2022, the increase of ${p(f.wage("2022-11-01"), true)} only compensated for rolling inflation (${p(f.inflation("2022-11-01"))}), but not for productivity gains (${p(f.productivity("2022-11-01"))}). In the following years, the agreements were also below rolling inflation: November 2023 ${p(f.wage("2023-11-01"), true)} (rolling inflation ${p(f.inflation("2023-11-01"))}), November 2024 ${p(f.wage("2024-11-01"), true)} (${p(f.inflation("2024-11-01"))}) and November 2025 ${p(f.wage("2025-11-01"), true)} (${p(f.inflation("2025-11-01"))}). Real wages nevertheless recovered after the 2023 and 2024 agreements because rolling inflation lags behind current inflation: in November 2023 and 2024, the year-on-year inflation rate of ${p(f.cpi("2023-11-01"))} and ${p(f.cpi("2024-11-01"))} respectively was already well below rolling inflation. In 2025, by contrast, inflation picked up again (November 2025: ${p(f.cpi("2025-11-01"))}), so the ${p(f.wage("2025-11-01"), true)} agreement no longer offsets current price increases.

Please note: The wage development reflects the collectively agreed minimum wages and not the actual wages. Actual wages are wages that result when more is paid than agreed in the collective agreement. However, the graphs provide information on changes and not the level, i.e., the amount of wages. This is important because, by and large, actual wages grow at a similar rate as wages under collective agreements.

<div class="footer"></div>

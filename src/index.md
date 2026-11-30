---
title: Tariflohn-Tracker
---

```js
import {trackerInputs, trackerState, trackerChart, downloadButton, scenarioData, scenarioFacts, scenarioChart, pct} from "./components/tracker.js";

const TLI = FileAttachment("data/TLI.csv").csv();
const VPI = FileAttachment("data/VPI.csv").csv();
const PROD = FileAttachment("data/PROD.csv").csv();
const logoUrl = FileAttachment("assets/wifo-logo-chart.png").url();
```

```js
const inputs = trackerInputs({TLI, VPI, PROD});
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
const tracker = trackerState({TLI, VPI, PROD, Sparte, checkboxes, Glättung, Methode, Index, Zeit, Einheit, Sektor, Produktgruppe});
```

```js
// Scenario "Metaller-Verhandlungen": the figures in the story below are read from the chart data.
const scenario = scenarioData({TLI, VPI, PROD});
const f = scenarioFacts(scenario);
const p = (value, sign = false) => pct(value, {lang: "de", sign});
```

<div class="page-header">
  <a class="lang-toggle" href="./en/" aria-label="Switch to English"><span class="active">DE</span><span>EN</span></a>
  <a class="logo" href="https://www.wifo.ac.at/"><img src="./assets/logo-100.svg" alt="WIFO"></a>
</div>

<h1>Tariflohn-Tracker</h1>

Der interaktive Tariflohntracker des WIFO ermöglicht den Vergleich von Produktivität, Tariflöhnen und Verbraucherpreisen. Dabei bietet das explorative Tool eine Vielzahl von Einstellungsmöglichkeiten. Zum einen können neben der Entwicklung der Tariflöhne insgesamt auch Branchen und ausgewählte Kollektivverträge einzeln betrachtet werden.

Zum anderen kann unter "Index" ausgewählt werden, welche Indikatoren im Hauptpanel angezeigt werden sollen. Neben den genannten Indizes kann dort auch der "Benyaindex" oder der Reallohnindex ausgewählt werden. Bei ersterem handelt es sich um die Addition von Verbraucherpreisindex und Produktivitätsindex, also einer hypothetischen Tariflohnentwicklung, bei der sowohl Preissteigerungen als auch Produktivitätsgewinne die Tariflohnentwicklung (immer) vollständig bestimmen würden. Der Reallohnindex gibt lediglich wieder, was von den Tariflohnerhöhungen nach Abzug der Inflation übrig bleibt.

Da die Indizes saisonalen Schwankungen unterliegen, werden sie standardmäßig als gleitender Mittelwert über die letzten 12 Monate dargestellt, welcher aber unter der Option "Glättung" ausgeschaltet werden kann. In diesem Fall kann man z. B. für einzelne Branchen und Kollektivverträge gut erkennen, zu welchem Zeitpunkt die Tariflohnerhöhungen stattgefunden haben.

Darüber hinaus lässt sich unter "Indexbasis" bestimmen, ob die Durchschnittswerte der ersten 12 Monate des gewählten Zeitraums (Ausgangsjahr) oder der erste dargestellte Monat (Ausgangsmonat) der Indizes auf 100 gesetzt werden sollen. Gemeinsam mit der Auswahl des Betrachtungszeitraums kann so selbst ausgeschlossen werden, dass die Wahl der Indexbasis die beobachteten Ergebnisse beeinflusst. Unter "Werte" lässt sich außerdem einstellen, ob die Entwicklung der Indizes oder deren Veränderung gegenüber dem Vorjahresmonat gezeigt werden soll. Für besonders Experimentierfreudige gibt es unterhalb der Grafik noch die Möglichkeit, auch Produktivitäts- und Verbraucherpreisindex zu variieren.

<div class="inner-div">${inputs.Sparte}</div>
<div class="inner-div">${inputs.checkboxes}</div>
<div class="inner-div">${inputs.Glättung}</div>
<div class="inner-div">${inputs.Methode}</div>
<div class="inner-div">${inputs.Index}</div>
<div class="inner-div">${inputs.Zeit}</div>
<div class="inner-div">${trackerChart(tracker, logoUrl)}</div>
<div class="inner-div">${inputs.Einheit}</div>
<!-- Produktivitätsindex-Auswahl (inputs.Sektor) vorerst ausgeblendet: derzeit nur "Gesamt (VGR-Daten; Alle Sektoren)" verfügbar. Zum Einblenden wieder ein inner-div mit inputs.Sektor einfügen. -->
<div class="inner-div">${inputs.Produktgruppe}</div>
<div class="inner-div download">${downloadButton(tracker)}</div>

Das unten abgebildete Szenario "Metaller-Verhandlungen" zeigt beispielhaft für die Metallindustrie (Fachverband Bergwerke und Stahl) die Entwicklung des Tariflohnindex (TLI), des Verbraucherpreisindex (VPI), der laufenden Reallöhne und die Komponenten der Benya-Formel über die letzten sechs Lohnrunden (72 Monate ab Oktober 2020). Damit sind die Kollektivvertragsabschlüsse von November 2020 bis November 2025 abgebildet (Datenstand: August 2026).

Die Indexwerte für den TLI und den VPI zeigen, dass der Verbraucherpreisindex seit Oktober 2020 um ${p(f.growth("Verbraucherpreisindex"))} und der Tariflohnindex um ${p(f.growth("Tariflohnindex"))} gestiegen ist. Die Verbraucherpreise steigen im Zeitverlauf kontinuierlich an. Im Gegensatz dazu werden die Kollektivvertragslöhne nur einmal jährlich, bei den Tarifverhandlungen im November, angehoben.

Daraus ergibt sich in der Grafik rechts unten ein Sägezahnmuster der Reallöhne (rote Linie): Mit jedem Abschluss im November steigen sie sprunghaft an und sinken danach mit den laufenden Preissteigerungen bis zur nächsten Lohnrunde wieder ab. Die Lohnentwicklung ist in der Grafik als grüne Fläche dargestellt, die Preissteigerungen des VPI als blaue Fläche. Bis Ende 2021 bewegten sich die Reallöhne um das Ausgangsniveau vom Oktober 2020. Mit dem Inflationsschub sanken sie bis Oktober 2022 auf ${p(f.real("2022-10-01"), true)}. Die Abschlüsse in den Novembern 2022 und 2023 holten einen Großteil dieses Verlusts auf, im November 2024 erreichten die Reallöhne mit ${p(f.real("2024-11-01"), true)} kurzzeitig wieder das Ausgangsniveau. Seither sinken sie wieder: Nach dem Abschluss im November 2025 lagen sie bei ${p(f.real("2025-11-01"), true)}, im August 2026 bei ${p(f.real(), true)} gegenüber Oktober 2020.

<div class="inner-div">${scenarioChart(scenario)}</div>

Die Gewerkschaften orientieren sich bei den Lohnverhandlungen an der Benya-Formel, deren Entwicklung in der Grafik links unten dargestellt ist. Dabei wird nicht die aktuelle Inflationsrate zugrunde gelegt, sondern der Mittelwert der letzten 12 Monatsraten ("rollierende Inflation"). Hinzu kommt die mittelfristige gesamtwirtschaftliche Arbeitsproduktivität (reales BIP je geleisteter Arbeitsstunde laut Volkswirtschaftlicher Gesamtrechnung) – in unserem Tariflohnmonitor wird „mittelfristig“ als der Durchschnitt der letzten 48 Monate dargestellt. Im November 2020 wurde mit ${p(f.wage("2020-11-01"), true)} die rollierende Inflation (${p(f.inflation("2020-11-01"))}) abgegolten, nicht aber die Produktivitätsgewinne (${p(f.productivity("2020-11-01"))}). Bei den Lohnverhandlungen im November 2021 entsprach die Lohnsteigerung (${p(f.wage("2021-11-01"), true)}) der Benya-Formel, also der Summe aus rollierender Inflation (${p(f.inflation("2021-11-01"))}) und Produktivitätswachstum (${p(f.productivity("2021-11-01"))}). Im November 2022 wurde mit ${p(f.wage("2022-11-01"), true)} nur die rollierende Inflation (${p(f.inflation("2022-11-01"))}) abgegolten, nicht aber die Produktivitätsgewinne (${p(f.productivity("2022-11-01"))}). In den Jahren danach lagen die Abschlüsse auch unter der rollierenden Inflation: November 2023 ${p(f.wage("2023-11-01"), true)} (rollierende Inflation ${p(f.inflation("2023-11-01"))}), November 2024 ${p(f.wage("2024-11-01"), true)} (${p(f.inflation("2024-11-01"))}) und November 2025 ${p(f.wage("2025-11-01"), true)} (${p(f.inflation("2025-11-01"))}). Dass sich die Reallöhne nach den Abschlüssen 2023 und 2024 dennoch erholten, liegt daran, dass die rollierende Inflation der aktuellen Teuerung hinterherläuft: Im November 2023 und 2024 lag die Inflationsrate gegenüber dem Vorjahresmonat mit ${p(f.cpi("2023-11-01"))} bzw. ${p(f.cpi("2024-11-01"))} bereits deutlich unter der rollierenden Inflation. 2025 zog die Teuerung hingegen wieder an (November 2025: ${p(f.cpi("2025-11-01"))}), sodass der Abschluss von ${p(f.wage("2025-11-01"), true)} die laufenden Preissteigerungen nicht mehr ausgleicht.

Zu beachten ist: Die Lohnentwicklung gibt die kollektivvertraglichen Mindestlöhne und nicht die Ist-Löhne wieder. Ist-Löhne sind Löhne, die sich ergeben, wenn mehr als kollektivvertraglich vereinbart bezahlt wird. Allerdings geben die Grafiken Auskunft über Veränderungen und nicht das Niveau, also die Höhe der Löhne. Dies ist deshalb wichtig, da im Großen und Ganzen die Ist-Löhne in einem ähnlichen Ausmaß wie die Kollektivvertragslöhne wachsen.
<div class="footer"></div>

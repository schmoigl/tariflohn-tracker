// Port of the Observable notebooks @wifo-viz/tarifloehne and d/662b7dbdbc98b5f9 ("Szenario fix").
// Library versions are pinned to what the notebooks used, so calculations and charts match the live site.
import * as aq from "npm:arquero@5.1.0";
import * as vega from "npm:vega@5.23.0";
import * as vegalite from "npm:vega-lite@5.6.0";
import * as vegaLiteApi from "npm:vega-lite-api@5.6.0";
import {Handler} from "npm:vega-tooltip@0.30.0";
import * as d3 from "npm:d3";
import * as Inputs from "npm:@observablehq/inputs";
import {html} from "npm:htl";
import writeXlsxFile from "npm:write-excel-file@4/browser";

const op = aq.op;

export const vl = vegaLiteApi.register(vega, vegalite, {
  config: {
    config: {
      view: {continuousWidth: 400, continuousHeight: 300},
      mark: {tooltip: null}
    }
  },
  init: (view) => {
    view.tooltip(new Handler().call);
  },
  view: {renderer: "canvas"}
});

export const indices = ["Tariflohnindex", "Produktivitätsindex", "Verbraucherpreisindex", "Benyaindex", "Reallohnindex"];

export const colors = [
  "#559e8f", // TLI
  "#72bb6f", // PROD
  "#559bd5", // VPI
  "#f3d039", // Benyaindex
  "#c3423f", // Reallohnindex
  "#12a7e7",
  "#96b428",
  "#559e8f",
  "#f3d039",
  "#559e8f",
  "#2d5b5e"
];

// --- Labels ------------------------------------------------------------------
// Data keys stay German (they are column names and input values); only what is shown is translated.

const i18n = {
  de: {
    series: {
      Tariflohnindex: "Tariflohnindex",
      Produktivitätsindex: "Produktivitätsindex",
      Verbraucherpreisindex: "Verbraucherpreisindex",
      Benyaindex: "Benyaindex",
      Reallohnindex: "Reallohnindex",
      rollierendeInflation: "Rollierende Inflation**",
      langfristigesProduktivitätswachstum: "Produktivitätsgewinne***",
      Lohnerhöhung: "Lohnerhöhung"
    },
    index: "Index",
    base: (from, to) => `Durchschnitt ${from} bis ${to} = 100`,
    change: "Veränderung des Index",
    changeSub: "im Vergleich zum Vorjahresmonat",
    real: "Reallohnentwicklung",
    realSub: "Tariflohn - Inflation",
    benya: "Benya-Formel",
    benyaSub: "Grundlage der Lohnforderungen",
    lines: "Linien",
    areas: "Flächen",
    tipIndexValue: "Indexwert",
    tipChange: "Veränderung",
    tipValue: "Wert",
    tipMonth: "Monat",
    footnotes: [
      "Q: Statistik Austria, Eigene Berechnungen",
      "* Produktivitätsindex wird aufgrund starker Schwankungen immer als gleitender Mittelwert (12 Monate) dargestellt.",
      "** Gleitender Mittelwert (12 Monate) um 3 Monate zeitverzögert um Stand bei Verhandlungen widerzuspiegeln.",
      "*** Gleitender Mittelwert über 48 Monate um langfristiges Produktivitätswachstum widerzuspiegeln.",
      "Tariflohnindex: Basis 2006 und 2016 verkettet",
      "Produktivitätsindex: Statistik Austria, Volkswirtschaftliche Gesamtrechnung (vierteljährlich, unbereinigt), WIFO-Datenbank; reales BIP je Erwerbstätigen bzw. je geleisteter Arbeitsstunde (Arbeitszeitvolumen), Quartalswerte auf Monate fortgeschrieben",
      "Verbraucherpreisindex: Gesamtindex Basis 2010, 2015 und 2020 verkettet, Gruppen VPI 2005 (COICOP 2018)"
    ],
    inputs: {
      sparte: "Tariflohn",
      groups: ["Insgesamt", "WKO-Systematik", "Kollektivverträge", "Gruppen"],
      index: "Index",
      smoothing: "Glättung*",
      movingAverages: "gleitende Mittelwerte",
      method: "Indexbasis",
      startYear: "Ausgangsjahr",
      startMonth: "Ausgangsmonat",
      values: "Werte",
      indexValue: "Indexwert",
      changeValue: "Veränderung",
      period: "Zeitraum",
      productivityPer: "Produktivität pro",
      perHour: "Arbeitsstunde",
      perPerson: "Erwerbstätigen",
      productivity: "Produktivitätsindex",
      cpi: "Verbraucherpreisindex"
    },
    download: {
      label: "Ausgewählte Daten herunterladen",
      title: "Excel-Datei (.xlsx)",
      month: "Monat",
      sheetChange: "Veränderung ggü. Vorjahr",
      sheetBenya: "Benya-Formel",
      sheetReal: "Reallohnentwicklung",
      period: "Zeitraum",
      to: "bis",
      base: "Indexbasis",
      smoothing: "Glättung",
      smoothingOn: "gleitender Mittelwert (12 Monate)",
      smoothingOff: "keine",
      sheetMainInfo: "Blatt Index / Veränderung",
      indexValues: "Indexwerte",
      yoy: "Veränderung gegenüber dem Vorjahresmonat",
      sheetBenyaInfo: "Blatt Benya-Formel",
      sheetRealInfo: "Blatt Reallohnentwicklung",
      vsBase: "Veränderung gegenüber der Indexbasis",
      downloaded: "Heruntergeladen",
      dateLocale: "de-AT"
    }
  },
  en: {
    series: {
      Tariflohnindex: "Collective wage index",
      Produktivitätsindex: "Productivity index",
      Verbraucherpreisindex: "Consumer price index",
      Benyaindex: "Benya index",
      Reallohnindex: "Real wage index",
      rollierendeInflation: "Rolling inflation**",
      langfristigesProduktivitätswachstum: "Productivity gains***",
      Lohnerhöhung: "Wage increase"
    },
    index: "Index",
    base: (from, to) => `Average ${from} to ${to} = 100`,
    change: "Change in the index",
    changeSub: "compared with the same month of the previous year",
    real: "Real wage development",
    realSub: "Collective wages - inflation",
    benya: "Benya formula",
    benyaSub: "Basis of wage demands",
    lines: "Lines",
    areas: "Areas",
    tipIndexValue: "Index value",
    tipChange: "Change",
    tipValue: "Value",
    tipMonth: "Month",
    footnotes: [
      "Source: Statistik Austria, own calculations",
      "* Due to strong fluctuations, the productivity index is always shown as a moving average (12 months).",
      "** Moving average (12 months), lagged by 3 months to reflect the state at the time of the negotiations.",
      "*** Moving average over 48 months to reflect long-term productivity growth.",
      "Collective wage index: base 2006 and 2016, chain-linked",
      "Productivity index: Statistik Austria, national accounts (quarterly, not adjusted), WIFO database; real GDP per person employed or per hour worked (volume of hours worked), quarterly values carried forward to months",
      "Consumer price index: overall index base 2010, 2015 and 2020, chain-linked; groups CPI 2005 (COICOP 2018)"
    ],
    inputs: {
      sparte: "Collective wages",
      groups: ["Total", "WKO classification", "Collective agreements", "Groups"],
      index: "Index",
      smoothing: "Smoothing*",
      movingAverages: "moving averages",
      method: "Index base",
      startYear: "Starting year",
      startMonth: "Starting month",
      values: "Values",
      indexValue: "Index value",
      changeValue: "Change",
      period: "Period",
      productivityPer: "Productivity per",
      perHour: "hour worked",
      perPerson: "person employed",
      productivity: "Productivity index",
      cpi: "Consumer price index"
    },
    download: {
      label: "Download selected data",
      title: "Excel file (.xlsx)",
      month: "Month",
      sheetChange: "Change on previous year",
      sheetBenya: "Benya formula",
      sheetReal: "Real wage development",
      period: "Period",
      to: "to",
      base: "Index base",
      smoothing: "Smoothing",
      smoothingOn: "moving average (12 months)",
      smoothingOff: "none",
      sheetMainInfo: "Sheet Index / Change",
      indexValues: "index values",
      yoy: "change compared with the same month of the previous year",
      sheetBenyaInfo: "Sheet Benya formula",
      sheetRealInfo: "Sheet Real wage development",
      vsBase: "change compared with the index base",
      downloaded: "Downloaded",
      dateLocale: "en-GB"
    }
  }
};

// Vega expression that maps the German key in `field` to its label (falls back to the key).
const labelExpr = (field, labels) =>
  Object.entries(labels).reduce((rest, [key, label]) => `${field} === ${JSON.stringify(key)} ? ${JSON.stringify(label)} : ${rest}`, field);

const locale = d3.timeFormatLocale({
  dateTime: "%A, der %e. %B %Y, %X",
  date: "%d.%m.%Y",
  time: "%H:%M:%S",
  periods: ["AM", "PM"],
  days: ["Sonntag", "Montag", "Dienstag", "Mittwoch", "Donnerstag", "Freitag", "Samstag"],
  shortDays: ["So", "Mo", "Di", "Mi", "Do", "Fr", "Sa"],
  months: ["Januar", "Februar", "März", "April", "Mai", "Juni", "Juli", "August", "September", "Oktober", "November", "Dezember"],
  shortMonths: ["Jan", "Feb", "Mär", "Apr", "Mai", "Jun", "Jul", "Aug", "Sep", "Okt", "Nov", "Dez"]
});

export const formatDate = locale.format("%b %Y");
export const parseDate = d3.timeParse("%Y-%m-%d");
const dateFormat = (lang) => (lang === "en" ? d3.timeFormat("%b %Y") : formatDate);

const germanTime = {
  dateTime: "%A %e %B %Y, %X",
  date: "%d/%m/%Y",
  time: "%H:%M:%S",
  periods: ["AM", "PM"],
  days: ["Montag", "Dienstag", "Mittwoch", "Donnerstag", "Freitag", "Samstag", "Sonntag"],
  shortDays: ["Mo", "Di", "Mi", "Do", "Fr", "Sa", "So"],
  months: ["Jänner", "Februar", "März", "April", "Mai", "Juni", "Juli", "August", "September", "Oktober", "November", "Dezember"],
  shortMonths: ["Jan", "Feb", "Mar", "Apr", "Mai", "Jun", "Jul", "Aug", "Sep", "Okt", "Nov", "Dez"]
};

// The main notebook used font "FFDaxPro", the scenario notebook "Century Gothic". German pages use German
// number and month formats; English pages Vega's default (en-US) formats.
export function makeConfig({font = "FFDaxPro", lang = "de"} = {}) {
  const time = lang === "de" ? germanTime : null;
  const number = lang === "de" ? {decimal: ",", thousands: ".", grouping: [3]} : {decimal: ".", thousands: ",", grouping: [3]};
  return {
    view: {stroke: "transparent"},
    facet: {spacing: 5},
    concat: {spacing: 25},
    font,
    title: {fontSize: 14, subtitleFontSize: 13, subtitlePadding: 6},
    axis: {labelFontSize: 12, titleFontSize: 12, titleFontWeight: "normal"},
    legend: {labelFontSize: 12, titleFontSize: 12, titleFontWeight: "normal"},
    mark: {fontSize: 12},
    locale: {
      number,
      ...(time ? {time} : {})
    },
    background: "transparent"
  };
}

// --- Inputs ------------------------------------------------------------------

// Inputs.select whose options are grouped into <optgroup>s (replaces @zzzev/grouped-dropdown-input).
// `groups` are consecutive slices of `options`, so the option order Inputs.select relies on is kept.
function groupedSelect(options, groups, {label}) {
  const input = Inputs.select(options, {label});
  const select = input.querySelector("select");
  const optionElements = [...select.options];
  let start = 0;
  for (const {label, size} of groups) {
    const optgroup = html`<optgroup label=${label}>`;
    optgroup.append(...optionElements.slice(start, start + size));
    select.append(optgroup);
    start += size;
  }
  return input;
}

// Two-thumb range slider (port of @mootari/range-slider, theme "Flat").
const themeFlat = `
:scope { color: #3b99fc; width: 240px; }
:scope {
  position: relative; display: inline-block;
  --thumb-size: 15px; --thumb-radius: calc(var(--thumb-size) / 2);
  padding: var(--thumb-radius) 0; margin: 2px; vertical-align: middle;
}
:scope .range-track {
  box-sizing: border-box; position: relative; height: 7px; background-color: hsl(0, 0%, 80%);
  overflow: visible; padding: 0 var(--thumb-radius);
}
:scope .range-track-zone { box-sizing: border-box; position: relative; }
:scope .range-select {
  box-sizing: border-box; position: relative; left: var(--range-min);
  width: calc(var(--range-max) - var(--range-min)); cursor: ew-resize;
  background: currentColor; height: 7px; border: inherit;
}
:scope .range-select:before {
  content: ""; position: absolute; width: 100%; height: var(--thumb-size); left: 0;
  top: calc(2px - var(--thumb-radius));
}
:scope .range-select:focus, :scope .thumb:focus { outline: none; }
:scope .thumb {
  box-sizing: border-box; position: absolute; width: var(--thumb-size); height: var(--thumb-size);
  background: #fcfcfc; top: -4px; border: 1px solid hsl(0,0%,55%);
  cursor: pointer; margin: 0;
}
:scope .thumb:active { box-shadow: inset 0 var(--thumb-size) #0002; }
:scope .thumb-min { left: calc(-1px - var(--thumb-radius)); }
:scope .thumb-max { right: calc(-1px - var(--thumb-radius)); }
`;

export function rangeSlider({min = 0, max = 1, step = "any", value: defaultValue = [min, max], color, label, format = (v) => v, separator = " … "}) {
  const scope = "scope-" + (performance.now() + Math.random()).toString(32).replace(".", "-");
  const clamp = (a, b, v) => (v < a ? a : v > b ? b : v);
  const sanitizer = html`<input type=range min=${min} max=${max} step=${step}>`;
  const controls = {};

  const slider = html`<div class=${`${scope} range-slider`} style=${{color, flex: "1 1 auto"}}>
  ${(controls.track = html`<div class="range-track">
    ${(controls.zone = html`<div class="range-track-zone">
      ${(controls.range = html`<div class="range-select" tabindex=0>
        ${(controls.min = html`<div class="thumb thumb-min" tabindex=0>`)}
        ${(controls.max = html`<div class="thumb thumb-max" tabindex=0>`)}
      `)}
    `)}
  `)}
  ${html`<style>${themeFlat.replace(/:scope\b/g, "." + scope)}`}
</div>`;
  // Fixed width, so the slider keeps its length whatever month names are shown.
  const output = html`<output style="flex: none; width: 150px; margin-left: 0.5em; white-space: nowrap;">`;
  // Same layout as Observable Inputs (label column on the left), using its CSS classes.
  const ns = Inputs.text().classList[0];
  const form = html`<form class=${ns}>${label == null ? null : html`<label>${label}</label>`}<div class=${`${ns}-input`}>${slider}${output}</div></form>`;
  form.onsubmit = (e) => e.preventDefault();

  let value = [];
  let changed = false;
  const sanitize = (a, b) => {
    a = isNaN(a) ? min : ((sanitizer.value = a), sanitizer.valueAsNumber);
    b = isNaN(b) ? max : ((sanitizer.value = b), sanitizer.valueAsNumber);
    return [Math.min(a, b), Math.max(a, b)];
  };
  const update = () => {
    const ratio = (v) => (v - min) / (max - min);
    slider.style.setProperty("--range-min", `${ratio(value[0]) * 100}%`);
    slider.style.setProperty("--range-max", `${ratio(value[1]) * 100}%`);
    output.value = value.map(format).join(separator);
  };
  const setValue = (vmin, vmax) => {
    const [pmin, pmax] = value;
    value = sanitize(vmin, vmax);
    update();
    if (pmin === value[0] && pmax === value[1]) return;
    form.dispatchEvent(new Event("input", {bubbles: true}));
    changed = true;
  };
  Object.defineProperty(form, "value", {get: () => [...value], set: ([a, b]) => ((value = sanitize(a, b)), update())});
  setValue(...defaultValue);

  const handlers = new Map([
    [controls.min, (dt, ov) => setValue(clamp(min, ov[1], ov[0] + dt * (max - min)), ov[1])],
    [controls.max, (dt, ov) => setValue(ov[0], clamp(ov[0], max, ov[1] + dt * (max - min)))],
    [controls.range, (dt, ov) => {
      const d = ov[1] - ov[0];
      const v = clamp(min, max - d, ov[0] + dt * (max - min));
      setValue(v, v + d);
    }]
  ]);
  const pointer = (e) => (e.touches ? e.touches[0] : e);
  const on = (e, fn) => e.split(" ").forEach((e) => document.addEventListener(e, fn, {passive: false}));
  const off = (e, fn) => e.split(" ").forEach((e) => document.removeEventListener(e, fn, {passive: false}));

  let initialX, initialV, target, dragging = false;
  function handleDrag(e) {
    if (!e.buttons && !e.touches) return handleDragStop();
    dragging = true;
    const w = controls.zone.getBoundingClientRect().width;
    e.preventDefault();
    handlers.get(target)((pointer(e).clientX - initialX) / w, initialV);
  }
  function handleDragStop() {
    off("mousemove touchmove", handleDrag);
    off("mouseup touchend", handleDragStop);
    if (changed) form.dispatchEvent(new Event("change", {bubbles: true}));
  }
  slider.ontouchstart = slider.onmousedown = (e) => {
    dragging = false;
    changed = false;
    if (!handlers.has(e.target)) return;
    on("mousemove touchmove", handleDrag);
    on("mouseup touchend", handleDragStop);
    e.preventDefault();
    e.stopPropagation();
    target = e.target;
    initialX = pointer(e).clientX;
    initialV = value.slice();
  };
  controls.track.onclick = (e) => {
    if (dragging) return;
    changed = false;
    const r = controls.zone.getBoundingClientRect();
    const v = min + clamp(0, 1, (pointer(e).clientX - r.left) / r.width) * (max - min);
    const [vmin, vmax] = value;
    const d = vmax - vmin;
    if (v < vmin) setValue(v, v + d);
    else if (v > vmax) setValue(v - d, v);
  };
  return form;
}

// --- Data --------------------------------------------------------------------

export function mergeData({VPI, TLI, PROD, Produktgruppe, Sparte, Sektor, Einheit}) {
  const tli = TLI.filter((e) => e.Sparte === Sparte);
  const prod = PROD.filter((d) => d.Sektor === Sektor && d.Einheit === Einheit);
  return VPI.filter((e) => e.Produktgruppe === Produktgruppe).map((d) => {
    const addTLI = tli.find((e) => e.Monat === d.Monat);
    const addPROD = prod.find((e) => e.Monat === d.Monat);
    return {...d, ...addTLI, ...addPROD};
  });
}

// Smoothing, rebasing and derived series; `Zeit` holds the first and last row index of the shown period.
// "Ausgangsjahr" averages rows with `row < baseLimit` (12 in the main notebook, i.e. 11 months; 13 in the scenario notebook).
export function vizData({merged, smooth, Zeit, Methode, baseLimit = 12}) {
  let temp = aq.from(merged);

  temp = smooth
    ? temp.derive({
        Produktivitätsindex: aq.rolling((d) => op.average(d.Produktivitätsindex), [-11, 0]),
        Verbraucherpreisindex: aq.rolling((d) => op.average(d.Verbraucherpreisindex), [-11, 0]),
        Tariflohnindex: aq.rolling((d) => op.average(d.Tariflohnindex), [-11, 0]),
        Lohnerhöhung: (d) => (d.Tariflohnindex - op.lag(d.Tariflohnindex, 12)) / op.lag(d.Tariflohnindex, 12),
        rollierendeInflation: (d) => (d.Verbraucherpreisindex - op.lag(d.Verbraucherpreisindex, 12)) / op.lag(d.Verbraucherpreisindex, 12)
      })
    : temp.derive({
        Produktivitätsindex: aq.rolling((d) => op.average(d.Produktivitätsindex), [-11, 0]),
        Verbraucherpreisindex: (d) => +d.Verbraucherpreisindex,
        Tariflohnindex: (d) => +d.Tariflohnindex,
        Lohnerhöhung: (d) => (d.Tariflohnindex - op.lag(d.Tariflohnindex, 12)) / op.lag(d.Tariflohnindex, 12),
        rollierendeInflation: (d) => (d.Verbraucherpreisindex - op.lag(d.Verbraucherpreisindex, 12)) / op.lag(d.Verbraucherpreisindex, 12)
      });

  temp = temp
    .derive({
      Benyaindex: (d) => d.Verbraucherpreisindex + d.Produktivitätsindex - 100,
      Reallohnindex: (d) => d.Tariflohnindex - d.Verbraucherpreisindex + 100
    })
    .derive({
      VeränderungProduktivitätsindex: (d) => (d.Produktivitätsindex - op.lag(d.Produktivitätsindex, 12)) / op.lag(d.Produktivitätsindex, 12),
      VeränderungVerbraucherpreisindex: (d) => (d.Verbraucherpreisindex - op.lag(d.Verbraucherpreisindex, 12)) / op.lag(d.Verbraucherpreisindex, 12),
      VeränderungTariflohnindex: (d) => (d.Tariflohnindex - op.lag(d.Tariflohnindex, 12)) / op.lag(d.Tariflohnindex, 12),
      VeränderungBenyaindex: (d) => (d.Benyaindex - op.lag(d.Benyaindex, 12)) / op.lag(d.Benyaindex, 12),
      VeränderungReallohnindex: (d) => (d.Reallohnindex - op.lag(d.Reallohnindex, 12)) / op.lag(d.Reallohnindex, 12),
      rollierendeInflation: aq.rolling((d) => op.average(d.rollierendeInflation), [-11, 0])
    })
    .derive({row: () => op.row_number()})
    .derive({
      rollierendeInflation: (d) => op.lag(d.rollierendeInflation, 3),
      langfristigesProduktivitätswachstum: aq.rolling((d) => op.average(d.VeränderungProduktivitätsindex), [-47, 0])
    })
    .filter(aq.escape((d) => d.row >= Zeit[0] + 1 && d.row <= Zeit[1] + 1))
    .derive({row: () => op.row_number()});

  temp = (Methode === "Basisjahr" ? temp.groupby({key: `d => d.row < ${baseLimit}`}) : temp.groupby({key: (d) => d.row == 1}))
    .derive({
      meanProduktivitätsindex: (d) => op.mean(d.Produktivitätsindex),
      meanVerbraucherpreisindex: (d) => op.mean(d.Verbraucherpreisindex),
      meanTariflohnindex: (d) => op.mean(d.Tariflohnindex)
    })
    .ungroup()
    .derive({
      Produktivitätsindex: (d) => (d.Produktivitätsindex / op.first_value(d.meanProduktivitätsindex)) * 100,
      Verbraucherpreisindex: (d) => (d.Verbraucherpreisindex / op.first_value(d.meanVerbraucherpreisindex)) * 100,
      Tariflohnindex: (d) => (d.Tariflohnindex / op.first_value(d.meanTariflohnindex)) * 100
    })
    .derive({
      Benyaindex: (d) => d.Verbraucherpreisindex + d.Produktivitätsindex - 100,
      Reallohnindex: (d) => d.Tariflohnindex - d.Verbraucherpreisindex + 100
    });

  return temp;
}

const changeColumns = {
  Produktivitätsindex: (d) => d.VeränderungProduktivitätsindex,
  Verbraucherpreisindex: (d) => d.VeränderungVerbraucherpreisindex,
  Tariflohnindex: (d) => d.VeränderungTariflohnindex,
  Benyaindex: (d) => d.VeränderungBenyaindex,
  Reallohnindex: (d) => d.VeränderungReallohnindex
};

const formelColumns = ["langfristigesProduktivitätswachstum", "rollierendeInflation", "Lohnerhöhung"];

// `maxPROD` hides productivity values after the last month with data (main notebook only).
function dropLateProd(table, maxPROD) {
  return maxPROD === undefined
    ? table
    : table.filter(aq.escape((d) => !(d.key == "Produktivitätsindex" && d.Monat > maxPROD)));
}

export function indexData(viz, selected, maxPROD) {
  const t = viz
    .select(selected.concat("Monat"))
    .fold(selected)
    .filter(aq.escape((d) => !isNaN(d.value)));
  return dropLateProd(t, maxPROD);
}

export function changeData(viz, selected, maxPROD) {
  const t = viz
    .derive(changeColumns)
    .select(selected.concat("Monat").concat("row"))
    .fold(selected)
    .filter(aq.escape((d) => !isNaN(d.value)));
  return dropLateProd(t, maxPROD);
}

export const flatIndexData = (viz) => viz.select(indices.concat("Monat")).fold(indices);
export const flatChangeData = (viz) => viz.derive(changeColumns).select(formelColumns.concat("Monat")).fold(formelColumns);

// --- Charts ------------------------------------------------------------------

const ruleAt = (y) => vl.markRule({strokeWidth: 1}).transform(vl.calculate(`${y}`).as("zero")).encode(vl.y().fieldQ("zero"));

const xAxis = {
  title: null,
  format: "%b %y",
  minExtent: 40,
  grid: false,
  labelPadding: 10,
  labelOverlap: true,
  labelBound: true,
  labelSeparation: 5
};

const yAxis = (input) => ({
  title: null,
  domain: false,
  labelPadding: 10,
  minExtent: 40,
  ticks: false,
  labelOverlap: true,
  labelBound: true,
  labelSeparation: 5,
  format: input.axisFormat,
  gridDash: input.gridDash,
  grid: false
});

function makeLines(input, selected, t) {
  const lines = vl
    .markLine({point: {fill: "transparent", size: 200}})
    .transform(vl.calculate(labelExpr("datum.key", t.series)).as("label"))
    .encode(
      vl.x().fieldT("Monat").axis({...xAxis, labelAngle: -0}),
      vl.y().fieldQ("value").axis(yAxis(input)).scale({zero: false, nice: false}),
      vl.color()
        .fieldN("key")
        .legend({orient: "top-left", symbolType: "stroke", title: null, symbolSize: 200, values: selected, labelExpr: labelExpr("datum.label", t.series)})
        .scale({domain: indices, range: colors}),
      vl.tooltip([
        {field: "label", title: t.index},
        {field: "value", title: t.tipIndexValue, format: input.tipFormat},
        {field: "Monat", title: t.tipMonth, type: "temporal", format: "%b %y"}
      ])
    );

  const text = vl
    .markText({xOffset: 30, fontSize: 15})
    .transform(
      vl.window(vl.row_number().as("row")),
      vl.joinaggregate({op: "max", field: "row", as: "max"}).groupby("key"),
      vl.filter("datum.row == datum.max"),
      vl.calculate("(datum.value - 100) / 100").as("value2")
    )
    .encode(
      vl.x().fieldT("Monat"),
      vl.y().fieldQ("value"),
      vl.text().fieldQ(input.textValue).format("+,.1%"),
      vl.color().fieldN("key").scale({domain: indices, range: colors})
    );

  return vl.layer(lines, text);
}

function makeFormel(input, wide, t) {
  const lineData = input.inputData.filter(aq.escape((d) => input.variablesLine.includes(d.key)));
  const areaData = input.inputData
    .filter(aq.escape((d) => input.variablesArea.includes(d.key)))
    .derive({MonatTT: (d) => op.lag(d.Monat, 3)})
    .derive({MonatTT: (d) => op.lag(d.MonatTT, 3)});
  const domain = [...indices, "rollierendeInflation", "langfristigesProduktivitätswachstum", "Lohnerhöhung"];

  const lines = vl
    .markLine({point: {fill: "transparent", size: 200}, opacity: 1})
    .transform(vl.calculate(labelExpr("datum.key", t.series)).as("label"))
    .encode(
      vl.x().fieldT("Monat").axis(xAxis),
      vl.y().fieldQ("value").axis(yAxis(input)).scale({zero: false, nice: false}),
      vl.color()
        .fieldN("key")
        .legend({
          orient: wide ? "bottom" : "none",
          legendX: 225,
          legendY: 30,
          direction: "vertical",
          symbolOpacity: 1,
          title: t.lines,
          symbolSize: 200,
          symbolType: "stroke",
          values: ["Lohnerhöhung"],
          labelExpr: labelExpr("datum.label", t.series)
        })
        .scale({domain, range: colors}),
      vl.tooltip([
        {field: "label", title: t.tipChange},
        {field: "value", title: t.tipValue, format: "+,.1%"},
        {field: "Monat", title: t.tipMonth, type: "temporal", format: "%b %y"}
      ])
    )
    .data(lineData);

  const area = vl
    .markArea({opacity: 0.4})
    .transform(vl.calculate(labelExpr("datum.key", t.series)).as("label"))
    .encode(
      vl.x().fieldT("Monat"),
      vl.y().fieldQ("value"),
      vl.fill()
        .fieldN("key")
        .legend({
          orient: wide ? "bottom" : "none",
          direction: "vertical",
          symbolType: "square",
          legendX: 225,
          legendY: 70,
          title: t.areas,
          symbolSize: 200,
          values: ["rollierendeInflation", "langfristigesProduktivitätswachstum"],
          labelExpr: labelExpr("datum.label", t.series)
        })
        .scale({domain, range: colors}),
      vl.tooltip([
        {field: "label", title: t.tipChange},
        {field: "value", title: t.tipValue, format: "+,.1%"},
        {field: "MonatTT", title: t.tipMonth, type: "temporal", format: "%b %y"}
      ])
    )
    .data(areaData);

  return vl.layer(area, lines, ruleAt(0).data(lineData));
}

function makeReallohn(input, wide, t) {
  const lineData = input.inputData.filter(aq.escape((d) => input.variablesLine.includes(d.key)));
  const areaData = input.inputData
    .filter(aq.escape((d) => input.variablesArea.includes(d.key)))
    .derive({value: (d) => (d.key === "Verbraucherpreisindex" ? 100 - (d.value - 100) : d.value)});

  const lines = vl
    .markLine({point: {fill: "transparent", size: 200}, opacity: 1})
    .transform(vl.calculate("(datum.value - 100) / 100").as("value"), vl.calculate(labelExpr("datum.key", t.series)).as("label"))
    .encode(
      vl.x().fieldT("Monat").axis(xAxis),
      vl.y().fieldQ("value").axis(yAxis(input)).scale({zero: false, nice: false}),
      vl.color()
        .fieldN("key")
        .legend({
          orient: wide ? "bottom" : "none",
          legendX: 225,
          legendY: 30,
          direction: "vertical",
          symbolOpacity: 1,
          title: t.lines,
          symbolSize: 200,
          symbolType: "stroke",
          labelLimit: 1000,
          values: ["Reallohnindex"],
          labelExpr: labelExpr("datum.label", t.series)
        })
        .scale({domain: indices, range: colors}),
      vl.tooltip([
        {field: "label", title: t.index},
        {field: "value", title: t.tipValue, format: ",.1%"},
        {field: "Monat", title: t.tipMonth, type: "temporal", format: "%b %y"}
      ])
    )
    .data(lineData);

  const area = vl
    .markArea({opacity: 0.4})
    .transform(vl.calculate("(datum.value - 100) / 100").as("value"), vl.calculate(labelExpr("datum.key", t.series)).as("label"))
    .encode(
      vl.x().fieldT("Monat"),
      vl.y().fieldQ("value"),
      vl.fill()
        .fieldN("key")
        .legend({
          orient: wide ? "bottom" : "none",
          direction: "vertical",
          symbolType: "square",
          legendX: 225,
          legendY: 70,
          title: t.areas,
          symbolSize: 200,
          labelLimit: 1000,
          values: ["Tariflohnindex", "Verbraucherpreisindex"],
          labelExpr: labelExpr("datum.label", t.series)
        })
        .scale({domain: indices, range: colors}),
      vl.tooltip([
        {field: "label", title: t.index},
        {field: "value", title: t.tipValue, format: ",.1%"},
        {field: "Monat", title: t.tipMonth, type: "temporal", format: "%b %y"}
      ])
    )
    .data(areaData);

  return vl.layer(area, lines, ruleAt(0).data(lineData));
}

// Logo with source and footnotes (i18n[lang].footnotes) below the main chart (also in the xlsx download).
function makeLogo(logoUrl, footnotes) {
  const corners = [{y: 0, x: 0}, {y2: 1, x2: 1}];
  return vl.layer(
    vl
      .markImage({align: "left", baseline: "middle", clip: false, height: 24, width: 100, xOffset: -40, yOffset: -50})
      .data(corners)
      .encode(vl.x().fieldQ("x").axis(null), vl.y().fieldQ("y").axis(null), vl.url().value(logoUrl), vl.href().value("https://www.wifo.ac.at/"))
      .width(10)
      .height(20),
    vl
      .markText({xOffset: -40, yOffset: -20, align: "left"})
      .data(corners)
      .encode(
        vl.x().fieldQ("x").axis(null),
        vl.y().fieldQ("y").axis(null),
        vl.text().value(footnotes)
      )
      .width(20)
      .height(20)
  );
}

// Main panel ("Index" or "Veränderung") above the Benya-Formel and Reallohnentwicklung panels.
export function renderTracker({viz, selected, Index, Methode, startIndexDate, endIndexDate, maxPROD, logoUrl, config, lang = "de", wide = window.innerWidth > 900}) {
  const t = i18n[lang];
  const lines = vl
    .layer(makeLines({axisFormat: ",.0f", tipFormat: ",.1f", gridDash: null, textValue: "value2"}, selected, t), ruleAt(100))
    .data(indexData(viz, selected, maxPROD))
    .width(wide ? 680 : 280)
    .height(wide ? 320 : 220)
    .title({
      text: t.index,
      subtitle: Methode === "Basisjahr" ? t.base(startIndexDate, endIndexDate) : startIndexDate + " = 100",
      align: "left",
      anchor: "start"
    });

  const changes = vl
    .layer(ruleAt(0), makeLines({axisFormat: "+,.0%", tipFormat: "+,.1%", gridDash: null, textValue: "value"}, selected, t))
    .data(changeData(viz, selected, maxPROD))
    .width(wide ? 680 : 280)
    .height(wide ? 320 : 220)
    .title({text: t.change, subtitle: t.changeSub, align: "left", anchor: "start"});

  const real = makeReallohn(
    {axisFormat: "+,.0%", variablesLine: ["Reallohnindex"], variablesArea: ["Tariflohnindex", "Verbraucherpreisindex"], inputData: flatIndexData(viz)},
    wide,
    t
  )
    .width(wide ? 330 : 200)
    .height(wide ? 200 : 120)
    .title({text: t.real, subtitle: t.realSub, align: "left", anchor: "start"});

  const formel = makeFormel(
    {
      axisFormat: "+,.0%",
      variablesLine: ["Lohnerhöhung"],
      variablesArea: ["rollierendeInflation", "langfristigesProduktivitätswachstum"],
      inputData: flatChangeData(viz)
    },
    wide,
    t
  )
    .width(wide ? 330 : 200)
    .height(wide ? 200 : 120)
    .title({text: t.benya, subtitle: t.benyaSub, align: "left", anchor: "start"});

  const panels = (wide ? vl.hconcat(formel, real) : vl.vconcat(formel, real)).resolve({legend: {fill: "independent", color: "independent"}});

  return vl
    .vconcat(vl.hconcat(vl.vconcat(Index === "Index" ? lines : changes)), panels, ...(logoUrl ? [makeLogo(logoUrl, t.footnotes)] : []))
    .config(config)
    .render({renderer: "svg"});
}

// --- Page helpers --------------------------------------------------------------

// Choice between a few options, shown as a row of buttons with the selected one highlighted
// (styled via .button-radio in style.css). `options` is a list of [label, value] pairs.
function buttonRadio(options, {label, value}) {
  const input = Inputs.radio(new Map(options), {label, value});
  input.classList.add("button-radio");
  return input;
}

// Colors each checkbox like its series in the charts (drawn via CSS variables in style.css);
// light colors get a dark check mark.
function colorCheckboxes(input, palette) {
  input.querySelectorAll("input[type=checkbox]").forEach((box, i) => {
    box.style.setProperty("--box-color", palette[i]);
    box.style.setProperty("--mark-color", d3.lab(palette[i]).l > 75 ? "#333" : "#fff");
  });
  return input;
}

// Controls of the main tracker, with the labels and defaults of the notebook.
// Values stay German (they select data); labels follow `lang`.
export function trackerInputs({TLI, VPI, PROD, lang = "de"}) {
  const t = i18n[lang].inputs;
  const sparten = [...new Set(TLI.map((d) => d.Sparte))];
  const months = [...new Set(VPI.map((d) => d.Monat))].sort();
  const start = parseDate(months[0]);
  const end = parseDate(months[months.length - 1]);
  const formatMonth = dateFormat(lang);
  return {
    Sparte: groupedSelect(
      sparten,
      [
        {label: t.groups[0], size: 1},
        {label: t.groups[1], size: 71},
        {label: t.groups[2], size: 52},
        {label: t.groups[3], size: sparten.length - 124}
      ],
      {label: t.sparte}
    ),
    checkboxes: colorCheckboxes(
      Inputs.checkbox(indices, {
        label: t.index,
        value: ["Tariflohnindex", "Produktivitätsindex", "Verbraucherpreisindex"],
        format: (key) => i18n[lang].series[key]
      }),
      colors
    ),
    Glättung: colorCheckboxes(
      Inputs.checkbox(["gleitende Mittelwerte"], {label: t.smoothing, value: ["gleitende Mittelwerte"], format: () => t.movingAverages}),
      ["#2d5b5e"]
    ),
    Methode: buttonRadio(
      [
        [t.startYear, "Basisjahr"],
        [t.startMonth, "Rollierend"]
      ],
      {label: t.method, value: "Basisjahr"}
    ),
    Index: buttonRadio(
      [
        [t.indexValue, "Index"],
        [t.changeValue, "Veränderung"]
      ],
      {label: t.values, value: "Index"}
    ),
    Zeit: rangeSlider({
      min: 24,
      max: d3.timeMonth.count(start, end),
      step: 1,
      format: (d) => formatMonth(d3.timeMonth.offset(start, d)),
      separator: " → ",
      color: "#2d5b5e",
      label: t.period
    }),
    Einheit: buttonRadio(
      [
        [t.perHour, "Produktivitätsindex je geleisteter Arbeitsstunde"],
        [t.perPerson, "Produktivitätsindex je Erwerbstätigen"]
      ],
      {label: t.productivityPer, value: "Produktivitätsindex je geleisteter Arbeitsstunde"}
    ),
    Sektor: Inputs.select(new Set(PROD.map((d) => d.Sektor)), {label: t.productivity, value: "Gesamt (VGR-Daten; Alle Sektoren)"}),
    Produktgruppe: Inputs.select(new Set(VPI.map((d) => d.Produktgruppe)), {label: t.cpi, value: "Gesamt"})
  };
}

// Data and settings of the main tracker for the current selection; shared by the chart and the download.
export function trackerState({TLI, VPI, PROD, Sparte, checkboxes, Glättung, Methode, Index, Zeit, Einheit, Sektor, Produktgruppe, lang = "de"}) {
  const formatDate = dateFormat(lang);
  const merged = mergeData({VPI, TLI, PROD, Produktgruppe, Sparte, Sektor, Einheit});
  const months = merged.map((d) => d.Monat);
  // Zeit counts months from the first VPI month of any group (the slider's start, see trackerInputs);
  // VPI groups cover different periods, so translate the selected months into rows of this group.
  const allMonths = [...new Set(VPI.map((d) => d.Monat))].sort();
  const [from, to] = Zeit.map((i) => allMonths[i]);
  const first = Math.max(0, months.findIndex((m) => m >= from));
  const last = months.findLastIndex((m) => m <= to);
  const rows = [first, last];
  const smooth = Glättung.includes("gleitende Mittelwerte");
  return {
    viz: vizData({merged, smooth, Zeit: rows, Methode}),
    selected: checkboxes,
    Index,
    Methode,
    smooth,
    startIndexDate: formatDate(parseDate(months[first])),
    endIndexDate: formatDate(parseDate(months[first + 11])),
    period: [months[first], months[last]].map((m) => formatDate(parseDate(m))),
    maxPROD: d3.max(PROD, (d) => d.Monat),
    selection: {Sparte, Sektor, Einheit, Produktgruppe},
    lang
  };
}

// Main tracker chart (notebook @wifo-viz/tarifloehne, cell "display").
export function trackerChart(state, logoUrl) {
  return renderTracker({...state, logoUrl, config: makeConfig({lang: state.lang})});
}

// "Metaller-Verhandlungen" scenario (notebook d/662b7dbdbc98b5f9). Six wage rounds, from October (month
// before the November round, index base) to the data cut-off. The window is fixed because the story text in
// index.md / en/index.md is written for it: the figures in the text come from scenarioFacts, but the
// wording (months named, "matched the Benya formula", ...) must be checked when moving `from`/`to`.
export function scenarioData({TLI, VPI, PROD, from = "2020-10-01", to = "2026-08-01"}) {
  const merged = mergeData({
    VPI,
    TLI,
    PROD,
    Produktgruppe: "Gesamt",
    Sparte: "Fachverband Bergwerke und Stahl",
    Sektor: "Gesamt (VGR-Daten; Alle Sektoren)",
    Einheit: "Produktivitätsindex je geleisteter Arbeitsstunde"
  });
  const first = merged.findIndex((d) => d.Monat === from);
  const Zeit = [first, merged.findIndex((d) => d.Monat === to)];
  const months = merged.map((d) => d.Monat);
  return {viz: vizData({merged, smooth: false, Zeit, Methode: "Rollierend", baseLimit: 13}), Zeit, months};
}

// Values quoted in the scenario story, as shares (0.032 = 3.2%), read from the same table as the chart.
export function scenarioFacts({viz}) {
  const rows = viz.objects();
  const at = (month) => rows.find((d) => d.Monat === month);
  const last = rows[rows.length - 1];
  return {
    // growth since the index base (chart panel "Index")
    growth: (key, month = last.Monat) => (at(month)[key] - 100) / 100,
    // real wage vs. index base (panel "Reallohnentwicklung")
    real: (month = last.Monat) => (at(month).Reallohnindex - 100) / 100,
    // components of the Benya formula (panel "Benya-Formel")
    wage: (month) => at(month).Lohnerhöhung,
    inflation: (month) => at(month).rollierendeInflation,
    productivity: (month) => at(month).langfristigesProduktivitätswachstum,
    // CPI change vs. the same month of the previous year
    cpi: (month) => at(month).VeränderungVerbraucherpreisindex
  };
}

// Percentages for the story text: "32,4%" (de) or "32.4 percent" (en); `sign` adds "+" / "–".
export function pct(value, {lang = "de", sign = false} = {}) {
  const abs = Math.abs(value * 100).toFixed(1);
  const prefix = value < 0 && Math.abs(value * 100) >= 0.05 ? "–" : sign ? "+" : "";
  return lang === "de" ? `${prefix}${abs.replace(".", ",")}%` : `${prefix}${abs} percent`;
}

export function scenarioChart({viz, Zeit, months}, {lang = "de"} = {}) {
  const formatDate = dateFormat(lang);
  return renderTracker({
    viz,
    selected: ["Tariflohnindex", "Verbraucherpreisindex"],
    Index: "Index",
    Methode: "Rollierend",
    startIndexDate: formatDate(parseDate(months[Zeit[0]])),
    endIndexDate: formatDate(parseDate(months[Zeit[0] + 12])),
    lang,
    config: makeConfig({font: "Century Gothic", lang})
  });
}

// --- Download ------------------------------------------------------------------

const xlsxHeader = (value) => ({value, fontWeight: "bold"});
const xlsxMonth = (month) => ({value: new Date(month), type: Date, format: "mmm yyyy"});
const xlsxNumber = (value, format) => (value == null || Number.isNaN(value) ? null : {value, type: Number, format});

// One row per month and one column per series, from folded {Monat, key, value} rows.
function wideSheet(rows, columns, format, monthLabel, transform = (v) => v) {
  const byMonth = d3.group(rows, (d) => d.Monat);
  return [
    [xlsxHeader(monthLabel), ...columns.map(([, label]) => xlsxHeader(label))],
    ...[...byMonth].map(([month, values]) => [
      xlsxMonth(month),
      ...columns.map(([key]) => xlsxNumber(transform(values.find((d) => d.key === key)?.value), format))
    ])
  ];
}

// The values shown in the three panels of the main tracker, plus the settings that produced them.
function trackerSheets({viz, selected, Index, Methode, smooth, startIndexDate, endIndexDate, period, maxPROD, selection, lang = "de"}) {
  const {series: labels, base: baseText, footnotes, download: t} = i18n[lang];
  const column = (key) => [key, labels[key]];
  const series = indices.filter((key) => selected.includes(key)).map(column);
  const main =
    Index === "Index"
      ? {sheet: "Index", data: wideSheet(indexData(viz, selected, maxPROD).objects(), series, "0.0", t.month)}
      : {sheet: t.sheetChange, data: wideSheet(changeData(viz, selected, maxPROD).objects(), series, "0.0%", t.month)};
  const base = Methode === "Basisjahr" ? baseText(startIndexDate, endIndexDate) : `${startIndexDate} = 100`;
  const info = [
    [lang === "en" ? "Collective Wage Tracker" : "Tariflohn-Tracker", "WIFO, https://data-science.wifo.ac.at/tariflohntracker/"],
    [labels.Tariflohnindex, selection.Sparte],
    [labels.Verbraucherpreisindex, selection.Produktgruppe],
    [labels.Produktivitätsindex, `${selection.Sektor}, ${selection.Einheit}`],
    [t.period, `${period[0]} ${t.to} ${period[1]}`],
    [t.base, base],
    [t.smoothing, smooth ? t.smoothingOn : t.smoothingOff],
    [t.sheetMainInfo, Index === "Index" ? t.indexValues : t.yoy],
    [t.sheetBenyaInfo, t.yoy],
    [t.sheetRealInfo, t.vsBase],
    [t.downloaded, new Date().toLocaleDateString(t.dateLocale)],
    [],
    ...footnotes.map((note) => [note])
  ];
  return [
    {sheet: "Info", data: info.map((row) => (row.length === 2 ? [xlsxHeader(row[0]), row[1]] : row)), columns: [{width: 28}, {width: 60}]},
    {...main, columns: [{width: 12}, ...series.map(() => ({width: 22}))], stickyRowsCount: 1},
    {
      sheet: t.sheetBenya,
      data: wideSheet(
        flatChangeData(viz).objects(),
        ["Lohnerhöhung", "rollierendeInflation", "langfristigesProduktivitätswachstum"].map(column),
        "0.0%",
        t.month
      ),
      columns: [{width: 12}, {width: 22}, {width: 22}, {width: 22}],
      stickyRowsCount: 1
    },
    {
      sheet: t.sheetReal,
      data: wideSheet(
        flatIndexData(viz).objects(),
        ["Tariflohnindex", "Verbraucherpreisindex", "Reallohnindex"].map(column),
        "0.0%",
        t.month,
        (v) => (v == null ? v : (v - 100) / 100)
      ),
      columns: [{width: 12}, {width: 22}, {width: 22}, {width: 22}],
      stickyRowsCount: 1
    }
  ];
}

// Button that downloads the currently displayed values of the main tracker as .xlsx.
export function downloadButton(state, {label = i18n[state.lang ?? "de"].download.label} = {}) {
  const icon = html`<svg width="12" height="12" viewBox="0 0 12 12" fill="none" stroke="currentColor" stroke-width="1.5" aria-hidden="true">
    <path d="M6 1v7M3 5l3 3 3-3M1 10.5h10"/>
  </svg>`;
  const button = html`<button type="button" class="download-button" title=${i18n[state.lang ?? "de"].download.title}>${icon}${label}</button>`;
  button.onclick = async () => {
    button.disabled = true;
    try {
      const name = state.selection.Sparte.replace(/[^\p{L}\p{N}]+/gu, "-").replace(/^-|-$/g, "");
      await writeXlsxFile(trackerSheets(state)).toFile(`Tariflohn-Tracker_${name}_${new Date().toISOString().slice(0, 10)}.xlsx`);
    } finally {
      button.disabled = false;
    }
  };
  return button;
}

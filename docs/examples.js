// Example time series, relative to the 2000 total (1 = level of 2000)
// - source: data_rev1_2000-2024.rds, recompute if the final data change
const EXAMPLES = {"cocoa": {"years": [2000, 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024], "Low": [0.003, 0.003, 0.003, 0.002, 0.002, 0.002, 0.002, 0.002, 0.002, 0.002, 0.002, 0.001, 0.001, 0.001, 0.001, 0.001, 0.001, 0.001, 0.001, 0.001, 0.001, 0.001, 0.001, 0.001, 0.001], "Medium": [0.172, 0.198, 0.206, 0.211, 0.162, 0.141, 0.133, 0.115, 0.124, 0.127, 0.129, 0.13, 0.099, 0.082, 0.086, 0.072, 0.074, 0.076, 0.053, 0.057, 0.057, 0.056, 0.057, 0.057, 0.055], "High": [0.826, 0.713, 0.761, 0.81, 0.869, 0.952, 0.988, 1.061, 1.026, 0.967, 1.017, 1.197, 1.214, 1.291, 1.377, 1.564, 1.454, 1.809, 1.843, 2.004, 2.044, 2.175, 2.193, 1.981, 1.993]}, "banana": {"years": [2000, 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024], "Low": [0.342, 0.344, 0.349, 0.348, 0.344, 0.343, 0.347, 0.346, 0.343, 0.338, 0.382, 0.39, 0.395, 0.395, 0.394, 0.38, 0.38, 0.38, 0.375, 0.374, 0.382, 0.378, 0.364, 0.343, 0.335], "Medium": [0.658, 0.669, 0.673, 0.671, 0.69, 0.69, 0.678, 0.677, 0.698, 0.926, 1.447, 1.661, 1.975, 2.018, 2.12, 2.195, 2.2, 2.296, 2.349, 2.242, 2.262, 2.35, 2.444, 2.49, 2.501], "High": [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.094, 0.193, 0.215, 0.225, 0.242, 0.245, 0.248, 0.256, 0.259, 0.433, 0.438, 0.452, 0.473, 0.545, 0.611]}, "palm": {"years": [2000, 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024], "Low": [0.021, 0.02, 0.019, 0.019, 0.019, 0.019, 0.02, 0.021, 0.02, 0.019, 0.021, 0.023, 0.023, 0.025, 0.024, 0.024, 0.03, 0.034, 0.037, 0.039, 0.04, 0.038, 0.039, 0.043, 0.037], "Medium": [0.252, 0.289, 0.299, 0.302, 0.307, 0.314, 0.344, 0.354, 0.377, 0.393, 0.407, 0.411, 0.419, 0.418, 0.392, 0.392, 0.394, 0.384, 0.387, 0.388, 0.411, 0.42, 0.431, 0.346, 0.354], "High": [0.728, 0.826, 0.847, 0.859, 0.849, 0.857, 0.875, 0.939, 0.968, 1.062, 1.172, 1.293, 1.42, 1.579, 1.758, 1.88, 2.003, 2.085, 2.137, 2.217, 2.257, 2.309, 2.37, 2.246, 2.234]}};

// Draws a stacked bar chart (Low / Medium / High intensity) as inline SVG
// - colors: { Low, Medium, High, axis, text }
// - yMax: fixed upper limit, so several charts can share one axis
function drawExampleChart(container, series, colors, yMax) {
  const width = 320, height = 170;
  const margin = { top: 8, right: 16, bottom: 22, left: 28 };
  const plotWidth = width - margin.left - margin.right;
  const plotHeight = height - margin.top - margin.bottom;
  const years = series.years;
  const barStep = plotWidth / years.length;
  const yScale = value => margin.top + plotHeight - (value / yMax) * plotHeight;

  let svg = `<svg viewBox="0 0 ${width} ${height}" role="img" aria-hidden="true" style="width:100%;height:auto;display:block">`;

  for (let tick = 0; tick <= Math.floor(yMax); tick++) {
    const y = yScale(tick);
    const dash = tick === 1 ? ' stroke-dasharray="3 3"' : "";
    svg += `<line x1="${margin.left}" x2="${width - margin.right}" y1="${y}" y2="${y}" stroke="${colors.axis}"${dash} stroke-width="${tick === 1 ? 1.2 : 0.6}"/>`;
    svg += `<text x="${margin.left - 6}" y="${y + 4}" text-anchor="end" font-size="11" fill="${colors.text}">${tick}×</text>`;
  }

  years.forEach((year, i) => {
    let stackTop = 0;
    for (const level of ["Low", "Medium", "High"]) {
      const value = series[level][i];
      if (value <= 0) continue;
      const yTop = yScale(stackTop + value);
      const barHeight = yScale(stackTop) - yTop;
      svg += `<rect x="${margin.left + i * barStep + 1}" y="${yTop}" width="${barStep - 2}" height="${barHeight}" fill="${colors[level]}"/>`;
      stackTop += value;
    }
    if (year === 2000 || year === 2012 || year === 2024) {
      svg += `<text x="${margin.left + (i + 0.5) * barStep}" y="${height - 6}" text-anchor="middle" font-size="11" fill="${colors.text}">${year}</text>`;
    }
  });

  container.innerHTML = svg + "</svg>";
}

// Language switch: ?lang=en, saved choice, or browser language
function setLanguage(lang) {
  document.documentElement.lang = lang;
  document.querySelectorAll("[data-set-lang]").forEach(button =>
    button.setAttribute("aria-pressed", button.dataset.setLang === lang));
  try { localStorage.setItem("lang", lang); } catch (e) {}
}
function initLanguage() {
  let lang = new URLSearchParams(location.search).get("lang");
  if (!lang) { try { lang = localStorage.getItem("lang"); } catch (e) {} }
  if (!lang) { lang = (navigator.language || "de").startsWith("de") ? "de" : "en"; }
  setLanguage(lang);
  document.querySelectorAll("[data-set-lang]").forEach(button =>
    button.addEventListener("click", () => setLanguage(button.dataset.setLang)));
}

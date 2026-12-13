# TRANSPORT ANALYTICS DASHBOARD
# Static HTML dashboard using Base R

accident <- read.csv("data/rta_cleaned.csv", stringsAsFactors = FALSE)

read_data <- function(path) {
  if (file.exists(path)) {
    read.csv(path, stringsAsFactors = FALSE)
  } else {
    data.frame(Message = paste("File not found:", path))
  }
}

severity <- read_data("output/severity_summary.csv")
weather <- read_data("output/weather_summary.csv")
road <- read_data("output/road_surface_summary.csv")
days <- read_data("output/day_of_week_summary.csv")
causes <- read_data("output/accident_cause_summary.csv")
models <- read_data("output/model_comparison.csv")
significance <- read_data("output/logistic_significance_test.csv")

escape_html <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

make_table <- function(d, limit = 100) {
  if (is.null(d) || nrow(d) == 0) return("<p>No data available.</p>")
  d <- head(d, limit)
  headers <- paste0("<th>", escape_html(names(d)), "</th>", collapse = "")
  rows <- apply(d, 1, function(r) {
    paste0("<tr>", paste0("<td>", escape_html(r), "</td>", collapse = ""), "</tr>")
  })
  paste0("<div class='table-wrap'><table><thead><tr>", headers,
         "</tr></thead><tbody>", paste(rows, collapse = ""),
         "</tbody></table></div>")
}

make_image <- function(path, title) {
  if (file.exists(path)) {
    paste0("<div class='chart-box'><h3>", title,
           "</h3><img src='", path, "'></div>")
  } else {
    paste0("<div class='chart-box'><h3>", title,
           "</h3><p>Chart image not available.</p></div>")
  }
}

make_explorer_table <- function(d) {
  headers <- paste0("<th>", escape_html(names(d)), "</th>", collapse = "")
  rows <- apply(d, 1, function(r) {
    paste0("<tr>", paste0("<td>", escape_html(r), "</td>", collapse = ""), "</tr>")
  })

  paste0(
    "<div class='explorer-controls'>",
    "<input type='search' id='explorerSearch' placeholder='Search all records...'>",
    "<label>Rows per page: ",
    "<select id='pageSize'>",
    "<option>10</option><option selected>25</option>",
    "<option>50</option><option>100</option><option>300</option>",
    "</select></label></div>",
    "<div class='table-wrap'><table id='explorerTable'>",
    "<thead><tr>", headers, "</tr></thead>",
    "<tbody id='explorerRows'>", paste(rows, collapse = ""), "</tbody>",
    "</table></div>",
    "<div class='pagination'>",
    "<span id='tableInfo'>Loading records...</span>",
    "<div><button id='prevPage'>Previous</button>",
    "<button id='nextPage'>Next</button></div></div>"
  )
}

total_records <- nrow(accident)
total_features <- ncol(accident)
severe_records <- sum(
  accident$Accident_severity %in% c("Fatal injury", "Serious Injury"),
  na.rm = TRUE
)

severe_percent <- round(severe_records / total_records * 100, 2)

page <- paste0(
"<!DOCTYPE html>
<html lang='en'>
<head>
<meta charset='UTF-8'>
<meta name='viewport' content='width=device-width, initial-scale=1.0'>
<title>Transport Analytics Dashboard</title>
<style>
:root {
  --blue: #173b70;
  --blue2: #285ca8;
  --red: #d94343;
  --yellow: #f2c94c;
  --white: #ffffff;
  --background: #f3f5f9;
  --text: #243247;
  --muted: #778397;
}
* { box-sizing: border-box; }
body {
  margin: 0;
  font-family: Arial, sans-serif;
  background: var(--background);
  color: var(--text);
}
.sidebar {
  width: 250px;
  height: 100vh;
  background: var(--blue);
  color: white;
  position: fixed;
  left: 0;
  top: 0;
  padding: 22px 14px;
  overflow-y: auto;
}
.brand {
  font-size: 21px;
  font-weight: bold;
  padding: 8px 12px 25px;
  border-bottom: 1px solid rgba(255,255,255,.2);
}
.brand small {
  display: block;
  font-size: 11px;
  color: #d5e2f5;
  margin-top: 6px;
  letter-spacing: 1px;
}
.menu-label {
  color: #c2d1e8;
  font-size: 11px;
  font-weight: bold;
  letter-spacing: 1.5px;
  margin: 28px 12px 10px;
}
.nav-btn {
  display: block;
  width: 100%;
  padding: 14px 13px;
  border: 0;
  border-radius: 8px;
  background: transparent;
  color: white;
  text-align: left;
  font-size: 14px;
  font-weight: bold;
  cursor: pointer;
  margin: 5px 0;
}
.nav-btn:hover, .nav-btn.active {
  background: var(--blue2);
}
.main {
  margin-left: 250px;
  min-height: 100vh;
}
.topbar {
  height: 66px;
  background: white;
  border-bottom: 1px solid #e5e9f0;
  display: flex;
  justify-content: space-between;
  align-items: center;
  padding: 0 30px;
}
.topbar strong { color: var(--blue); }
.topbar span { color: var(--muted); font-size: 13px; }
.content { padding: 28px 30px; }
.page { display: none; }
.page.active { display: block; }
.page-heading {
  display: flex;
  justify-content: space-between;
  align-items: center;
  gap: 15px;
  margin-bottom: 22px;
}
h1 { margin: 0 0 8px; font-size: 27px; }
.subtitle { color: var(--muted); font-size: 14px; }
.tag {
  background: #fff3c4;
  color: #725500;
  padding: 9px 13px;
  border-radius: 7px;
  font-size: 12px;
  font-weight: bold;
}
.cards {
  display: grid;
  grid-template-columns: repeat(4, minmax(150px, 1fr));
  gap: 15px;
  margin-bottom: 22px;
}
.card {
  background: white;
  padding: 20px;
  border-radius: 12px;
  border: 1px solid #e6eaf0;
  border-left: 5px solid var(--blue);
  box-shadow: 0 2px 5px rgba(20,40,70,.05);
}
.card.red { border-left-color: var(--red); }
.card.yellow { border-left-color: var(--yellow); }
.card.blue { border-left-color: var(--blue2); }
.card-label { color: var(--muted); font-size: 13px; font-weight: bold; }
.card-number { font-size: 27px; font-weight: bold; margin: 17px 0 7px; }
.card-note { font-size: 12px; color: var(--muted); }
.panel {
  background: white;
  border: 1px solid #e6eaf0;
  border-radius: 12px;
  padding: 22px;
  margin-bottom: 20px;
  box-shadow: 0 2px 5px rgba(20,40,70,.04);
}
.panel h2 { margin: 0 0 16px; font-size: 18px; }
.panel h3 { font-size: 15px; }
.two-col {
  display: grid;
  grid-template-columns: 1.4fr 1fr;
  gap: 18px;
}
.chart-grid {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 18px;
}
.chart-box {
  background: white;
  border: 1px solid #e6eaf0;
  border-radius: 10px;
  padding: 17px;
  margin-bottom: 15px;
  min-width: 0;
}
.chart-box img { width: 100%; height: auto; }
.table-wrap { overflow-x: auto; }
.explorer-controls {
  display:flex; justify-content:space-between; align-items:center;
  gap:12px; flex-wrap:wrap; margin:15px 0;
}
.explorer-controls input {
  padding:11px; border:1px solid #ccd5e2; border-radius:7px;
  width: min(350px, 100%); font-size:14px;
}
.explorer-controls select {
  padding:9px; border:1px solid #ccd5e2; border-radius:7px;
  margin-left:7px;
}
.pagination {
  display:flex; justify-content:space-between; align-items:center;
  gap:12px; flex-wrap:wrap; margin-top:15px;
  color:#778397; font-size:13px;
}
.pagination button {
  background:#173b70; color:white; border:0; padding:9px 14px;
  border-radius:6px; cursor:pointer; margin-left:5px;
}
.pagination button:disabled { opacity:.4; cursor:not-allowed; }
table { border-collapse: collapse; width: 100%; font-size: 13px; }
th, td { border-bottom: 1px solid #e8ecf2; padding: 11px; text-align: left; }
th { background: #edf2fa; color: var(--blue); }
tr:hover td { background: #f8faff; }
.notice {
  background: #fff7d9;
  border-left: 4px solid var(--yellow);
  padding: 15px;
  border-radius: 7px;
  line-height: 1.6;
}
.download {
  display: inline-block;
  background: var(--blue);
  color: white;
  text-decoration: none;
  padding: 11px 16px;
  border-radius: 7px;
  margin: 5px 5px 5px 0;
  font-size: 13px;
}
.footer { color: var(--muted); font-size: 12px; padding: 20px 0; }
@media(max-width:900px) {
  .sidebar { width: 200px; }
  .main { margin-left: 200px; }
  .cards { grid-template-columns: repeat(2, 1fr); }
  .two-col, .chart-grid { grid-template-columns: 1fr; }
}
@media(max-width:600px) {
  .sidebar { position: relative; width: 100%; height: auto; }
  .main { margin-left: 0; }
  .cards { grid-template-columns: 1fr 1fr; }
  .content { padding: 15px; }
}
</style>
</head>
<body>

<aside class='sidebar'>
  <div class='brand'>TRANSPORT
    <small>ANALYTICS PLATFORM</small>
  </div>
  <div class='menu-label'>DASHBOARD</div>
  <button class='nav-btn active' onclick=\"showPage('overview',this)\">? &nbsp; Overview</button>
  <button class='nav-btn' onclick=\"showPage('explore',this)\">? &nbsp; Explore Dataset</button>
  <div class='menu-label'>ANALYTICS</div>
  <button class='nav-btn' onclick=\"showPage('analysis',this)\">? &nbsp; Accident Analysis</button>
  <button class='nav-btn' onclick=\"showPage('models',this)\">? &nbsp; Predictive Models</button>
  <button class='nav-btn' onclick=\"showPage('forecast',this)\">? &nbsp; Forecast</button>
  <div class='menu-label'>MANAGEMENT</div>
  <button class='nav-btn' onclick=\"showPage('reports',this)\">? &nbsp; Reports</button>
</aside>

<div class='main'>
<header class='topbar'>
  <strong>Transport Analytics / Dashboard</strong>
  <span>PC25 | Industry Analytics Project</span>
</header>

<div class='content'>

<section class='page active' id='overview'>
  <div class='page-heading'>
    <div><h1>Dashboard Overview</h1>
    <div class='subtitle'>Road Traffic Accident Analytics and Predictive Dashboard</div></div>
    <div class='tag'>DATA OVERVIEW</div>
  </div>
  <div class='cards'>
    <div class='card blue'><div class='card-label'>Total Accident Records</div>
      <div class='card-number'>", format(total_records, big.mark=","), "</div>
      <div class='card-note'>Records in the cleaned dataset</div></div>
    <div class='card yellow'><div class='card-label'>Dataset Features</div>
      <div class='card-number'>", total_features, "</div>
      <div class='card-note'>Available dataset columns</div></div>
    <div class='card red'><div class='card-label'>Severe Accident Records</div>
      <div class='card-number'>", format(severe_records, big.mark=","), "</div>
      <div class='card-note'>Fatal and serious injury records</div></div>
    <div class='card'><div class='card-label'>Severe Record Share</div>
      <div class='card-number'>", severe_percent, "%</div>
      <div class='card-note'>Share within this dataset</div></div>
  </div>
  <div class='two-col'>
    <div class='panel'><h2>Accident Severity Overview</h2>",
      make_table(severity),
      make_image("figures/accident_severity.png", "Accident Severity Distribution"),
    "</div>
    <div class='panel'><h2>Key Dataset Information</h2>
      <p><b>Dataset:</b> Road Traffic Accident Dataset</p>
      <p><b>Records:</b> ", format(total_records, big.mark=","), "</p>
      <p><b>Features:</b> ", total_features, "</p>
      <p><b>Analysis:</b> Accident severity, weather, road conditions, day of week, and predictive modelling.</p>
      <div class='notice'>The dashboard presents patterns found in the available dataset. These records do not automatically represent accident risk in the general population.</div>
    </div>
  </div>
</section>

<section class='page' id='explore'>
  <div class='page-heading'><div><h1>Explore Dataset</h1>
    <div class='subtitle'>Preview of the cleaned road traffic accident dataset</div></div>
    <div class='tag'>DATA EXPLORER</div></div>
  <div class='panel'><h2>Cleaned Dataset Preview (First 100 Records)</h2>",
    make_explorer_table(accident),
    "<p><a class='download' href='data/rta_cleaned.csv' download>Download Cleaned Dataset</a></p>
  </div>
</section>

<section class='page' id='analysis'>
  <div class='page-heading'><div><h1>Accident Analysis</h1>
    <div class='subtitle'>Explore accident patterns across different conditions</div></div>
    <div class='tag'>DESCRIPTIVE ANALYSIS</div></div>
  <div class='chart-grid'>
    <div class='panel'><h2>Weather Conditions</h2>",
      make_table(weather),
      make_image("figures/weather_conditions.png", "Weather Distribution"),
    "</div>
    <div class='panel'><h2>Road Surface Conditions</h2>",
      make_table(road),
      make_image("figures/road_surface.png", "Road Surface Distribution"),
    "</div>
    <div class='panel'><h2>Accidents by Day</h2>",
      make_table(days),
      make_image("figures/accidents_by_day.png", "Accidents by Day of Week"),
    "</div>
    <div class='panel'><h2>Recorded Accident Causes</h2>",
      make_table(causes),
    "</div>
  </div>
</section>

<section class='page' id='models'>
  <div class='page-heading'><div><h1>Predictive Models</h1>
    <div class='subtitle'>Comparison and evaluation of logistic regression models</div></div>
    <div class='tag'>MODEL EVALUATION</div></div>
  <div class='panel'><h2>Model Performance Comparison</h2>",
    make_table(models),
    "<div class='notice'>The weighted model improves severe-case recall in the current test split, but it also produces more false positives. Results are exploratory and should not be treated as operational predictions.</div>
  </div>
  <div class='panel'><h2>Statistical Significance Results</h2>",
    make_table(significance),
    make_image("figures/logistic_significance.png", "Logistic Regression Significance"),
  "</div>
</section>

<section class='page' id='forecast'>
  <div class='page-heading'>
    <div><h1>Accident Forecasting</h1>
    <div class='subtitle'>Time-series planning and forecast readiness</div></div>
    <div class='tag'>FORECAST CENTER</div>
  </div>

  <div class='cards'>
    <div class='card red'>
      <div class='card-label'>Forecast Status</div>
      <div class='card-number'>Pending</div>
      <div class='card-note'>Time-series data required</div>
    </div>
    <div class='card blue'>
      <div class='card-label'>Required Frequency</div>
      <div class='card-number'>Monthly</div>
      <div class='card-note'>At least 48 observations</div>
    </div>
    <div class='card yellow'>
      <div class='card-label'>Alternative Frequency</div>
      <div class='card-number'>Quarterly</div>
      <div class='card-note'>At least 24 observations</div>
    </div>
    <div class='card'>
      <div class='card-label'>Forecast Output</div>
      <div class='card-number'>Not Ready</div>
      <div class='card-note'>No validated forecast values yet</div>
    </div>
  </div>

  <div class='panel'>
    <h2>Forecast Availability</h2>
    <div class='notice'>
      The current Road Traffic Accident dataset does not contain a complete date or month field that can support a reliable monthly or quarterly time series. A forecast will only be generated after a suitable time-based dataset is prepared and validated.
    </div>
  </div>

  <div class='two-col'>
    <div class='panel'>
      <h2>Required Forecast Data</h2>
      <table>
        <tr><th>Requirement</th><th>Description</th></tr>
        <tr><td>Date field</td><td>Complete date for each accident record</td></tr>
        <tr><td>Time interval</td><td>Monthly or quarterly aggregation</td></tr>
        <tr><td>Target variable</td><td>Total recorded accidents per period</td></tr>
        <tr><td>Historical records</td><td>At least 48 monthly or 24 quarterly observations</td></tr>
        <tr><td>Validation</td><td>Compare forecast with held-out observations</td></tr>
      </table>
    </div>
    <div class='panel'>
      <h2>Potential Forecasting Methods</h2>
      <p><b>Holt-Winters:</b> Can model level, trend, and seasonality when supported by the data.</p>
      <p><b>ARIMA:</b> A time-series method for modelling patterns in historical observations.</p>
      <p><b>Baseline Forecast:</b> A simple reference method for evaluating more advanced forecasts.</p>
      <div class='notice'>These are candidate methods only. No model has been fitted or evaluated for this page yet.</div>
    </div>
  </div>

  <div class='panel'>
    <h2>Forecast Development Workflow</h2>
    <div class='cards'>
      <div class='card blue'><div class='card-label'>STEP 1</div><h3>Collect Data</h3><p>Obtain dated accident records.</p></div>
      <div class='card yellow'><div class='card-label'>STEP 2</div><h3>Aggregate</h3><p>Calculate accident totals per month or quarter.</p></div>
      <div class='card red'><div class='card-label'>STEP 3</div><h3>Train Model</h3><p>Fit an appropriate time-series method.</p></div>
      <div class='card'><div class='card-label'>STEP 4</div><h3>Evaluate</h3><p>Check forecast errors using held-out data.</p></div>
    </div>
  </div>
</section>

<section class='page' id='reports'>
  <div class='page-heading'><div><h1>Reports and Downloads</h1>
    <div class='subtitle'>Access available project datasets and analysis outputs</div></div>
    <div class='tag'>PROJECT FILES</div></div>
  <div class='panel'><h2>Available Files</h2>
    <a class='download' href='data/rta_cleaned.csv' download>Cleaned Dataset</a>
    <a class='download' href='output/model_comparison.csv' download>Model Comparison</a>
    <a class='download' href='output/severity_summary.csv' download>Severity Summary</a>
    <a class='download' href='output/weather_summary.csv' download>Weather Summary</a>
    <a class='download' href='output/road_surface_summary.csv' download>Road Surface Summary</a>
    <a class='download' href='output/day_of_week_summary.csv' download>Day Summary</a>
    <a class='download' href='output/accident_cause_summary.csv' download>Accident Causes</a>
  </div>
</section>

<div class='footer'>PC25 Transport Analytics Project | Academic use only</div>
</div>
</div>

<script>
function showPage(pageId, button) {
  document.querySelectorAll('.page').forEach(function(p) {
    p.classList.remove('active');
  });
  document.querySelectorAll('.nav-btn').forEach(function(b) {
    b.classList.remove('active');
  });
  document.getElementById(pageId).classList.add('active');
  if (button) button.classList.add('active');
}
const explorerBody = document.getElementById('explorerRows');
if (explorerBody) {
  const allRows = Array.from(explorerBody.querySelectorAll('tr'));
  const searchBox = document.getElementById('explorerSearch');
  const pageSizeBox = document.getElementById('pageSize');
  const info = document.getElementById('tableInfo');
  const previous = document.getElementById('prevPage');
  const next = document.getElementById('nextPage');
  let currentPage = 1;
  let filteredRows = allRows;

  function renderExplorer() {
    const pageSize = Number(pageSizeBox.value);
    const totalPages = Math.max(1, Math.ceil(filteredRows.length / pageSize));
    currentPage = Math.min(currentPage, totalPages);

    allRows.forEach(row => row.style.display = 'none');

    const start = (currentPage - 1) * pageSize;
    const end = Math.min(start + pageSize, filteredRows.length);

    filteredRows.slice(start, end).forEach(row => {
      row.style.display = '';
    });

    info.textContent = filteredRows.length === 0
      ? 'No matching records found'
      : 'Showing ' + (start + 1) + '?' + end +
        ' of ' + filteredRows.length + ' records';

    previous.disabled = currentPage <= 1;
    next.disabled = currentPage >= totalPages;
  }

  searchBox.addEventListener('input', function() {
    const query = this.value.toLowerCase();
    filteredRows = allRows.filter(row =>
      row.textContent.toLowerCase().includes(query)
    );
    currentPage = 1;
    renderExplorer();
  });

  pageSizeBox.addEventListener('change', function() {
    currentPage = 1;
    renderExplorer();
  });

  previous.addEventListener('click', function() {
    if (currentPage > 1) currentPage--;
    renderExplorer();
  });

  next.addEventListener('click', function() {
    currentPage++;
    renderExplorer();
  });

  renderExplorer();
}
</script>
</body>
</html>"
)

writeLines(page, "transport_dashboard.html", useBytes = TRUE)
cat("DASHBOARD CREATED SUCCESSFULLY\n")
cat("Records:", total_records, "\n")
cat("Features:", total_features, "\n")



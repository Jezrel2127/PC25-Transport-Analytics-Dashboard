$file = ".\build_dashboard.R"
$content = Get-Content $file -Raw

$start = $content.IndexOf("<section class='page' id='forecast'>")
$end = $content.IndexOf("<section class='page' id='reports'>")

if ($start -lt 0 -or $end -lt 0 -or $end -le $start) {
    Write-Host "ERROR: Forecast section not found. Original file unchanged."
    exit
}

$newSection = @"
<section class='page' id='forecast'>
  <div class='page-heading'>
    <div><h1>Accident Forecasting</h1>
    <div class='subtitle'>US road accident monthly time-series analysis (2016–2023)</div></div>
    <div class='tag'>FORECAST CENTER</div>
  </div>

  <div class='cards'>
    <div class='card blue'><div class='card-label'>Historical Records</div>
      <div class='card-number'>7.72 Million</div><div class='card-note'>US accident records</div></div>
    <div class='card yellow'><div class='card-label'>Monthly Observations</div>
      <div class='card-number'>87</div><div class='card-note'>January 2016 – March 2023</div></div>
    <div class='card red'><div class='card-label'>Test Period</div>
      <div class='card-number'>12 Months</div><div class='card-note'>Held-out evaluation data</div></div>
    <div class='card'><div class='card-label'>Better Test Baseline</div>
      <div class='card-number'>Seasonal Naive</div><div class='card-note'>Lower test errors than regression</div></div>
  </div>

  <div class='panel'>
    <h2>Forecast Dataset and Availability</h2>
    <div class='notice'>
      This analysis uses the separate US_Accidents_March23.csv dataset.
      It contains 87 monthly observations from January 2016 to March 2023.
      The Addis Ababa RTA dataset remains the source for the dashboard's
      accident analysis. Both datasets are analyzed separately and are not combined.
    </div>
  </div>

  <div class='panel'>
    <h2>Model Evaluation – 12-Month Test Set</h2>
    <table>
      <tr><th>Model</th><th>MAE</th><th>RMSE</th><th>Evaluation</th></tr>
      <tr><td>Regression Model</td><td>138,615.00</td><td>158,404.10</td><td>Higher prediction error</td></tr>
      <tr><td>Seasonal Naive Baseline</td><td>46,403.83</td><td>60,523.31</td><td>Lower prediction error</td></tr>
    </table>
    <div class='notice'>
      The Seasonal Naive baseline performed better than regression on the
      held-out test data using both MAE and RMSE. The regression model is
      therefore not the preferred forecasting method.
    </div>
  </div>

  <div class='two-col'>
    <div class='panel'>
      <h2>Six-Month Historical Projection</h2>
      <table>
        <tr><th>Month</th><th>Projected Accidents</th></tr>
        <tr><td>April 2023</td><td>95,275</td></tr>
        <tr><td>May 2023</td><td>151,216</td></tr>
        <tr><td>June 2023</td><td>163,645</td></tr>
        <tr><td>July 2023</td><td>246,854</td></tr>
        <tr><td>August 2023</td><td>239,296</td></tr>
        <tr><td>September 2023</td><td>261,047</td></tr>
      </table>
      <p>These are exploratory regression projections, not validated operational forecasts.</p>
    </div>
    <div class='panel'>
      <h2>Forecast Methodology</h2>
      <p><b>Data preparation:</b> Monthly accident totals aggregated using Start_Time.</p>
      <p><b>Training:</b> First 75 monthly observations.</p>
      <p><b>Testing:</b> Last 12 monthly observations.</p>
      <p><b>Regression:</b> Log-transformed accident count with trend and monthly seasonality.</p>
      <p><b>Baseline:</b> Seasonal Naive using the corresponding month from the previous year.</p>
      <p><b>Evaluation:</b> Mean Absolute Error (MAE) and Root Mean Squared Error (RMSE).</p>
    </div>
  </div>

  <div class='panel'>
    <h2>Forecast Limitations</h2>
    <div class='notice'>
      The source dataset ends in March 2023. The April–September 2023 projections
      are historical exploratory estimates, not current forecasts for 2026 or 2027.
      US accident records may not represent accident patterns in other countries.
    </div>
  </div>
</section>

"@

$content = $content.Substring(0, $start) + $newSection + $content.Substring($end)
Set-Content -Path $file -Value $content -Encoding UTF8
Write-Host "Forecast section successfully updated."

from pathlib import Path

path = Path("presentation/graphics/5C.html")
html = path.read_text(encoding="utf-8")

style = """
<style>
  body {
    margin: 0;
    padding: 3vh 5vw;
    box-sizing: border-box;
    height: 100vh;
    background: white;
    font-family: Arial, sans-serif;
    display: flex;
    flex-direction: column;
  }

  h1 {
    font-size: clamp(24px, 3vw, 48px);
    color: #222;
    margin: 0 0 1vh 0;
  }

  .plotly.html-widget {
    flex: 1;
    min-height: 0;
    width: 100% !important;
    height: auto !important;
  }
</style>
"""

script = """
<script>
function resizePlot() {
  const plot = document.querySelector('.plotly.html-widget');

  if (plot && plot._fullLayout) {
    Plotly.relayout(plot, {
      width: plot.clientWidth,
      height: plot.clientHeight
    });
  }
}

window.addEventListener('load', () => {
  setTimeout(resizePlot, 500);
});

window.addEventListener('resize', resizePlot);
</script>
"""

html = html.replace("</head>", style + "</head>", 1)

html = html.replace("<body>", "<body><h1>Looking Beneath Broad Categories</h1>", 1)

html = html.replace("</body>", script + "</body>", 1)

path.write_text(html, encoding="utf-8")

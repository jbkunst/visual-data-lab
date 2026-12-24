function () {
  const chart = this;
  const panel = chart.container;
  let pointer = null;
  let lastSent = 0;

  function move(event, final) {
    if (event.pointerId !== pointer) return;
    const position = chart.pointer.normalize(event);
    const bound = value => Number(Math.max(0, Math.min(10, value)).toFixed(4));
    const x = bound(chart.xAxis[0].toValue(position.chartX));
    const y = bound(chart.yAxis[0].toValue(position.chartY));
    for (const other of Highcharts.charts) {
      const series = other && other.get('movable');
      if (series) series.points[0].update({x, y}, true, false);
    }
    if (final || performance.now() - lastSent >= 100) {
      Shiny.setInputValue('drag_position', {x, y}, {priority: 'event'});
      lastSent = performance.now();
    }
  }

  panel.addEventListener('pointerdown', event => {
    const point = chart.get('movable').points[0];
    const position = chart.pointer.normalize(event);
    const dx = position.chartX - chart.plotLeft - point.plotX;
    const dy = position.chartY - chart.plotTop - point.plotY;
    if (Math.hypot(dx, dy) > 12) return;
    pointer = event.pointerId;
    panel.setPointerCapture(pointer);
    event.preventDefault();
  });
  panel.addEventListener('pointermove', event => move(event, false));
  panel.addEventListener('pointerup', event => {
    move(event, true);
    if (event.pointerId === pointer) pointer = null;
  });
  panel.addEventListener('lostpointercapture', () => { pointer = null; });
}

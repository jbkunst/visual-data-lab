function () {
  const chart = this;
  const panel = chart.container;
  let pointer = null;
  let start;

  function move(event) {
    if (event.pointerId !== pointer) return;
    const position = chart.pointer.normalize(event);
    const bound = value => Number(Math.max(0, Math.min(10, value)).toFixed(4));
    const x = bound(chart.xAxis[0].toValue(position.chartX));
    const y = bound(chart.yAxis[0].toValue(position.chartY));
    showPoint(x, y);
    return {x, y};
  }

  function showPoint(x, y) {
    for (const other of Highcharts.charts) {
      const series = other && other.get('movable');
      if (series) series.points[0].update({x, y}, true, false);
    }
  }

  panel.addEventListener('pointerdown', event => {
    if (pointer !== null || event.button !== 0) return;
    const point = chart.get('movable').points[0];
    const position = chart.pointer.normalize(event);
    const dx = position.chartX - chart.plotLeft - point.plotX;
    const dy = position.chartY - chart.plotTop - point.plotY;
    if (Math.hypot(dx, dy) > 12) return;
    start = {x: point.x, y: point.y};
    pointer = event.pointerId;
    panel.setPointerCapture(pointer);
    event.preventDefault();
  });
  panel.addEventListener('pointermove', move);
  panel.addEventListener('pointerup', event => {
    if (event.pointerId !== pointer) return;
    const position = move(event);
    pointer = null;
    Shiny.setInputValue('drag_position', position, {priority: 'event'});
  });
  panel.addEventListener('lostpointercapture', event => {
    if (event.pointerId !== pointer) return;
    pointer = null;
    showPoint(start.x, start.y);
  });
}

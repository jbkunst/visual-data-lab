// Canvas backing resolution is exactly 28×28. CSS only enlarges its display.
document.addEventListener('DOMContentLoaded', () => {
  const canvas = document.getElementById('digit-canvas');
  const context = canvas.getContext('2d', { willReadFrequently: true });
  const status = document.getElementById('drawing-status');
  let drawing = false;
  let previous = null;
  const clear = () => { context.fillStyle = '#000'; context.fillRect(0, 0, 28, 28); };
  clear();
  function paint(event) {
    const box = canvas.getBoundingClientRect();
    const point = [(event.clientX - box.left) * 28 / box.width,
      (event.clientY - box.top) * 28 / box.height];
    const erase = document.querySelector('input[name="tool"]:checked')?.value === 'erase';
    context.strokeStyle = context.fillStyle = erase ? '#000' : '#fff';
    context.lineWidth = erase ? 3 : 1.8;
    context.lineCap = context.lineJoin = 'round';
    context.beginPath();
    if (previous) {
      context.moveTo(...previous); context.lineTo(...point); context.stroke();
    } else {
      context.arc(...point, context.lineWidth / 2, 0, 2 * Math.PI); context.fill();
    }
    previous = point;
    status.textContent = 'Drawing changed · press Predict to update.';
  }
  canvas.addEventListener('pointerdown', event => {
    event.preventDefault(); drawing = true; previous = null;
    canvas.setPointerCapture(event.pointerId); paint(event);
  });
  canvas.addEventListener('pointermove', event => { if (drawing) paint(event); });
  for (const name of ['pointerup', 'pointercancel', 'lostpointercapture']) {
    canvas.addEventListener(name, () => { drawing = false; previous = null; });
  }
  document.getElementById('clear').addEventListener('click', () => {
    clear(); status.textContent = 'Draw or load a test image.';
  });
  document.getElementById('predict').addEventListener('click', () => {
    const rgba = context.getImageData(0, 0, 28, 28).data;
    const pixels = Array.from({ length: 784 }, (_, i) => rgba[i * 4] / 255);
    Shiny.setInputValue('drawing', pixels, { priority: 'event' });
    status.textContent = 'Submitted image · edit and predict again to update.';
  });
  Shiny.addCustomMessageHandler('load-digit', payload => {
    const image = context.createImageData(28, 28);
    payload.pixels.forEach((value, i) => {
      image.data[i * 4] = image.data[i * 4 + 1] = image.data[i * 4 + 2] = Math.round(value * 255);
      image.data[i * 4 + 3] = 255;
    });
    context.putImageData(image, 0, 0);
    status.textContent = payload.caption;
  });
  Shiny.addCustomMessageHandler('reset-drawing', caption => {
    clear(); status.textContent = caption;
  });
  document.addEventListener('click', event => {
    const row = event.target.closest('[data-digit-id]');
    if (row) Shiny.setInputValue('inspect', Number(row.dataset.digitId), { priority: 'event' });
  });
  // Hover is a temporary visual ring; click keeps a server-side selection.
  document.addEventListener('pointerover', event => {
    const row = event.target.closest('[data-digit-id]');
    if (!row) return;
    const chart = Highcharts.charts.find(chart => chart && chart.renderTo.closest('#map'));
    if (!chart) return;
    chart.get('hovered').setData([[Number(row.dataset.x), Number(row.dataset.y)]]);
  });
  document.addEventListener('pointerout', event => {
    const row = event.target.closest('[data-digit-id]');
    if (!row || row.contains(event.relatedTarget)) return;
    const chart = Highcharts.charts.find(chart => chart && chart.renderTo.closest('#map'));
    if (chart) chart.get('hovered').setData([]);
  });
});

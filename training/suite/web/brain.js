/** The map of all channels, with the connections of the selected one. */

import {$, esc, html, number, show} from "./dom.js";

const GAIN = "31, 111, 80", LOSS = "184, 74, 57";
const NONE = "#cbd4ce", EDITED = "#c26d1f", DARK = "#111b15";
const CONCEPT = [["Belirsiz veya ölçülmedi", NONE], ["Örneklemde artış", "#1a6b4b"], ["Örneklemde azalış", "#b84a39"]];

/** What the colours of the map can show: amounts with a unit, or classes with a colour. `of` finds the value of every
 *  channel, unless it has not been measured. */
export const MAPS = {
  output: {name: "Konum katkısı / Çıkış katsayısı", unit: "", of: data => data.position?.terms ?? data.overview.largest},
  active: {name: "Ölçülen aktivasyon", unit: "%", of: data => data.behavior?.maps.active},
  impact: {name: "Ölçülen kapatma etkisi", unit: " CP", of: data => data.behavior?.maps.impact},
  saturated: {name: "Ölçülen doygunluk", unit: "%", of: data => data.behavior?.maps.saturated},
  king: {name: "İlişki · Şah çevresi", classes: CONCEPT, of: data => data.behavior?.maps.concepts[0]},
  center: {name: "İlişki · Merkez", classes: CONCEPT, of: data => data.behavior?.maps.concepts[1]},
  pawns: {name: "İlişki · Geçer piyon", classes: CONCEPT, of: data => data.behavior?.maps.concepts[2]},
  phase: {name: "Katsayı · Materyal grubu", of: data => data.overview.phase, classes: [["Çıkışsız", NONE],
    ["23–32 taş", "#2563eb"], ["11–22 taş", "#16a34a"], ["2–10 taş", "#d97706"], ["Eşit", "#8b9299"]]},
  piece: {name: "Katsayı · Pozitif taş girişi", of: data => data.overview.piece, classes: [["Yok", NONE],
    ["Piyon", "#16a34a"], ["At", "#0891b2"], ["Fil", "#2563eb"], ["Kale", "#7c3aed"], ["Vezir", "#db2777"],
    ["Şah", "#dc2626"], ["Eşit", "#8b9299"]]},
  side: {name: "Katsayı · Perspektif toplamı", of: data => data.overview.side, classes: [["Çıkışsız", NONE],
    ["Sırası gelen büyük", "#1d5c42"], ["Rakip büyük", "#b84a39"], ["Eşit", "#4f46e5"]]}
};

// Inputs of the network

export const PIECES = ["Kendi piyon", "Kendi at", "Kendi fil", "Kendi kale", "Kendi vezir", "Kendi şah",
  "Rakip piyon", "Rakip at", "Rakip fil", "Rakip kale", "Rakip vezir", "Rakip şah"];
export const SIDES = ["Sırası gelen", "Rakip"];
export const squareName = square => "abcdefgh"[square % 8] + (Math.floor(square / 8) + 1);

/** The parts of an input's number: king bucket, piece and square. */
export const inputOf = feature => ({
  bucket: Math.floor(feature / 768), piece: Math.floor(feature / 64) % 12, square: feature % 64
});
export const inputName = feature => `${PIECES[inputOf(feature).piece]} ${squareName(inputOf(feature).square)}`;

// Map

// The drawing is 1000 x 500 units large; the channels form a square of 64 x 64 points in it.
const WIDTH = 1000, HEIGHT = 500, COLUMNS = 64;
const FRAME = [234, 48, 532, 424], LEFT = 250, TOP = 64, SPAN = [500, 392];

export class Brain {
  /** Calls `choose` with a channel, or with an input or output edge, that the user has clicked. */
  constructor(choose) {
    this.canvas = $("brain-canvas");
    this.choose = choose;
    this.reset();
    new ResizeObserver(() => this.draw()).observe(this.canvas);  // also when its view is opened
    const listen = (type, action) => this.canvas.addEventListener(type, event => this.data && action(event), {passive: false});
    listen("wheel", event => {
      if (!event.ctrlKey && !event.metaKey) return;
      event.preventDefault();
      this.zoomAt(event.offsetX, event.offsetY, Math.exp(-event.deltaY * 0.008));
    });
    listen("pointerdown", event => {
      this.drag = {x: event.clientX, y: event.clientY, pan: this.pan, moved: false};
      if (event.pointerType === "mouse") this.canvas.setPointerCapture(event.pointerId);
    });
    listen("pointermove", event => {
      if (this.drag && event.buttons && event.pointerType === "mouse") {
        const x = event.clientX - this.drag.x, y = event.clientY - this.drag.y;
        this.drag.moved ||= Math.hypot(x, y) > 4;
        if (this.drag.moved) {
          this.pan = {x: this.drag.pan.x + x, y: this.drag.pan.y + y};
          show("brain-tooltip", false);
          return this.draw();
        }
      }
      const target = this.hit(event.offsetX, event.offsetY);
      this.canvas.style.cursor = target ? "pointer" : "grab";
      this.tip(target, event.offsetX, event.offsetY);
    });
    listen("pointerup", event => {
      const target = !this.drag?.moved && this.hit(event.offsetX, event.offsetY);
      this.drag = null;
      if (target) this.choose(target);
    });
    listen("pointercancel", () => { this.drag = null; });
    listen("pointerleave", () => show("brain-tooltip", false));
    listen("dblclick", () => {
      this.reset();
      this.draw();
    });
    listen("keydown", event => {
      const zoom = {"+": 1.25, "=": 1.25, "-": 0.8}[event.key];
      const step = {ArrowLeft: -1, ArrowRight: 1, ArrowUp: -COLUMNS, ArrowDown: COLUMNS}[event.key];
      if (!zoom && !step) return;
      event.preventDefault();
      if (zoom) return this.zoomAt(this.width / 2, this.height / 2, zoom);
      const channel = this.data.channel + step;
      if (channel >= 0 && channel < this.data.channels) this.choose({channel});
    });
  }

  reset() {
    this.zoom = 1;
    this.pan = {x: 0, y: 0};
  }

  /** Shows a network: `data` from the server with the number of its first input `start`, the operations of its draft,
   *  one of the MAPS, and whether channels are grouped by it. */
  show(data, operations, map, grouped) {
    Object.assign(this, {data, operations, map, values: map.of(data)});
    const {channels, overview: {largest}} = data;
    const order = Array.from({length: channels}, (_, channel) => channel);
    if (grouped && this.values) {
      const size = map.classes?.length;
      // Classes in the order of the legend, with those that have none at the end.
      const rank = map.classes ? value => (value + size) % size || size : value => -value;
      order.sort((a, b) => rank(this.values[a]) - rank(this.values[b]) || largest[b] - largest[a] || a - b);
    }
    this.nodes = [];
    order.forEach((channel, place) => {
      this.nodes[channel] = {
        channel,
        x: LEFT + place % COLUMNS * SPAN[0] / (COLUMNS - 1),
        y: TOP + Math.floor(place / COLUMNS) * SPAN[1] / (channels / COLUMNS - 1)
      };
    });
    this.edges = [...this.inputs(), ...this.outputs()];
    this.legend();
    show("brain-tooltip", false);
    this.draw();
  }

  /** The inputs on the left: those of the position, or the 64 squares of the chosen piece. */
  inputs() {
    const {channel, position, start, inputs} = this.data;
    const items = position ? position.features.flat() : inputs.squares.map((weight, square) => ({feature: start + square, weight}));
    const edited = new Set(this.operations.filter(item => item.kind === "set_input" && item.channel === channel)
      .map(item => item.feature));
    const columns = Math.ceil(items.length / 16), lines = Math.ceil(items.length / columns);
    return items.map((item, index) => ({
      ...item, edited: edited.has(item.feature),
      x: 42 + index % columns * 26, y: TOP + Math.floor(index / columns) * SPAN[1] / (lines - 1)
    }));
  }

  /** The output weights on the right. */
  outputs() {
    const {channel, outputs} = this.data;
    const edited = new Set(this.operations.filter(item => item.kind === "set_output" && item.channel === channel)
      .map(item => `${item.bucket}/${item.side}`));
    return outputs.flatMap((pair, bucket) => pair.map((weight, side) => ({
      bucket, side, weight, edited: edited.has(`${bucket}/${side}`),
      x: 896 + side * 34, y: TOP + bucket * SPAN[1] / (outputs.length - 1)
    })));
  }

  legend() {
    const {map: {name, unit, classes}, values} = this;
    html("brain-legend", !values ? "Bu ağ için ölçüm yok" : classes
      ? classes.map(([label, color], index) => `<span class="legend-chip"><i style="background:${color}"></i>${esc(label)}: ` +
          `<strong>${number(values.filter(value => classes.at(value) === classes[index]).length)}</strong></span>`).join("")
      : `<span>${esc(name)}: ${number(Math.min(...values), 2)} – ${number(Math.max(...values), 2)}${unit}</span>`);
  }

  tip(target, x, y) {
    show("brain-tooltip", target);
    if (!target) return;
    const {map, values} = this;
    const tooltip = $("brain-tooltip");
    if ("bucket" in target) {
      tooltip.textContent = `Başlık ${target.bucket} · ${SIDES[target.side]} · Ağırlık: ${target.weight}`;
    } else if ("feature" in target) {
      tooltip.textContent = `Giriş #${target.feature} (${inputName(target.feature)}) · Ağırlık: ${target.weight}`;
    } else {
      const value = values?.[target.channel];
      tooltip.textContent = `Kanal #${target.channel} · ${map.name}: ` +
        (!values ? "ölçüm yok" : map.classes ? map.classes.at(value)[0] : number(value, 2) + map.unit) +
        ` · Bağlantı: ${number(this.data.overview.connections[target.channel])}`;
    }
    tooltip.style.left = `${Math.min(this.width - 250, Math.max(6, x + 12))}px`;
    tooltip.style.top = `${Math.max(6, y - 34)}px`;
  }

  // Geometry

  world(x, y) {
    const scale = this.fit * this.zoom;
    return {x: (x - this.width / 2 - this.pan.x) / scale + WIDTH / 2, y: (y - this.height / 2 - this.pan.y) / scale + HEIGHT / 2};
  }

  zoomAt(x, y, factor) {
    const point = this.world(x, y);
    this.zoom = Math.max(1, Math.min(12, this.zoom * factor));
    const scale = this.fit * this.zoom;
    this.pan = {x: x - this.width / 2 - (point.x - WIDTH / 2) * scale, y: y - this.height / 2 - (point.y - HEIGHT / 2) * scale};
    this.draw();
  }

  /** The nearest edge or channel, if one is close. */
  hit(x, y) {
    const point = this.world(x, y);
    let nearest = null, distance = 8 / (this.fit * this.zoom);
    for (const item of [...this.edges, ...this.nodes]) {
      const away = Math.hypot(item.x - point.x, item.y - point.y);
      if (away < distance) [nearest, distance] = [item, away];
    }
    return nearest;
  }

  // Drawing

  draw() {
    const box = this.canvas.getBoundingClientRect(), density = devicePixelRatio;
    if (!this.data || !box.width) return;  // nothing to show, or not on the screen
    Object.assign(this, {width: box.width, height: box.height, fit: Math.min(box.width / WIDTH, box.height / HEIGHT)});
    this.canvas.width = Math.round(box.width * density);
    this.canvas.height = Math.round(box.height * density);
    const c = this.canvas.getContext("2d"), scale = this.fit * this.zoom;
    c.scale(density, density);
    c.translate(this.width / 2 + this.pan.x, this.height / 2 + this.pan.y);
    c.scale(scale, scale);
    c.translate(-WIDTH / 2, -HEIGHT / 2);
    const selected = this.nodes[this.data.channel];
    this.drawFrame(c, scale);
    this.drawConnections(c, scale, selected);
    this.drawChannels(c);
    this.drawMarks(c, scale, selected);
    this.drawLabels(c, selected);
  }

  drawFrame(c, scale) {
    const line = (color, points) => {
      c.strokeStyle = color;
      c.beginPath();
      for (const [x0, y0, x1, y1] of points) {
        c.moveTo(x0, y0);
        c.lineTo(x1, y1);
      }
      c.stroke();
    };
    c.fillStyle = "#f8faf9";
    c.strokeStyle = "#dce2de";
    c.lineWidth = 1 / scale;
    c.beginPath();
    c.roundRect(...FRAME, 6);
    c.fill();
    c.stroke();
    line("#edf1ee", [1, 2, 3].flatMap(quarter => {
      const x = LEFT + SPAN[0] * quarter / 4, y = TOP + SPAN[1] * quarter / 4;
      return [[x, 52, x, 468], [238, y, 762, y]];
    }));
    const {x, y} = this.nodes[this.data.channel];
    line("rgba(18, 38, 28, 0.16)", [[x, 48, x, 472], [234, y, 766, y]]);
  }

  drawConnections(c, scale, selected) {
    const largest = Math.max(1, ...this.edges.map(edge => Math.abs(edge.weight)));
    for (const edge of this.edges) {
      if (!edge.weight && !edge.edited) continue;
      const strength = Math.sqrt(Math.abs(edge.weight) / largest);
      c.strokeStyle = edge.edited ? EDITED : `rgb(${edge.weight > 0 ? GAIN : LOSS})`;
      c.globalAlpha = edge.edited ? 0.95 : 0.14 + 0.45 * strength;
      c.lineWidth = (edge.edited ? 2.2 : 0.5 + 0.9 * strength) / Math.sqrt(scale);
      const bends = edge.x < selected.x ? [165, 195] : [835, 805];
      c.beginPath();
      c.moveTo(edge.x, edge.y);
      c.bezierCurveTo(bends[0], edge.y, bends[1], selected.y, selected.x, selected.y);
      c.stroke();
    }
    c.globalAlpha = 1;
    for (const edge of this.edges) {
      this.dot(c, edge, 3.6, edge.edited ? EDITED : edge.weight ? `rgb(${edge.weight > 0 ? GAIN : LOSS})` : "#c5cfc9");
    }
  }

  dot(c, {x, y}, radius, color) {
    c.fillStyle = color;
    c.beginPath();
    c.arc(x, y, radius, 0, 2 * Math.PI);
    c.fill();
  }

  drawChannels(c) {
    const {classes} = this.map;
    const amounts = classes ? this.data.overview.largest : this.values ?? new Array(this.nodes.length).fill(0);
    const largest = Math.max(1, ...amounts.map(Math.abs));
    for (const node of this.nodes) {
      const amount = amounts[node.channel], strength = Math.sqrt(Math.abs(amount) / largest);
      const chosen = classes && this.values && classes.at(this.values[node.channel])[1];
      c.globalAlpha = chosen && chosen !== NONE ? 0.45 + 0.55 * strength : 1;
      this.dot(c, node, 1.9 + 1.3 * strength, classes ? chosen || NONE
        : amount ? `rgba(${amount > 0 ? GAIN : LOSS}, ${0.22 + 0.78 * strength})` : NONE);
    }
    c.globalAlpha = 1;
  }

  /** Circles around the channels that the draft changes, and the selected one. */
  drawMarks(c, scale, selected) {
    c.strokeStyle = EDITED;
    c.lineWidth = 1.6 / Math.sqrt(scale);
    if (this.operations.some(item => item.kind === "remix")) {
      c.beginPath();
      c.roundRect(...FRAME, 6);
      c.stroke();
    }
    for (const channel of new Set(this.operations.flatMap(item => [item.channel, item.source, item.target]))) {
      if (channel === undefined) continue;
      const {x, y} = this.nodes[channel];
      c.beginPath();
      c.arc(x, y, 5.5, 0, 2 * Math.PI);
      c.stroke();
    }
    this.dot(c, selected, 5.7, "#ffffff");
    this.dot(c, selected, 4.2, DARK);
  }

  drawLabels(c, selected) {
    const label = (content, x, y, font, color) => {
      c.font = font;
      c.fillStyle = color;
      c.fillText(content, x, y);
    };
    const heading = "600 11px -apple-system, BlinkMacSystemFont, sans-serif";
    label(this.data.position ? "ETKİN GİRİŞLER" : "SEÇİLİ GİRİŞ DİLİMİ (64 KARE)", 34, 34, heading, "#526058");
    label(`GİZLİ KATMAN (${this.data.channels} KANAL)`, 236, 34, heading, "#526058");
    label(`ÇIKIŞ BAŞLIKLARI (${this.data.outputs.length})`, 858, 34, heading, "#526058");
    label("Sıra / Rakip", 880, 49, "10px -apple-system, BlinkMacSystemFont, sans-serif", "#6e7a72");
    label(`#${this.data.channel}`, selected.x > 640 ? selected.x - 86 : selected.x + 8,
      selected.y < 76 ? selected.y + 16 : selected.y - 8, "600 12px ui-monospace, SFMono-Regular, monospace", DARK);
  }
}

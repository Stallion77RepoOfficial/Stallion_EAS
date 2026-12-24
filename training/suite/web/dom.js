/** Helpers for a page: text, forms, tables, charts and messages. */

export const $ = id => document.getElementById(id);

const ENTITIES = {"&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;"};
export const esc = value => String(value).replace(/[&<>"']/g, character => ENTITIES[character]);

/** A number in Turkish notation, or a dash where there is none. */
export const number = (value, digits = 0) => Number.isFinite(value)
  ? (value + 0).toLocaleString("tr-TR", {maximumFractionDigits: digits})
  : "—";
export const signed = (value, digits = 0) => (value > 0 ? "+" : "") + number(value, digits);
export const percent = (share, digits = 0) => Number.isFinite(share) ? `%${number(100 * share, digits)}` : "—";
export const time = date => new Date(date).toLocaleString("tr-TR", {
  month: "short", day: "numeric", hour: "2-digit", minute: "2-digit"
});

// Content

const drawn = new WeakMap();
// What the user has changed inside an element is no longer what was drawn there.
document.addEventListener("change", event => {
  for (let element = event.target; element; element = element.parentElement) drawn.delete(element);
}, true);

/** Sets the content of an element, and leaves it alone if that is already there. */
export function html(id, content) {
  const element = $(id);
  if (drawn.get(element) === content) return;
  element.innerHTML = content;
  drawn.set(element, content);
}

export const text = (id, content) => html(id, esc(content));

export function show(id, visible) {
  $(id).hidden = !visible;
}

/** Fills a select with pairs of value and label. */
export function options(id, items, value) {
  html(id, items.map(([key, label]) => `<option value="${esc(key)}">${esc(label)}</option>`).join("") ||
    '<option value="">—</option>');
  $(id).value = value ?? "";
}

/** Table rows from lists of cells. */
export const rows = lists => lists.map(cells =>
  `<tr>${cells.map(cell => `<td>${cell}</td>`).join("")}</tr>`).join("");

// Events

let hiding = 0;

export function toast(message, error = false) {
  $("toast").textContent = message;
  $("toast").classList.toggle("error", error);
  show("toast", true);
  clearTimeout(hiding);
  hiding = setTimeout(() => show("toast", false), error ? 9000 : 4000);
}

/** Runs an action for every event, but not for a click or submit while the last one is still handled.
 *  Its failure becomes a message. */
export function on(target, type, action) {
  let busy = false;
  target.addEventListener(type, async event => {
    if (type === "submit") event.preventDefault();
    if (busy && type !== "change") return;
    busy = true;
    try {
      await action(event);
    } catch (error) {
      toast(error.message, true);
    } finally {
      busy = false;
    }
  });
}

// Forms

/** Sets the fields of a form that have a value here. */
export function fill(form, values) {
  for (const field of form.querySelectorAll("[name]")) {
    if (!(field.name in values)) continue;
    if (field.type === "checkbox") field.checked = values[field.name];
    else field.value = values[field.name] ?? "";
  }
}

/** The values of a form's fields; null for one without content. */
export const values = form => Object.fromEntries([...form.querySelectorAll("[name]")].map(field => [
  field.name,
  field.type === "checkbox" ? field.checked : field.type === "number" ? field.valueAsNumber : field.value || null
]));

// Charts

/** Draws lines through the points {x, y} of each series {name, color, points}. */
export function chart(id, series, {min, max, baseline, label = value => number(value, 3)} = {}) {
  const lines = series.map(line => ({...line, points: line.points.filter(point => Number.isFinite(point.y))}));
  const points = lines.flatMap(line => line.points);
  $(id).classList.toggle("empty", !points.length);
  if (!points.length) return html(id, "Henüz veri yok");
  const width = 530, height = 160, left = 52, right = 14, top = 14, bottom = 24;
  const x0 = Math.min(...points.map(point => point.x)), x1 = Math.max(x0 + 1, ...points.map(point => point.x));
  let low = min ?? Math.min(...points.map(point => point.y)), high = max ?? Math.max(...points.map(point => point.y));
  if (low === high) {
    const margin = Math.max(0.001, Math.abs(low) * 0.03);
    low -= margin;
    high += margin;
  }
  const x = value => left + (value - x0) / (x1 - x0) * (width - left - right);
  const y = value => top + (high - value) / (high - low) * (height - top - bottom);
  const horizontal = (value, style) => `<path d="M${left} ${y(value)}H${width - right}" ${style}/>`;
  const parts = [0, 1, 2, 3].map(step => low + (high - low) * step / 3).map(value =>
    `${horizontal(value, 'stroke="#e6ebe7"')}<text x="${left - 8}" y="${y(value) + 3}" text-anchor="end">${esc(label(value))}</text>`);
  if (baseline >= low && baseline <= high) parts.push(horizontal(baseline, 'stroke="#9fb0a4" stroke-dasharray="3 3"'));
  for (const {name, color, points: line} of lines) {
    const path = line.map(point => `${x(point.x)} ${y(point.y)}`).join("L");
    parts.push(line.length ? `<path d="M${path}" fill="none" stroke="${color}" stroke-width="1.8"/>` : "");
    for (const point of line.length < 20 ? line : line.slice(-1)) {
      parts.push(`<circle cx="${x(point.x)}" cy="${y(point.y)}" r="2.5" fill="${color}">` +
        `<title>${esc(name)}: ${esc(label(point.y))}</title></circle>`);
    }
  }
  for (const value of new Set([x0, Math.round((x0 + x1) / 2), x1])) {
    parts.push(`<text x="${x(value)}" y="${height - 5}" text-anchor="middle">${value}</text>`);
  }
  html(id, `<svg viewBox="0 0 ${width} ${height}" role="img">${parts.join("")}</svg>`);
}

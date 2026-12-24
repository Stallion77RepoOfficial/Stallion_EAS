/** The network view: the channels of a network, what they do in positions, and a draft with edits. */

import {$, esc, html, number, on, options, percent, rows, show, signed, text, time, toast, values} from "./dom.js";
import {Brain, MAPS, PIECES, SIDES, inputName, inputOf, squareName} from "./brain.js";
import {code, maker, networks, panel, post, select, start, update, views} from "./panel.js";
import {position} from "./games.js";
import {drawStages, startStages} from "./stages.js";

const GROUPS = ["23–32 taş", "11–22 taş", "2–10 taş"];
const editor = {
  model: null,       // the run whose candidate is open; null for the main network
  sha256: null,      // of the network without the draft
  operations: [],    // the draft
  data: null,        // the answer of the server
  measured: null     // the newest measurement when it answered
};
const brain = new Brain(async target => {
  if ("feature" in target) return showInput(target.feature);
  if ("bucket" in target) return focus(`[data-bucket="${target.bucket}"][data-side="${target.side}"]`);
  $("channel-index").value = target.channel;
  $("network-weights").open = true;
  await refresh();
});

// Server

let last = Promise.resolve();

/** Runs what reads or changes the draft, one after another. */
function queued(action) {
  const result = last.then(action);
  last = result.catch(() => {});
  return result;
}

const draft = () => ({model_run_id: editor.model, base_sha256: editor.sha256, operations: editor.operations});
const fen = () => $("network-fen").value.trim() || null;

async function load() {
  const king_bucket = Number($("input-bucket").value), piece = Number($("input-piece").value);
  const data = await post("/api/network/inspect", {
    ...draft(), channel: Number($("channel-index").value), king_bucket, piece, fen: fen()
  });
  editor.data = {...data, start: 64 * (12 * king_bucket + piece)};
  editor.sha256 = data.sha256;
  draw();
}

const refresh = () => queued(load);

/** Adds an operation to the draft, unless the server refuses it. */
const apply = operation => queued(async () => {
  editor.operations.push(operation);
  try {
    await load();
  } catch (error) {
    editor.operations.pop();
    await load();
    throw error;
  }
});

const openNetwork = model => {
  Object.assign(editor, {model, sha256: null, operations: []});
  return refresh();
};

const sameDraft = config => config.base_sha256 === editor.sha256 &&
  JSON.stringify(config.operations) === JSON.stringify(editor.operations);
const unsaved = () => editor.operations.length > 0 &&
  !panel.runs.some(run => run.kind === "edit" && run.state === "completed" && sameDraft(run.config));

views.push(async () => {
  if (panel.view !== "network") return;
  options("network-model", networks(), editor.model);
  const measured = panel.runs.find(run => run.kind === "measure" && run.state === "completed")?.id;
  const gone = editor.model ? !panel.runs.some(run => run.id === editor.model) : editor.sha256 !== panel.network;
  if (!editor.data) await openNetwork(maker(panel.run)?.id ?? null);
  else if (gone) {
    if (unsaved()) toast("Düzenlenen ağ silindi veya değişti; kaydedilmemiş taslak bırakıldı.", true);
    await openNetwork(null);
  } else if (measured !== editor.measured) await refresh();
  editor.measured = measured;
  drawButtons();
  drawProbe();
  await drawStages(run => run.summary.engine_source === editor.data.engine_source &&
    (run.parent ? run.summary.network_sha256 === editor.sha256 && !editor.operations.length : sameDraft(run.config)));
});

// Drawing

function drawButtons() {
  const busy = Boolean(panel.active);
  $("undo-edit").disabled = !editor.operations.length;
  $("save-edit").disabled = busy || !unsaved();
  $("use-position").disabled = !position();
  $("measure-network").disabled = busy;
  $("probe-channel").disabled = $("measure-stages").disabled = busy || !fen();
  show("promote-network", editor.model);
  $("promote-network").disabled = busy || editor.sha256 === panel.network || editor.operations.length > 0;
}

function draw() {
  const {data} = editor, {channel, overview, inputs, outputs, links} = data;
  const connected = overview.connections.filter(Boolean).length;
  options("network-model", networks(), editor.model);
  text("network-layout", `${code(data.sha256)} · Çıkışa bağlı kanal: ${number(connected)} / ${number(data.channels)}`);
  $("channel-index").max = data.channels - 1;
  $("channel-index").value = channel;
  $("channel-bias").value = data.bias;
  options("input-bucket", data.king_buckets.map((squares, bucket) => [bucket, `${bucket} · ${squares.join(" / ")}`]),
    inputOf(data.start).bucket);
  options("input-piece", PIECES.map((name, piece) => [piece, name]), inputOf(data.start).piece);
  text("channel-facts", [
    `Bağlantı: ${number(overview.connections[channel])}`, `En büyük |çıkış|: ${number(overview.largest[channel])}`,
    `Giriş: ${number(inputs.min)} … ${number(inputs.max)}`,
    `Sıfır olmayan giriş: ${number(inputs.nonzero)} / ${number(data.features)}`,
    ...editor.operations.length ? [`Taslak: ${number(editor.operations.length)} düzenleme`] : []
  ].join(" · "));

  const field = (value, attributes, label) =>
    `<input type="number" step="1" value="${value}" ${attributes} aria-label="${esc(label)}">`;
  html("output-table", rows(outputs.map((pair, bucket) => [
    bucket, `<span class="subtle">${2 * bucket + 1}–${2 * bucket + 2} taş</span>`,
    ...pair.map((value, side) => field(value, `data-bucket="${bucket}" data-side="${side}"`, `Başlık ${bucket}, ${SIDES[side]}`)),
    links ? number(links[bucket]) : "—",
    field(data.output_biases[bucket], `data-bias="${bucket}"`, `Başlık ${bucket} bias`)
  ])));

  const largest = Math.max(1, ...inputs.squares.map(Math.abs)), count = sign => inputs.squares.filter(v => sign * v > 0).length;
  text("slice-summary", `${count(1)} pozitif · ${count(-1)} negatif kare`);
  html("input-grid", inputs.squares.map((_, place) => {
    const square = place ^ 56, value = inputs.squares[square];  // the eighth rank comes first
    const shade = value ? (0.1 + 0.32 * Math.abs(value) / largest).toFixed(2) : 0;
    return `<label style="background:rgba(${value > 0 ? "26, 107, 75" : "184, 74, 57"}, ${shade})">${squareName(square)}` +
      `${field(value, `data-feature="${data.start + square}"`, `Giriş ${data.start + square}`)}</label>`;
  }).join(""));
  drawPosition(data);
  drawProfile(data);
  drawBehavior(data);
  drawMap();
  drawButtons();
}

function drawMap() {
  const saved = panel.runs.find(run => run.id === editor.model)?.config.operations ?? [];
  brain.show(editor.data, [...saved, ...editor.operations], MAPS[$("brain-map").value], $("brain-order").value === "grouped");
}

function drawPosition({position: found}) {
  text("position-score", found ? `${found.white ? "Beyaz" : "Siyah"} için ${signed(found.cp / 100, 2)}` +
    ` (derin başlık ${signed(found.deep_cp / 100, 2)}) · Başlık ${found.bucket}${found.in_check ? " · Şah altında" : ""}` : "");
  const {channel} = editor.data;
  html("activation-values", found ? [...SIDES.map((side, index) =>
    `${side}: akümülatör ${number(found.accumulator[index])} · etkinlik ${number(found.activation[index])}`),
  `Kanalın çıkışa ham katkısı: <strong>${number(found.terms[channel])}</strong>`].join("<br>") : "");
  html("active-inputs", found ? rows(found.features.flatMap((side, index) => side.map(({feature, weight}) =>
    [SIDES[index], `#${feature} · ${inputName(feature)}`, number(weight)]))) : "");
  show("position-detail", found);
}

/** Sums of positive and of negative weights. */
const sums = ({gain, loss}) => [`<span class="gain">+${number(gain)}</span>`, `<span class="loss">−${number(loss)}</span>`];

function drawProfile({profile, king_buckets}) {
  const bars = (items, size) => {
    const total = items.reduce((sum, item) => sum + item[size], 0) || 1;
    return items.map(({name, color, net, ...item}) => {
      const share = percent(item[size] / total, 1);
      return `<div class="profile-bar"><span>${name}</span>
        <span class="mono">${share} · |w|: ${number(item[size], 1)} · Net: ${signed(net)}</span>
        <div><div style="width:${100 * item[size] / total}%;background:${color}"></div></div></div>`;
    }).join("");
  };
  const colors = MAPS.phase.classes.slice(1).map(([, color]) => color);
  html("profile-phases", bars(Object.values(profile.phases).map((item, index) =>
    ({...item, name: GROUPS[index], color: colors[index]})), "mean") + bars(profile.sides.map((item, side) =>
    ({...item, name: SIDES[side], color: MAPS.side.classes[side + 1][1]})), "total"));
  html("profile-zones", rows(profile.zones.map(zone => [esc(zone.name), ...sums(zone), zone.squares])));
  html("profile-buckets", rows(profile.king_buckets.map(item => [`#${item.bucket}`, king_buckets[item.bucket].join(" / "),
    ...sums(item), `<button data-open-bucket="${item.bucket}">Seç</button>`])));
  html("profile-pieces", rows(profile.pieces.map((item, piece) => [PIECES[piece], ...sums(item),
    `${number(item.min)} … ${number(item.max)}`, number(item.nonzero), `<button data-open-piece="${piece}">Seç</button>`])));
  html("profile-features", rows(profile.features.map(({feature, weight}) => [
    `<span class="${weight > 0 ? "gain" : "loss"}">${signed(weight)}</span>`, `#${inputOf(feature).bucket}`,
    inputName(feature), `<button data-open-feature="${feature}">Git</button>`])));
}

function drawBehavior({behavior}) {
  text("measurement-summary", behavior ? `${number(behavior.positions)} konum · ${number(behavior.families)} aile · ` +
    time(behavior.created) : "Bu ağ henüz ölçülmedi.");
  show("measured-profile", behavior);
  if (!behavior) return;
  const {channel, phases, concepts, examples} = behavior;
  html("behavior-metrics", [
    ["Aktivasyon", `%${number(channel.active, 2)}`], ["Üst sınırda", `%${number(channel.saturated, 2)}`],
    ["Ort. akümülatör", number(channel.accumulator, 1)], ["Ort. kapatma |Δ CP|", number(channel.impact, 2)],
    ["En büyük |Δ CP|", number(channel.largest)]
  ].map(([name, value]) => `<div><span>${name}</span><strong>${value}</strong></div>`).join(""));
  html("behavior-phases", rows(phases.map((phase, index) => [GROUPS[index], number(phase.positions), number(phase.impact, 2)])));
  const opener = (position, label) => `<button data-open-fen="${esc(position)}">${label}</button>`;
  html("behavior-concepts", rows(concepts.map(({name, status, families, changes, p, examples: [less, more]}) => [
    esc(name), MAPS.king.classes.at(status)[0],
    `${families.map(count => number(count)).join(" / ")}<small>${number(changes)} sıfır dışı yanıt</small>`,
    !changes ? "—" : p < 0.001 ? p.toExponential(1) : number(p, 4),
    less ? `${opener(less, "Az")} ${opener(more, "Çok")}` : "—"
  ])));
  html("behavior-examples", rows(examples.map(({fen: example, source, cp, effect}) =>
    [esc(source), number(cp), number(cp - effect), signed(effect), opener(example, "Aç")])));
}

/** The newest experiment with this channel in this position. */
function drawProbe() {
  const {data} = editor;
  const run = panel.runs.find(({kind, state, summary, config}) => kind === "probe" && state === "completed" &&
    summary.engine_source === data.engine_source && sameDraft(config) && config.channel === data.channel && config.fen === fen());
  if (!run) return html("probe-result", "");
  const {results, teacher_move, teacher_nodes} = run.summary.probe, white = run.config.fen.split(" ")[1] === "w";
  html("probe-result", `<div class="table-scroll"><table class="compact-table">
    <thead><tr><th>Ağ</th><th>Statik CP</th><th>Hamle</th><th>Ayna konumda</th><th>Düğüm</th><th>Öğretmene göre beklenen puan</th></tr></thead>
    <tbody>${rows(results.map((result, index) => [
      `${code(result.network_sha256)}${index ? ` · #${data.channel} kapalı` : ""}`, number(result.static_cp), esc(result.move),
      esc(result.mirror_move), number(result.nodes), percent(white ? result.white_wdl : 1 - result.white_wdl, 2)]))}</tbody></table></div>
    <p class="subtle">Öğretmenin hamlesi: ${esc(teacher_move)} · ${number(teacher_nodes)} düğüm</p>`);
}

// Moving around

function focus(selector) {
  $("network-weights").open = true;
  const field = document.querySelector(`#network-weights ${selector}`);
  field.focus();
  field.scrollIntoView({block: "center"});
}

async function showInput(feature) {
  $("input-bucket").value = inputOf(feature).bucket;
  $("input-piece").value = inputOf(feature).piece;
  await refresh();
  focus(`[data-feature="${feature}"]`);
}

async function showPosition(wanted) {
  $("network-fen").value = wanted;
  await refresh();
  drawButtons();
  drawProbe();
}

on($("network-view"), "click", async event => {
  const {openFen, openFeature, openBucket, openPiece, leaf, scale, shift} = event.target.dataset;
  const slice = {king_bucket: Number($("input-bucket").value), piece: Number($("input-piece").value)};
  if (openFen ?? leaf) await showPosition(openFen ?? leaf);
  else if (openFeature) await showInput(Number(openFeature));
  else if (openBucket) await showInput(64 * (12 * Number(openBucket) + slice.piece));
  else if (openPiece) await showInput(64 * (12 * slice.king_bucket + Number(openPiece)));
  else if (scale) await apply({kind: "scale_inputs", ...slice, channel: editor.data.channel, percent: Number(scale)});
  else if (shift) await apply({kind: "shift_inputs", ...slice, channel: editor.data.channel, amount: Number(shift)});
});

on($("network-view"), "change", async event => {
  const {id, value, dataset: {bucket, side, bias, feature}} = event.target, {channel} = editor.data;
  const edit = operation => apply({...operation, value: value === "" ? null : Number(value)});
  if (["input-bucket", "input-piece"].includes(id)) await refresh();
  else if (["brain-map", "brain-order"].includes(id)) drawMap();
  else if (id === "channel-bias") await edit({kind: "set_bias", channel});
  else if (side) await edit({kind: "set_output", bucket: Number(bucket), side: Number(side), channel});
  else if (bias) await edit({kind: "set_output_bias", bucket: Number(bias)});
  else if (feature) await edit({kind: "set_input", feature: Number(feature), channel});
});

on($("network-model"), "change", async event => {
  const model = event.target.value || null;
  if (unsaved()) {
    event.target.value = editor.model ?? "";
    throw Error("Taslakta kaydedilmemiş düzenlemeler var.");
  }
  await openNetwork(model);
});
on($("position-form"), "submit", () => showPosition($("network-fen").value));
on($("use-position"), "click", () => showPosition(position().fen));
on($("channel-form"), "submit", async () => {
  await refresh();
  $("network-weights").open = true;
});

// Edits

on($("undo-edit"), "click", () => queued(() => {
  editor.operations.pop();
  return load();
}));
on($("clear-channel"), "click", () => apply({kind: "clear", channel: editor.data.channel}));
on($("channel-operation"), "click", () => {
  for (const name of ["source", "target"]) $("operation-form").elements[name].max = editor.data.channels - 1;
  $("operation-form").elements.source.value = editor.data.channel;
  $("channel-dialog").showModal();
});
on($("operation-form"), "submit", async () => {
  await apply(values($("operation-form")));
  $("channel-dialog").close();
});
on($("remix-network"), "click", () => $("remix-dialog").showModal());
on($("random-seed"), "click", () => {
  $("remix-form").elements.seed.value = Math.floor(Math.random() * 1000000);
});
on($("remix-form"), "submit", async () => {
  await apply({kind: "remix", ...values($("remix-form"))});
  $("remix-dialog").close();
});

// Jobs

on($("save-edit"), "click", async () => select(await start("edit", draft())));
on($("promote-network"), "click", async () => select(await start("promote", {}, editor.model)));
on($("measure-form"), "submit", async () => {
  await start("measure", {...draft(), ...values($("measure-form"))});
  await update();
});
on($("probe-form"), "submit", async () => {
  await start("probe", {...draft(), ...values($("probe-form")), channel: editor.data.channel, fen: fen()});
  await update();
});
on($("measure-stages"), "click", () => {
  // The history of the game counts if the position comes from it.
  const shown = position();
  return startStages({...draft(), ...shown?.fen === fen() ? {game_id: shown.game_id, ply: shown.ply} : {fen: fen()}});
});

options("brain-map", Object.entries(MAPS).map(([key, {name}]) => [key, name]), "output");

/** What all views share: the server, its runs and the selected one. */

import {show, toast, time} from "./dom.js";

export const KINDS = {
  cycle: "Oyun", import: "PGN", train: "Eğitim", compare: "Güç testi", promote: "Ana ağ değişikliği",
  edit: "Ağ düzenlemesi", measure: "Davranış ölçümü", probe: "Kanal deneyi", stages: "Aşama analizi"
};

export const panel = {
  defaults: {},    // settings of every kind of run
  runs: [],        // newest first
  active: null,    // id of the running one
  network: "",     // SHA256 of the main network
  selected: null,  // id of the run on the screen
  run: null,       // and that run with its games and mistakes
  view: "games"
};

// Server

let token = "";

export async function get(path) {
  return answer(await fetch(path));
}

export async function post(path, body) {
  return answer(await fetch(path, {
    method: "POST",
    headers: {"Content-Type": "application/json", "X-Suite-Token": token},
    body: JSON.stringify(body)
  }));
}

async function answer(response) {
  const data = await response.json();
  if (!response.ok) throw Error(data.error);
  return data;
}

export async function connect() {
  ({token, defaults: panel.defaults} = await get("/api/bootstrap"));
}

/** The settings of the newest run of a kind, or the defaults. */
export const settings = kind => ({...panel.defaults[kind], ...panel.runs.find(run => run.kind === kind)?.config});

/** Starts a job; the id of its run. */
export const start = async (kind, config, parent = null, pgn = "") =>
  (await post("/api/runs", {kind, config, parent, pgn})).id;

// Updates

/** Functions that draw the views from the panel's data. */
export const views = [];

async function refresh() {
  const state = await get("/api/state");
  Object.assign(panel, {runs: state.runs, active: state.active, network: state.network_sha256});
  if (!panel.runs.some(run => run.id === panel.selected)) panel.selected = panel.active ?? panel.runs[0]?.id ?? null;
  panel.run = panel.selected && await get(`/api/runs/${panel.selected}`);
  for (const draw of views) await draw();
}

let last = Promise.resolve(), failed = false;

/** Asks the server for everything on the screen. Calls wait for each other; of failures in a row only the first is told. */
export function update() {
  last = last.then(refresh).then(() => { failed = false; }, error => {
    if (!failed) toast(error.message, true);
    failed = true;
  });
  return last;
}

export function select(id) {
  panel.selected = id;
  return update();
}

export function open(view) {
  panel.view = view;
  for (const button of document.querySelectorAll("[data-view]")) {
    button.classList.toggle("active", button.dataset.view === view);
    show(`${button.dataset.view}-view`, button.dataset.view === view);
  }
  return update();
}

// Networks

/** The short name of a network, which is also that of its engine in matches. */
export const code = sha256 => sha256.slice(0, 12);

/** Whether a run has made a network that differs from the one it started with. */
export const hasCandidate = run => ["cycle", "train", "edit"].includes(run.kind) &&
  "candidate_sha256" in run.summary && run.summary.candidate_sha256 !== run.summary.baseline_sha256;

/** The run that made the network a run is about: itself or its parent. */
export const maker = run => run && [run, panel.runs.find(other => other.id === run.parent)]
  .find(other => other && hasCandidate(other));

/** Choices of networks for a select. */
export const networks = () => [["", "Ana ağ"], ...panel.runs.filter(hasCandidate).map(run =>
  [run.id, `${code(run.summary.candidate_sha256)} · ${KINDS[run.kind]} · ${time(run.created)}`])];

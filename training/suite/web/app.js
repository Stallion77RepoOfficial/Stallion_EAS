/** The frame of the page: navigation, the list of runs, and what the running one is doing. */

import {$, on, options, show, text, time, toast} from "./dom.js";
import {KINDS, connect, open, panel, post, select, update, views} from "./panel.js";
import "./games.js";
import "./training.js";
import "./network.js";

const STATES = {
  running: "Çalışıyor", stopping: "Durduruluyor", completed: "Tamamlandı", cancelled: "Durduruldu", failed: "Hata",
  interrupted: "Kesildi"
};
const UPDATE_MS = 1200;

/** Runs without a result, except those that a run with a result continues. */
function useless() {
  const failed = run => ["failed", "cancelled", "interrupted"].includes(run.state);
  const continued = run => panel.runs.some(other => other.parent === run.id && (!failed(other) || continued(other)));
  return panel.runs.filter(run => failed(run) && !continued(run));
}

views.unshift(() => {
  const {runs, active, run} = panel;
  text("base-net-label", `stallion.nnue · ${panel.network.slice(0, 12)}`);
  options("run-select", runs.map(item => [item.id, `${time(item.created)} · ${KINDS[item.kind]} · ${item.id.slice(-6)}`]),
    panel.selected);
  // The running job is shown whatever is selected.
  const shown = runs.find(item => item.id === active) ?? run;
  const badge = $("run-state");
  show("run-state", shown && shown.state !== "completed");
  if (shown) {
    badge.className = `status-pill ${shown.state}`;
    text("run-state", shown.id === run.id ? STATES[shown.state] : `${KINDS[shown.kind]} · ${STATES[shown.state]}`);
  }
  text("run-message", shown && shown.state !== "failed" ? shown.error ?? shown.summary.message ?? "" : "");
  text("run-error", run?.state === "failed" ? run.error : "");
  show("run-error", run?.state === "failed");
  show("stop-button", active);
  $("stop-button").disabled = shown?.state === "stopping";
  $("delete-run").disabled = active || !run;
  show("delete-useless", !active && useless().length);
  show("delete-all", !active && runs.length);
});

async function remove(runs, question) {
  if (!confirm(`${question} Bunlardan türeyen çalışmalar ve aday ağları da silinir.`)) return;
  await post("/api/delete", {runs: runs.map(run => run.id)});
  await update();
}

on($("delete-run"), "click", () => remove([panel.run], "Seçili çalışma silinsin mi?"));
on($("delete-useless"), "click", () => remove(useless(), `Sonuçsuz ${useless().length} çalışma silinsin mi?`));
on($("delete-all"), "click", () => remove(panel.runs, `Bütün çalışmalar (${panel.runs.length}) silinsin mi?`));
on($("stop-button"), "click", async () => {
  await post("/api/stop", {});
  await update();
});
on($("run-select"), "change", event => select(event.target.value));
for (const button of document.querySelectorAll("[data-view]")) on(button, "click", () => open(button.dataset.view));
for (const button of document.querySelectorAll(".close-dialog")) {
  on(button, "click", () => button.closest("dialog").close());
}

for (const place of document.querySelectorAll("[data-template]")) {
  place.replaceWith($(place.dataset.template).content.cloneNode(true));
}
// The browser can only point to a refused field that is on the screen.
document.addEventListener("invalid", event => {
  for (const details of document.querySelectorAll("details")) details.open ||= details.contains(event.target);
}, true);
try {
  await connect();
  await open("games");
  for (;;) {
    await new Promise(resolve => setTimeout(resolve, UPDATE_MS));
    await update();
  }
} catch (error) {
  toast(error.message, true);
}

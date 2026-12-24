/** The panel that follows the two moves of a position through evaluation, quiescence search, search and teacher. */

import {$, esc, html, number, on, options, percent, rows, signed, text, time} from "./dom.js";
import {code, get, open, panel, select, start, update} from "./panel.js";

const LEAVES = {
  stand_pat: "NNUE", transposition: "TT", transposition_bound: "TT sınırı", draw: "Beraberlik", terminal: "Oyun sonu",
  mate: "Mat", tablebase: "Tablebase", budget: "Bütçe", ply_limit: "Derinlik sınırı", history_limit: "Geçmiş sınırı"
};
let chosen = null;  // id of the run on the screen; null follows the newest
let loaded = "";    // the run whose cases these are, with their number
let cases = [];

/** Starts an analysis of the mistakes of a learning run, or of the position in `config`. */
export async function startStages(config, source = null) {
  const nodes = $("probe-nodes").valueAsNumber;
  chosen = await start("stages", {
    nodes, diagnostic_nodes: 8 * nodes, q_nodes: 8 * nodes, confirm_nodes: 32 * nodes, confirmation_nodes: 256 * nodes, ...config
  }, source);
  $("stages-panel").open = true;
  await select(chosen);
  await open("network");
}

/** Draws the panel; `matches` tells whether a run belongs to the network in the editor. */
export async function drawStages(matches) {
  const runs = panel.runs.filter(run => run.kind === "stages"), run = runs.find(item => item.id === chosen) ?? runs[0];
  options("stages-run", runs.map(item => [item.id, `${time(item.created)} · ${code(item.summary.network_sha256 ?? "")}`]), run?.id);
  const done = run?.summary.stage_completed ?? 0, wanted = `${run?.id} ${done}`;
  if (wanted !== loaded) {
    const kept = loaded.startsWith(`${run?.id} `) && $("stages-case").value || 0;
    cases = done ? await get(`/api/runs/${run.id}/files/stages.json`) : [];
    loaded = wanted;
    options("stages-case", cases.map((item, index) => [index, `${item.game ? `#${item.game} · ${item.ply} · ` : ""}` +
      `${item.branches.played.san} → ${item.branches.best.san}`]), cases.length ? kept : "");
  }
  text("stages-status", run ? [`${number(done)} / ${number(run.summary.stage_total)} konum`,
    `QS ${number(run.config.q_nodes)}`, `Arama ${number(run.config.nodes)} / ${number(run.config.diagnostic_nodes)}`,
    `Öğretmen ${number(run.config.confirm_nodes)}`, ...matches(run) ? [] : ["Editördeki ağ için değil"]].join(" · ") : "");
  html("stages-result", cases.length ? comparison(cases[$("stages-case").value], run.config) : "");
}

function comparison({fen, history, low, deep, observation, candidate, branches: {best, played}, verdict}, budgets) {
  const sign = fen.split(" ")[1] === "w" ? 1 : -1;  // all scores are for the side that chooses the move
  const search = ({cp_white, mate_white}) => mate_white === null ? signed(sign * cp_white) : `M${sign * mate_white}`;
  const quiet = ({complete, q_cp, q_raw}) => !complete ? "—" : q_cp === null ? `Ham ${signed(-q_raw)}` : signed(-q_cp);
  const expected = ({white_wdl}) => white_wdl === null ? "—" : percent(sign > 0 ? white_wdl : 1 - white_wdl, 2);
  const line = (name, value) => [name, value(best), value(played)];
  const lines = [
    line("NNUE · CP", ({trace}) => trace.static_cp === null ? "—" : signed(-trace.static_cp)),
    line("Düzeltilmiş · CP", ({trace}) => trace.corrected_cp === null ? "—" : signed(-trace.corrected_cp)),
    line("QS · CP", ({trace}) => quiet(trace)),
    line(`Arama ${number(budgets.nodes)} · CP`, branch => search(branch.low)),
    line(`Arama ${number(budgets.diagnostic_nodes)} · CP`, branch => search(branch.deep)),
    line(`Öğretmen ${number(budgets.confirm_nodes)} · beklenen puan`, branch => expected(branch.teacher))
  ];
  if (verdict.nodes > budgets.confirm_nodes) {
    lines.push([`Öğretmen ${number(verdict.nodes)} · beklenen puan`, expected(verdict.best), expected(verdict.played)]);
  }
  const leaf = (name, {san, trace, mirror_agrees}) => `<div><strong>${esc(san)} · QS yaprağı</strong>
    <p class="mono">${esc(trace.pv_san || "—")}</p>
    <p class="subtle">${LEAVES[trace.leaf.kind]} · ${number(trace.nodes)} düğüm · Yaprak ${trace.quiet_leaf ? "sakin" : "sakin değil"} ·
      Renk aynası ${mirror_agrees ? "eşleşti" : "farklı"}</p>
    <button data-leaf="${esc(trace.leaf.fen)}">Yaprağı aç</button></div>`;
  return `<p><strong>${esc(observation)}</strong>${candidate ? " · Ağ deneyi için aday" : ""} · Kök neden kanıtlanmadı</p>
    <p class="subtle mono">Geçmiş: ${number(history)} yarım hamle · Motorun hamlesi: ${esc(low)} (kısa) / ${esc(deep)} (derin)</p>
    <div class="table-scroll"><table class="compact-table">
      <thead><tr><th>Hamleyi yapan taraf açısından</th><th>${esc(best.san)}</th><th>${esc(played.san)}</th></tr></thead>
      <tbody>${rows(lines)}</tbody></table></div>
    <div class="stage-leaves">${leaf("best", best)}${leaf("played", played)}</div>`;
}

on($("stages-run"), "change", event => {
  chosen = event.target.value;
  return update();
});
on($("stages-case"), "change", update);

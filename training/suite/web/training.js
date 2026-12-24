/** The training view: losses, the candidate, its power test, and the mistakes that training learns from. */

import {$, chart, esc, fill, html, number, on, percent, rows, show, signed, text, values} from "./dom.js";
import {code, maker, panel, post, select, settings, start, update, views} from "./panel.js";
import {showGames} from "./games.js";
import {startStages} from "./stages.js";

const DIAGNOSES = {search_sensitive: "Bütçeye duyarlı", unchanged: "Ek bütçede aynı", unresolved: "Ayrıştırılmadı"};
const VERDICTS = {PASSED: "geçti", FAILED: "kaldı", INCONCLUSIVE: "karar çıkmadı"};
let test = null;  // run of the power test on the screen

views.push(() => {
  const {run, network} = panel, summary = run?.summary ?? {}, epochs = summary.epochs ?? [];
  chart("loss-chart", [
    {name: "Doğrulama", color: "#1d5c42",
      points: [{x: 0, y: summary.initial_loss}, ...epochs.map(item => ({x: item.epoch, y: item.validation_loss}))]},
    {name: "Eğitim", color: "#9c7645", points: epochs.map(item => ({x: item.epoch, y: item.train_loss}))}
  ], {label: value => number(value, 5)});
  text("training-progress", summary.epoch ? `Epoch ${summary.epoch} / ${summary.epoch_total} · ` +
    `${number(summary.step)} / ${number(summary.steps)} adım` +
    (epochs.length ? ` · ${number(epochs.at(-1).positions_per_second)} konum/sn` : "") : "");
  text("dataset-summary", summary.split ? `${number(summary.teacher_positions)} öğretmen + ` +
    `${number(summary.replay_positions)} koruma · Eğitim ${number(summary.split.train)} / ` +
    `Doğrulama ${number(summary.split.validation)}` : "");

  const owner = maker(run), sha256 = owner?.summary.candidate_sha256, main = sha256 === network;
  text("candidate-title", owner ? `Aday · ${code(sha256)}${main ? " (ana ağ)" : ""}` : "Aday ağ");
  show("promote-candidate", owner && !main);
  $("promote-candidate").disabled = Boolean(panel.active);
  const files = owner?.kind === "edit" ? ["nnue"] : owner ? ["nnue", "pt"] : [];
  html("artifact-links", files.map(type =>
    `<a class="button-link" href="/api/runs/${owner.id}/files/candidate.${type}">candidate.${type}</a>`).join(""));
  test = summary.match ? run : run?.latest_compare;
  html("power-result", test ? powerResult(test) : "");
  mistakes(run?.errors ?? []);
});

function powerResult({summary: {match, eas, candidate_sha256, baseline_sha256}}) {
  const names = [candidate_sha256, baseline_sha256].map(code);
  const line = (name, value) => `<p class="mono"><strong>${name}:</strong> ${value}</p>`;
  return line("Skor", `${names[0]} ${number(match.wins + match.draws / 2, 1)} – ` +
      `${number(match.losses + match.draws / 2, 1)} ${names[1]} (${number(match.games)} oyun)`) +
    (match.ci95 ? line("Δ Elo", `${signed(match.elo, 1)} [${match.ci95.map(value => signed(value, 1)).join(", ")}]` +
      (match.sprt ? ` · SPRT: ${VERDICTS[match.sprt]}` : "")) : "") +
    (eas ? line("EAS V6", `${names[0]} ${number(eas.Candidate)} / ${names[1]} ${number(eas.Baseline)}`) : "") +
    '<button id="watch-test">Maçları izle</button>';
}

function mistakes(errors) {
  const chosen = errors.filter(move => move.selected && move.usable), families = new Set(chosen.map(move => move.family));
  text("selection-summary", errors.length ? `${number(chosen.length)} seçili · ${number(families.size)} aile` : "");
  $("train-button").disabled = panel.active || families.size < 2;
  $("stage-errors").disabled = panel.active || !errors.length;
  html("errors-table", rows(errors.map(move => {
    const {review, diagnosis} = move.analysis;
    const checked = !review ? DIAGNOSES[diagnosis] : move.proven ? "Üst bütçede doğrulandı" : "Üst bütçede doğrulanmadı";
    const use = move.usable ? "Uygun" : move.proven ? "Şah altında veya bitmiş konum" : "Eğitime alınmaz";
    return [
      `<input type="checkbox" data-mistake="${move.id}" aria-label="${esc(move.san)} hatasını seç" ` +
        `${move.selected && move.usable ? "checked" : ""} ${panel.active || !move.usable ? "disabled" : ""}>`,
      `<span class="mono">#${move.game_number} · ${move.ply} (${esc(move.san)})</span>`,
      `<span class="mono">${esc(move.uci)} → <strong>${esc(move.verdict.best.move)}</strong></span>`,
      `<span class="mono">${percent(move.loss, 1)}</span>`,
      `<span class="subtle">${checked} · ${use}</span>`,
      `<button data-game="${move.game_id}" data-ply="${move.ply}">İncele</button> ` +
        `<button data-stages="${move.id}" ${panel.active ? "disabled" : ""}>Aşamalar</button>`
    ];
  })));
}

on($("promote-candidate"), "click", async () => select(await start("promote", {}, maker(panel.run).id)));
on($("power-result"), "click", event => event.target.id === "watch-test" && showGames(test.id, {match: true}));
on($("errors-table"), "change", async event => {
  try {
    await post(`/api/moves/${event.target.dataset.mistake}/select`, {selected: event.target.checked});
  } finally {
    await update();
  }
});
on($("errors-table"), "click", event => {
  const {game, ply, stages} = event.target.dataset;
  if (game) return showGames(panel.selected, {match: false, game: Number(game), ply: Number(ply)});
  if (stages) return startStages({moves: [Number(stages)]}, panel.run.source);
});
on($("stage-errors"), "click", () => startStages({}, panel.run.source));

on($("train-button"), "click", () => {
  fill($("train-form"), settings("train"));
  $("train-dialog").showModal();
});
on($("train-form"), "submit", async () => {
  const run = await start("train", values($("train-form")), panel.run.source);
  $("train-dialog").close();
  await select(run);
});

on($("import-button"), "click", () => $("import-dialog").showModal());
on($("pgn-file"), "change", async event => {
  $("import-form").elements.pgn.value = await event.target.files[0].text();
});
on($("import-form"), "submit", async () => {
  const run = await start("import", {}, null, $("import-form").elements.pgn.value);
  $("import-dialog").close();
  await showGames(run);
});

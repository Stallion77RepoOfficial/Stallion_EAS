/** The games view: learning games and power tests move by move, and the dialog that starts them. */

import {$, chart, esc, fill, html, number, on, options, percent, show, signed, text, values} from "./dom.js";
import {code, get, hasCandidate, maker, networks, open, panel, settings, start, update, views} from "./panel.js";

const NEWEST = {match: null, game: null, ply: null};
let choice = NEWEST;  // power tests or learning games, id of a game, number of moves; null follows the newest
let chosenIn = null;  // the run the choice belongs to
let game = null;

const lastPly = () => Math.min(choice.ply ?? Infinity, game.moves.length);

/** The position on the board, if there is one. */
export function position() {
  if (!game) return null;
  const ply = lastPly();
  return {fen: ply ? game.moves[ply - 1].fen_after : game.initial_fen, game_id: game.id, ply};
}

/** Opens the view with a game of a run. */
export function showGames(run, wanted = {}) {
  chosenIn = panel.selected = run;
  choice = {...NEWEST, ...wanted};
  return open("games");
}

/** The game on the board as long as it is running, another running one, or the last one. */
function newest(games) {
  const running = panel.active === panel.selected ? games.filter(item => item.result === "*") : [];
  return running.find(item => item.id === game?.id) ?? running[0] ?? games.at(-1);
}

views.push(async () => {
  if (chosenIn !== panel.selected) {
    chosenIn = panel.selected;
    choice = NEWEST;
  }
  const {run} = panel, match = choice.match ?? run?.match_games.length > 0;
  const games = (match ? run?.match_games : run?.games) ?? [];
  // Who looks at an earlier move stays in that game.
  const kept = choice.game ?? (choice.ply === null ? null : game?.id);
  const id = games.find(item => item.id === kept)?.id ?? newest(games)?.id;
  game = id ? await get(`/api/games/${id}`) : null;
  $("game-mode").value = match ? "match" : "selfplay";
  options("game-select", games.map(item => [item.id, `Oyun ${item.number} · ${item.result}`]), id);
  text("game-score", match ? matchScore(run) : learningScore(games));
  // The file of a match holds only finished games.
  const saved = games.some(item => !match || item.result !== "*");
  show("pgn-link", saved);
  if (saved) $("pgn-link").href = `/api/runs/${match ? `${run.id}/files/match` : `${run.source}/files/games`}.pgn`;
  $("new-run-button").disabled = Boolean(panel.active);
  draw();
});

function matchScore({summary, config}) {
  if (!summary.match) return "";
  const {wins, losses, draws, games} = summary.match;
  return `${code(summary.candidate_sha256)} ${number(wins + draws / 2, 1)} – ${number(losses + draws / 2, 1)} ` +
    `${code(summary.baseline_sha256)} · ${number(wins)}G / ${number(losses)}Y / ${number(draws)}B · ` +
    `${number(games)} / ${number(config.match_games)} oyun`;
}

function learningScore(games) {
  const count = result => games.filter(item => item.result === result).length;
  return games.length ? `Beyaz ${count("1-0")} · Siyah ${count("0-1")} · Beraberlik ${count("1/2-1/2")}` +
    (count("*") ? ` · Bitmemiş ${count("*")}` : "") : "";
}

/** The teacher's expected score for White after each number of moves. */
function teacherScores(moves) {
  const scores = new Map();
  for (const {ply, analysis} of moves) {
    if (analysis.played) scores.set(ply, analysis.played.white_wdl);
    else if (analysis.status === "agreed") scores.set(ply - 1, analysis.best.white_wdl);
  }
  return [...scores].sort(([a], [b]) => a - b).map(([x, y]) => ({x, y}));
}

function draw() {
  show("board", game);
  if (!game) {
    for (const id of ["board-title", "board-players", "move-counter", "move-list"]) text(id, "");
    html("move-detail", "<h2>Hamle</h2>");
    chart("evaluation-chart", []);
    chart("speed-chart", []);
    return;
  }
  const {moves} = game, ply = lastPly(), match = game.purpose === "match";
  text("board-title", `Oyun ${game.number}`);
  text("board-players", [game.white === game.black ? "" : `${game.white} (Beyaz) – ${game.black} (Siyah)`,
    game.result === "*" ? "" : game.result].filter(Boolean).join(" · "));
  const board = `/api/games/${game.id}/board.svg?ply=${ply}`;
  if ($("board").getAttribute("src") !== board) $("board").src = board;
  $("board").alt = `Oyun ${game.number}, ${ply}. yarım hamle`;
  text("move-counter", `${ply} / ${moves.length}`);
  html("move-list", moves.map(move => {
    const [, color, , , , turn] = move.fen_before.split(" ");
    return `<button data-ply="${move.ply}" class="${move.ply === ply ? "selected" : ""}">` +
      `<small>${turn}${color === "w" ? "." : "…"}</small>${esc(move.san)}${move.analysis.status === "confirmed" ? " ?" : ""}</button>`;
  }).join(""));

  text("evaluation-title", match ? "Değerlendirme · Beyaz (piyon)" : "Öğretmen · Beyazın beklenen puanı");
  chart("evaluation-chart", [{
    name: "Beyaz", color: "#1d5c42",
    points: match ? moves.map(move => ({x: move.ply - 1, y: move.search.cp_white / 100})) : teacherScores(moves)
  }], match ? {baseline: 0, label: value => signed(value, 1)} : {min: 0, max: 1, baseline: 0.5, label: percent});
  chart("speed-chart", [{
    name: "NPS", color: "#9c7645", points: moves.map(move => ({x: move.ply, y: move.search.nps}))
  }], {min: 0, label: value => `${number(value / 1000)}k`});
  html("move-detail", ply ? moveDetail(moves[ply - 1], match) :
    `<h2>Başlangıç konumu</h2><p class="subtle mono">${esc(game.initial_fen)}</p>`);
}

function moveDetail({san, uci, fen_before, search, analysis}, match) {
  const white = fen_before.split(" ")[1] === "w";
  const facts = [["Derinlik", search.depth], ["Düğüm", search.nodes], ["NPS", search.nps]];
  const lines = [
    `<p class="subtle">${esc(white ? game.white : game.black)} · ${white ? "Beyaz" : "Siyah"}` +
      `${"seconds" in search ? ` · ${number(search.seconds, 3)} sn` : ""}</p>`,
    "depth" in search ? `<dl>${facts.map(([name, value]) => `<div><dt>${name}</dt><dd>${number(value)}</dd></div>`).join("")}</dl>` : "",
    match ? `<p class="mono">Beyaz: ${signed(search.cp_white / 100, 2)}</p>` : "",
    analysis.best ? `<p class="mono">Oynanan: <strong>${esc(uci)}</strong> · Öğretmen: <strong>${esc(analysis.best.move)}</strong>` +
      ` · Kayıp: ${percent(analysis.loss, 1)}</p>` : "",
    search.pv_san ? `<p class="subtle mono">${esc(search.pv_san)}</p>` : ""
  ];
  return `<h2 class="move-title">${esc(san)}</h2>${lines.join("")}`;
}

/** Shows the position after a number of moves; null follows the game. */
function moveTo(ply) {
  if (!game) return;
  choice = {...choice, ply: ply && Math.max(0, Math.min(ply, game.moves.length))};
  draw();
}

on($("game-mode"), "change", event => {
  choice = {...NEWEST, match: event.target.value === "match"};
  return update();
});
on($("game-select"), "change", event => {
  choice = {...choice, game: Number(event.target.value), ply: null};
  return update();
});
on($("move-list"), "click", event => {
  const button = event.target.closest("[data-ply]");
  if (button) moveTo(Number(button.dataset.ply));
});
on($("first-move"), "click", () => moveTo(0));
on($("previous-move"), "click", () => moveTo(lastPly() - 1));
on($("next-move"), "click", () => moveTo(lastPly() + 1));
on($("last-move"), "click", () => moveTo(null));
on(document, "keydown", event => {
  const step = {ArrowLeft: -1, ArrowRight: 1}[event.key];
  if (!step || !game || panel.view !== "games" || event.target.closest("dialog, input, select, textarea")) return;
  event.preventDefault();
  moveTo(lastPly() + step);
});

// Starting games

/** Runs with a candidate; only the newest one of those with the same pair of networks. */
function candidates() {
  const pairs = new Map();
  for (const run of panel.runs.filter(hasCandidate)) {
    const pair = `${code(run.summary.candidate_sha256)} / ${code(run.summary.baseline_sha256)}`;
    if (!pairs.has(pair)) pairs.set(pair, run);
  }
  return [...pairs].map(([pair, run]) => [run.id, pair]);
}

function showStartKind() {
  const match = $("start-kind").value === "match";
  for (const [id, chosen] of [["start-learning", !match], ["start-match", match]]) {
    $(id).disabled = !chosen;
    show(id, chosen);
  }
}

on($("start-kind"), "change", showStartKind);
on($("new-run-button"), "click", () => {
  const tested = maker(panel.run), choices = candidates();
  const pair = tested && `${code(tested.summary.candidate_sha256)} / ${code(tested.summary.baseline_sha256)}`;
  options("start-network", networks());
  options("start-candidate", choices, choices.find(([, name]) => name === pair)?.[0] ?? choices[0]?.[0]);
  fill($("start-learning"), {...settings("cycle"), model_run_id: null});
  fill($("start-match"), settings("compare"));
  $("start-kind").value = tested || choice.match ? "match" : "selfplay";
  showStartKind();
  $("run-dialog").showModal();
});
on($("run-form"), "submit", async () => {
  const match = $("start-kind").value === "match";
  const run = match ? await start("compare", values($("start-match")), $("start-candidate").value)
    : await start("cycle", values($("start-learning")));
  $("run-dialog").close();
  await showGames(run, match ? {match} : {});
});

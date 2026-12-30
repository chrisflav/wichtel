// The page: start (create a round), `/o#<token>` (organising), `/p#<token>` (a participant).
// The token stays in the fragment, which the browser never sends to a server, and goes to the
// API as a bearer token. Everything shown is put in with `textContent`: no markup from data.
"use strict";

(function () {
  const { strings, explain, note, examples } = window.I18N;
  let lang = localStorage.getItem("wichtel.lang") ||
    ((navigator.language || "de").toLowerCase().startsWith("en") ? "en" : "de");
  const t = (k) => (strings[lang] && strings[lang][k]) || strings.en[k] || k;

  /** An element: `el("p", { class: "x", onclick: f }, "text", child, …)`. */
  function el(tag, attrs, ...children) {
    const e = document.createElement(tag);
    for (const [k, v] of Object.entries(attrs || {})) {
      if (v === undefined || v === null || v === false) continue;
      if (k.startsWith("on")) e.addEventListener(k.slice(2), v);
      else if (k === "class") e.className = v;
      else if (k === "value") e.value = v;
      else if (k === "checked") e.checked = !!v;
      else e.setAttribute(k, v === true ? "" : v);
    }
    for (const c of children.flat()) {
      if (c === null || c === undefined || c === false) continue;
      e.append(c instanceof Node ? c : document.createTextNode(String(c)));
    }
    return e;
  }

  async function api(method, path, body, token) {
    const headers = { "Content-Type": "application/json" };
    if (token) headers.Authorization = "Bearer " + token;
    const res = await fetch("/api/" + path, {
      method, headers, body: body === undefined ? undefined : JSON.stringify(body),
    });
    let data = {};
    try { data = await res.json(); } catch (_) { /* not JSON */ }
    return { status: res.status, ok: res.ok, data };
  }

  const main = () => document.getElementById("main");
  const token = decodeURIComponent(location.hash.slice(1));

  function when(seconds) {
    return new Date(seconds * 1000).toLocaleString(lang === "de" ? "de-DE" : "en-GB");
  }

  function errorBox(data) {
    const box = el("div", { class: "error" }, data.error || t("error"));
    for (const d of data.errors || []) {
      box.append(el("div", { class: "diag" }, `${t("line")} ${d.line}:${d.column}: ${d.message}`));
    }
    for (const i of data.issues || []) box.append(el("div", { class: "issue" }, explain(lang, i)));
    return box;
  }

  function copyButton(text) {
    const b = el("button", { type: "button", class: "small", onclick: async () => {
      try { await navigator.clipboard.writeText(text); b.textContent = t("copied"); } catch (_) { /* no clipboard */ }
    } }, t("copy"));
    return b;
  }

  function linkList(links) {
    if (!links || links.length === 0) return null;
    return el("div", { class: "links" }, el("p", {}, t("links")),
      el("ul", {}, links.map((l) => el("li", {}, el("strong", {}, l.name), " ",
        el("code", {}, l.link), " ", copyButton(l.link)))));
  }

  function header() {
    const sel = el("select", { "aria-label": t("language"), onchange: (e) => {
      lang = e.target.value; localStorage.setItem("wichtel.lang", lang); route();
    } }, el("option", { value: "de" }, "Deutsch"), el("option", { value: "en" }, "English"));
    sel.value = lang;
    document.title = t("title");
    document.documentElement.lang = lang;
    return el("header", {}, el("a", { href: "/", class: "brand" }, "🎁 ", t("title")), sel);
  }

  function field(label, input) { return el("label", {}, el("span", {}, label), input); }

  // ---------------------------------------------------------------- start

  function start() {
    const f = {
      name: el("input", { required: true, maxlength: 100 }),
      date: el("input", { type: "date" }),
      budget: el("input", { maxlength: 40, placeholder: "25 €" }),
      description: el("textarea", { rows: 3, maxlength: 4000 }),
      locale: el("select", {}, el("option", { value: "de" }, "Deutsch"), el("option", { value: "en" }, "English")),
      creationToken: el("input", { type: "password", autocomplete: "off" }),
    };
    f.locale.value = lang;
    const out = el("div");
    const form = el("form", { onsubmit: async (e) => {
      e.preventDefault();
      const r = await api("POST", "rounds", {
        name: f.name.value, date: f.date.value, budget: f.budget.value,
        description: f.description.value, locale: f.locale.value,
        creationToken: f.creationToken.value || undefined,
      });
      out.replaceChildren();
      if (!r.ok) { out.append(errorBox(r.data)); return; }
      const link = r.data.organiserLink;
      out.append(el("div", { class: "notice" }, el("p", {}, t("created")),
        el("p", {}, el("a", { href: link }, link), " ", copyButton(link))));
      form.remove();
    } },
      field(t("roundName"), f.name), field(t("date"), f.date), field(t("budget"), f.budget),
      field(t("description"), f.description), field(t("locale"), f.locale),
      field(t("creationToken"), f.creationToken),
      el("button", { type: "submit" }, t("create")));
    main().replaceChildren(header(), el("p", { class: "tagline" }, t("tagline")),
      el("section", {}, el("h1", {}, t("newRound")), form, out));
  }

  // ---------------------------------------------------------------- organiser

  async function organiser() {
    const r = await api("GET", "round", undefined, token);
    if (!r.ok) { main().replaceChildren(header(), errorBox({ error: t("badLink") })); return; }
    const round = r.data;
    const reload = () => organiser();
    const drawn = round.drawn;

    // The round's details.
    const d = {
      name: el("input", { value: round.name, maxlength: 100 }),
      date: el("input", { value: round.date, maxlength: 40 }),
      budget: el("input", { value: round.budget, maxlength: 40 }),
      description: el("textarea", { rows: 3, maxlength: 4000, value: round.description }),
      locale: el("select", {}, el("option", { value: "de" }, "Deutsch"), el("option", { value: "en" }, "English")),
      organiserMaySee: el("input", { type: "checkbox", checked: round.organiserMaySee, disabled: drawn }),
    };
    d.locale.value = round.locale;
    const detailsOut = el("span", { class: "status" });
    const details = el("form", { onsubmit: async (e) => {
      e.preventDefault();
      const res = await api("PATCH", "round", {
        name: d.name.value, date: d.date.value, budget: d.budget.value,
        description: d.description.value, locale: d.locale.value,
        organiserMaySee: d.organiserMaySee.checked,
      }, token);
      detailsOut.replaceChildren(res.ok ? t("saved") : errorBox(res.data));
    } }, field(t("roundName"), d.name), field(t("date"), d.date), field(t("budget"), d.budget),
      field(t("description"), d.description), field(t("locale"), d.locale),
      el("label", { class: "check" }, d.organiserMaySee, t("organiserMaySee")),
      el("button", { type: "submit" }, t("save")), detailsOut);

    // Participants.
    const keys = round.participants.map((p) => p.key);
    const pf = {
      name: el("input", { maxlength: 100, required: true }),
      key: el("input", { maxlength: 40, pattern: "[a-z][a-z0-9_]*" }),
      household: el("input", { maxlength: 60 }),
      groups: el("input", { placeholder: t("commaSeparated") }),
      partner: el("select", {}, el("option", { value: "" }, t("none")),
        keys.map((k) => el("option", { value: k }, k))),
      tags: el("input", { placeholder: t("commaSeparated") }),
      email: el("input", { type: "email", maxlength: 254 }),
      zulip: el("input", { type: "email", maxlength: 254 }),
    };
    let editing = null;
    const pOut = el("div");
    const split = (s) => s.split(",").map((x) => x.trim()).filter((x) => x);
    const pForm = el("form", { class: "participant", onsubmit: async (e) => {
      e.preventDefault();
      const body = {
        name: pf.name.value, household: pf.household.value, groups: split(pf.groups.value),
        partner: pf.partner.value, tags: split(pf.tags.value), email: pf.email.value,
        zulip: pf.zulip.value,
      };
      if (pf.key.value) body.key = pf.key.value;
      const res = editing
        ? await api("PUT", "round/participants/" + editing, body, token)
        : await api("POST", "round/participants", body, token);
      if (!res.ok) { pOut.replaceChildren(errorBox(res.data)); return; }
      reload();
    } }, field(t("name"), pf.name), field(t("key"), pf.key), field(t("household"), pf.household),
      field(t("groups"), pf.groups), field(t("partner"), pf.partner), field(t("tags"), pf.tags),
      field(t("email"), pf.email), field(t("zulip"), pf.zulip),
      el("button", { type: "submit" }, t("add")), pOut);
    const startEdit = (p) => {
      editing = p.id;
      pf.name.value = p.name; pf.key.value = p.key; pf.household.value = p.household;
      pf.groups.value = p.groups.join(", "); pf.partner.value = p.partner;
      pf.tags.value = p.tags.join(", "); pf.email.value = p.email; pf.zulip.value = p.zulip;
      pForm.querySelector("button[type=submit]").textContent = t("save");
      pForm.scrollIntoView({ behavior: "smooth" });
    };
    const linkOut = el("div");
    const table = el("table", {}, el("thead", {}, el("tr", {},
      [t("name"), t("key"), t("household"), t("groups"), t("partner"), t("tags"), t("status"), ""]
        .map((h) => el("th", {}, h)))),
      el("tbody", {}, round.participants.map((p) => el("tr", {},
        el("td", {}, p.name, p.email ? el("div", { class: "muted" }, p.email) : null,
          p.zulip ? el("div", { class: "muted" }, "Zulip: " + p.zulip) : null),
        el("td", {}, el("code", {}, p.key)), el("td", {}, p.household), el("td", {}, p.groups.join(", ")),
        el("td", {}, p.partner), el("td", {}, p.tags.join(", ")),
        el("td", {}, [p.linked ? t("linked") : t("notLinked"), p.seen ? t("seen") : null,
          p.seenBefore ? t("seenBefore") : null, p.linksIssued > 1 ? t("linksIssued")(p.linksIssued) : null,
          p.hasWishlist ? t("hasWishlist") : null].filter((x) => x).join(" · ")),
        el("td", { class: "row-actions" },
          drawn ? null : el("button", { type: "button", class: "small", onclick: () => startEdit(p) }, t("edit")),
          drawn ? null : el("button", { type: "button", class: "small", onclick: async () => {
            await api("DELETE", "round/participants/" + p.id, undefined, token); reload();
          } }, t("remove")),
          el("button", { type: "button", class: "small", onclick: async () => {
            const res = await api("POST", `round/participants/${p.id}/link`, undefined, token);
            linkOut.replaceChildren(res.ok
              ? (res.data.link ? linkList([{ name: p.name, link: res.data.link }]) : el("p", {}, t("saved")))
              : errorBox(res.data));
          } }, t("newLink")))))));

    // Rules.
    const rules = el("textarea", { class: "rules", rows: 12, spellcheck: "false", value: round.rules, disabled: drawn });
    const rulesOut = el("div", { class: "diagnostics" });
    let timer = null;
    const showCheck = (data) => {
      rulesOut.replaceChildren();
      if (data.ok && (data.warnings || []).length === 0) rulesOut.append(el("p", { class: "ok" }, t("rulesOk")));
      for (const x of (data.errors || []).concat(data.warnings || [])) {
        rulesOut.append(el("div", { class: x.warning ? "warn" : "diag" },
          `${x.warning ? t("warning") : t("error")}, ${t("line")} ${x.line}:${x.column}: ${x.message}`));
      }
    };
    const checkRules = async () => {
      const res = await api("POST", "rules/check", { rules: rules.value });
      showCheck(res.data);
    };
    rules.addEventListener("input", () => { clearTimeout(timer); timer = setTimeout(checkRules, 400); });
    const exampleButtons = el("div", { class: "examples" }, el("span", {}, t("examples") + ": "),
      examples.map((x) => el("button", { type: "button", class: "small", disabled: drawn, onclick: () => {
        rules.value = rules.value.replace(/\s*$/, "\n") + x.text + "\n"; checkRules();
      } }, x[lang] || x.en)));
    const reference = el("details", {}, el("summary", {}, t("reference")));
    api("GET", "rules/reference").then((res) => {
      if (!res.ok) return;
      const row = (b) => el("li", {}, el("code", {}, b.form), " — ", b.doc);
      reference.append(el("ul", {}, res.data.facts.map(row)), el("ul", {}, res.data.meanings.map(row)));
    });
    const rulesForm = el("form", { onsubmit: async (e) => {
      e.preventDefault();
      const res = await api("PUT", "round/rules", { rules: rules.value }, token);
      if (res.ok) { showCheck(res.data); rulesOut.prepend(el("p", { class: "ok" }, t("saved"))); }
      else rulesOut.replaceChildren(errorBox(res.data));
    } }, el("p", { class: "muted" }, t("rulesHelp")), rules, exampleButtons, reference,
      el("div", { class: "buttons" },
        el("button", { type: "button", onclick: checkRules }, t("checkRules")),
        el("button", { type: "submit", disabled: drawn }, t("saveRules"))), rulesOut);

    // Feasibility.
    const feasOut = el("div");
    const feasibility = el("div", {}, el("button", { type: "button", onclick: async () => {
      const res = await api("GET", "round/check", undefined, token);
      feasOut.replaceChildren();
      if (!res.ok) { feasOut.append(errorBox(res.data)); return; }
      const c = res.data;
      feasOut.append(el("p", { class: c.feasible ? "ok" : "error" },
        c.feasible === true ? t("feasible") : c.feasible === false ? t("infeasible") : t("unknown")));
      for (const i of c.issues) {
        feasOut.append(el("div", { class: "issue" }, explain(lang, i),
          i.rules.length ? el("ul", {}, i.rules.map((x) => el("li", {}, el("code", {}, x.text || "")))) : null));
      }
      for (const n of c.notes) feasOut.append(el("div", { class: "warn" }, note(lang, n)));
      if (c.secretRounds > 0) feasOut.append(el("div", { class: "warn" }, t("secretHistory")));
      for (const w of c.warnings) feasOut.append(el("div", { class: "warn" }, `${t("line")} ${w.line}: ${w.message}`));
      if (c.options.length) {
        feasOut.append(el("details", {}, el("summary", {}, t("options")),
          el("ul", {}, c.options.map((o) => el("li", {}, `${o.name}: ${o.count}`)))));
      }
    } }, t("check")), feasOut);

    // Drawing.
    const actOut = el("div");
    const act = async (method, path, after) => {
      const res = await api(method, path, undefined, token);
      actOut.replaceChildren(res.ok ? after(res.data) : errorBox(res.data));
    };
    const actions = el("div", {},
      el("p", { class: "state" }, drawn ? `${t("drawn")}: ${when(round.drawnAt)}` : t("notDrawn"),
        drawn && !round.revealed ? el("span", { class: "muted" }, " — " + t("secret")) : null),
      el("div", { class: "buttons" },
        drawn ? null : el("button", { type: "button", onclick: () => act("POST", "round/invite", (x) => linkList(x.links) || el("p", {}, t("saved"))) }, t("invite")),
        drawn ? null : el("button", { type: "button", class: "primary", onclick: () => act("POST", "round/draw", (x) => {
          const box = el("div", {}, el("p", { class: "ok" }, t("drawDone")), linkList(x.links));
          setTimeout(() => organiser().then(() => main().querySelector("#act-out")?.replaceChildren(box)), 0);
          return box;
        }) }, t("draw")),
        drawn && round.revealed ? el("button", { type: "button", onclick: () => act("GET", "round/draw", (x) =>
          el("table", {}, el("tbody", {}, x.pairs.map((p) => el("tr", {}, el("td", {}, p.giver),
            el("td", { class: "muted" }, t("giver")), el("td", {}, p.receiver)))))) }, t("readDraw")) : null,
        drawn ? el("button", { type: "button", onclick: () => act("POST", "round/next", (x) =>
          el("div", { class: "notice" }, el("p", {}, t("nextCreated")),
            el("p", {}, el("a", { href: x.organiserLink }, x.organiserLink), " ", copyButton(x.organiserLink)))) }, t("next")) : null,
        drawn ? el("button", { type: "button", class: "danger", onclick: () => {
          if (confirm(t("confirmUndo"))) act("DELETE", "round/draw", () => { setTimeout(reload, 0); return el("p", {}, t("saved")); });
        } }, t("undo")) : null),
      actOut);
    actOut.id = "act-out";

    const historyBox = el("div");
    api("GET", "round/history", undefined, token).then((res) => {
      if (res.ok && res.data.rounds.length) {
        historyBox.append(el("h2", {}, t("history")), el("ul", {},
          res.data.rounds.map((x) => el("li", {}, `${x.name}${x.date ? " (" + x.date + ")" : ""}`,
            x.revealed ? null : el("span", { class: "muted" }, " — " + t("secretRound"))))));
      }
    });

    main().replaceChildren(header(),
      el("h1", {}, round.name, el("span", { class: "muted" }, " — " + t("organiser"))),
      el("section", {}, el("h2", {}, t("details")), details),
      el("section", {}, el("h2", {}, t("participants") + ` (${round.participants.length})`), table, linkOut,
        drawn ? null : pForm),
      el("section", {}, el("h2", {}, t("rules")), rulesForm),
      el("section", {}, el("h2", {}, t("feasibility")), feasibility),
      el("section", {}, el("h2", {}, t("actions")), actions),
      historyBox);
  }

  // ---------------------------------------------------------------- participant

  function thread(title, items, to, theirName) {
    const input = el("textarea", { rows: 2, maxlength: 2000, placeholder: t("write") });
    const out = el("div");
    const form = el("form", { onsubmit: async (e) => {
      e.preventDefault();
      if (!input.value.trim()) return;
      const res = await api("POST", "me/messages", { to, text: input.value }, token);
      if (res.ok) participant(); else out.replaceChildren(errorBox(res.data));
    } }, input, el("button", { type: "submit" }, t("send")), out);
    return el("div", { class: "thread" }, el("h3", {}, title),
      el("ul", { class: "messages" }, items.map((m) => el("li", { class: m.fromMe ? "mine" : "theirs" },
        el("span", { class: "who" }, m.fromMe ? t("you") : theirName), " ",
        el("span", { class: "when" }, when(m.sentAt)), el("div", { class: "text" }, m.text)))),
      form);
  }

  async function participant() {
    const r = await api("GET", "me", undefined, token);
    if (!r.ok) { main().replaceChildren(header(), errorBox({ error: t("badLink") })); return; }
    const { round, me, receiver, seenAt, seenBefore, seenEarlierAt, reissued, earlierLinks } = r.data;
    if (!localStorage.getItem("wichtel.lang") && round.locale) lang = round.locale;

    const wish = el("textarea", { rows: 6, maxlength: 4000, value: me.wishlist });
    const wishOut = el("span", { class: "status" });
    const wishForm = el("form", { onsubmit: async (e) => {
      e.preventDefault();
      const res = await api("PUT", "me/wishlist", { wishlist: wish.value }, token);
      wishOut.replaceChildren(res.ok ? t("saved") : errorBox(res.data));
    } }, el("p", { class: "muted" }, t("wishlistHelp")), wish, el("button", { type: "submit" }, t("save")), wishOut);

    const receiverBox = el("div");
    const showReceiver = (rc, at) => {
      receiverBox.replaceChildren(el("div", { class: "receiver" },
        el("p", {}, t("youGiveTo"), ": ", el("strong", { class: "big" }, rc.name)),
        el("h3", {}, t("theirWishlist")),
        rc.wishlist ? el("pre", { class: "wishlist" }, rc.wishlist) : el("p", { class: "muted" }, t("noWishlist")),
        at ? el("p", { class: "muted" }, `${t("firstSeen")}: ${when(at)}. ${t("firstSeenHelp")}`) : null));
    };
    // An undone draw, and a receiver shown in it, stay visible.
    const undoneBox = el("div", {},
      round.undoneDraws > 0 ? el("p", { class: "warn" }, t("undone")(round.undoneDraws, when(round.undoneAt))) : null,
      seenBefore ? el("p", { class: "warn" }, t("seenBeforeNote")(when(seenBefore))) : null,
      seenEarlierAt ? el("p", { class: "warn" }, t("seenEarlierNote")(when(seenEarlierAt))) : null,
      reissued > 0 ? el("div", { class: "muted" }, el("p", {}, t("reissuedNote")(reissued)),
        el("ul", {}, (earlierLinks || []).map((l) =>
          el("li", {}, t("earlierLink")(l.number, when(l.issuedAt), l.shownAt ? when(l.shownAt) : null))))) : null);
    if (!round.drawn) receiverBox.append(el("p", {}, t("notYetDrawn")));
    else if (receiver) showReceiver(receiver, seenAt);
    else {
      receiverBox.append(el("button", { type: "button", class: "primary", onclick: async () => {
        const res = await api("POST", "me/reveal", undefined, token);
        if (res.ok) { showReceiver(res.data.receiver, res.data.seenAt); loadMessages(res.data.receiver.name); }
        else receiverBox.append(errorBox(res.data));
      } }, t("reveal")));
    }

    const messagesBox = el("section");
    async function loadMessages(receiverName) {
      const res = await api("GET", "me/messages", undefined, token);
      if (!res.ok) return;
      messagesBox.replaceChildren(el("h2", {}, t("messages")),
        thread(t("toReceiver"), res.data.withReceiver, "receiver", receiverName || t("them")),
        thread(t("fromGiver"), res.data.withGiver, "giver", t("yourWichtel")));
    }
    if (round.drawn && receiver) loadMessages(receiver.name);

    main().replaceChildren(header(),
      el("h1", {}, `${t("hello")} ${me.name}!`),
      el("section", { class: "round" }, el("h2", {}, round.name),
        round.date ? el("p", {}, `${t("date")}: ${round.date}`) : null,
        round.budget ? el("p", {}, `${t("budget")}: ${round.budget}`) : null,
        round.description ? el("p", { class: "description" }, round.description) : null),
      el("section", {}, undoneBox, receiverBox),
      el("section", {}, el("h2", {}, t("yourWishlist")), wishForm),
      messagesBox);
  }

  function route() {
    const path = location.pathname.replace(/\/+$/, "");
    if (path === "/o" && token) organiser();
    else if (path === "/p" && token) participant();
    else start();
  }

  window.addEventListener("hashchange", route);
  route();
})();

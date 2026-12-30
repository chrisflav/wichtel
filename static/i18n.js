// The page's words, in German and English, and the explanations of an impossible draw.
// Loaded by the page and by the tests (`node --test tests/`), so it touches no DOM.
(function (root) {
  "use strict";

  const strings = {
    de: {
      title: "Wichteln",
      tagline: "Wichteln mit Regeln: wer wen beschenkt, entscheidet das Los — innerhalb eurer Regeln.",
      language: "Sprache",
      // Start
      newRound: "Neue Wichtelrunde",
      roundName: "Name der Runde",
      date: "Datum",
      budget: "Budget",
      description: "Beschreibung",
      locale: "Sprache der Nachrichten",
      creationToken: "Zugangscode (falls der Server einen verlangt)",
      create: "Runde anlegen",
      created: "Die Runde ist angelegt. Speichere diesen Link: er ist dein Zugang als Organisator und wird nicht noch einmal angezeigt.",
      // Organiser
      organiser: "Organisation",
      details: "Die Runde",
      save: "Speichern",
      saved: "Gespeichert.",
      organiserMaySee: "Ich als Organisator darf die Auslosung sehen (wird bei der Auslosung festgelegt)",
      participants: "Teilnehmende",
      name: "Name",
      key: "Kürzel",
      household: "Haushalt",
      groups: "Gruppen",
      partner: "Partner/in",
      tags: "Merkmale",
      email: "E-Mail",
      zulip: "Zulip",
      status: "Stand",
      add: "Hinzufügen",
      remove: "Entfernen",
      edit: "Bearbeiten",
      cancel: "Abbrechen",
      newLink: "Neuer Link",
      commaSeparated: "durch Kommas getrennt",
      none: "—",
      linked: "Link verteilt",
      notLinked: "noch kein Link",
      seen: "hat nachgesehen",
      seenBefore: "hat in einer zurückgenommenen Auslosung nachgesehen",
      hasWishlist: "Wunschzettel",
      rules: "Regeln",
      rulesHelp: "Die Regeln sind ein kleines Datalog: jede Zeile verbietet, erzwingt oder bevorzugt Paare. Die Beschreibung steht in docs/rules.md.",
      checkRules: "Regeln prüfen",
      saveRules: "Regeln speichern",
      rulesOk: "Die Regeln sind in Ordnung.",
      examples: "Beispiele",
      reference: "Was die Regeln kennen",
      feasibility: "Ist eine Auslosung möglich?",
      check: "Prüfen",
      feasible: "Ja, eine Auslosung ist möglich.",
      infeasible: "Nein, so ist keine Auslosung möglich:",
      unknown: "Das ließ sich nicht entscheiden:",
      options: "Mögliche Beschenkte je Person",
      actions: "Auslosen",
      invite: "Einladungen verschicken",
      draw: "Jetzt auslosen",
      undo: "Auslosung zurücknehmen",
      confirmUndo: "Die Auslosung wirklich zurücknehmen? Alle sehen danach niemanden mehr, Nachrichten gehen verloren.",
      readDraw: "Auslosung ansehen",
      next: "Nächste Runde anlegen",
      nextCreated: "Die nächste Runde ist angelegt; sie kennt diese als Vorjahr. Ihr Link:",
      drawn: "Ausgelost",
      notDrawn: "Noch nicht ausgelost",
      drawDone: "Ausgelost! Alle mit E-Mail oder Zulip sind benachrichtigt.",
      links: "Diese Links bitte selbst weitergeben — jeder nur an die eine Person. Sie werden nicht noch einmal angezeigt.",
      copy: "Kopieren",
      copied: "Kopiert",
      secret: "Die Auslosung ist geheim, auch vor dir.",
      giver: "schenkt",
      history: "Frühere Runden dieser Reihe",
      secretRound: "geheim gelost: die Regeln kennen ihre Paare nicht (gave)",
      secretHistory: "Frühere Runden dieser Reihe wurden geheim gelost. Ihre Paare stehen nicht in gave(G, R, Ago), sonst könnte man sie über die Prüfung oder die Auslosung herausfinden. Wer bisherige Paare ausschließen will, lost mit „Organisator darf die Auslosung sehen“ oder schreibt sie selbst als Fakten auf: gave(anna, ben, 1).",
      // Participant
      hello: "Hallo",
      yourWishlist: "Dein Wunschzettel",
      wishlistHelp: "Den sieht nur, wer dich beschenkt.",
      notYetDrawn: "Noch ist nicht ausgelost. Schreib schon mal deinen Wunschzettel!",
      reveal: "Zeigen, wen ich beschenke",
      youGiveTo: "Du beschenkst",
      theirWishlist: "Wunschzettel",
      noWishlist: "Noch kein Wunschzettel.",
      firstSeen: "Zum ersten Mal angezeigt",
      firstSeenHelp: "Warst du das nicht? Dann hat jemand anderes deinen Link geöffnet; sag dem Organisator Bescheid.",
      undone: (n, at) => `Die Auslosung dieser Runde wurde ${n === 1 ? "einmal" : n + "-mal"} zurückgenommen, zuletzt am ${at}, und neu gelost.`,
      seenBeforeNote: (at) => `Dein Link hat dir in einer zurückgenommenen Auslosung dieser Runde schon jemanden gezeigt, zuerst am ${at}. Warst du das nicht, sag dem Organisator Bescheid.`,
      seenEarlierNote: (at) => `Ein früherer Link hat dir in dieser Auslosung schon gezeigt, wen du beschenkst, zuerst am ${at}. Warst du das nicht, sag dem Organisator Bescheid.`,
      reissuedNote: (n) => `Dein Link wurde ${n === 1 ? "einmal" : n + "-mal"} durch einen neuen ersetzt.`,
      earlierLink: (n, issued, shown) => `Link ${n}, ausgegeben am ${issued}: ${shown ? "hat dir am " + shown + " zum ersten Mal jemanden gezeigt" : "hat niemanden gezeigt"}.`,
      linksIssued: (n) => `${n} Links ausgegeben`,
      messages: "Nachrichten",
      toReceiver: "An die Person, die du beschenkst (sie weiß nicht, dass du es bist)",
      fromGiver: "Mit deinem Wichtel (du weißt nicht, wer es ist)",
      you: "Du",
      yourWichtel: "Dein Wichtel",
      them: "Beschenkte/r",
      write: "Schreiben…",
      send: "Senden",
      // Errors
      badLink: "Dieser Link ist nicht (mehr) gültig.",
      error: "Fehler",
      line: "Zeile",
      warning: "Hinweis",
    },
    en: {
      title: "Secret Santa",
      tagline: "Secret Santa with rules: the draw decides who gives to whom — within your rules.",
      language: "Language",
      newRound: "New round",
      roundName: "Name of the round",
      date: "Date",
      budget: "Budget",
      description: "Description",
      locale: "Language of the messages",
      creationToken: "Access code (if the server asks for one)",
      create: "Create the round",
      created: "The round is created. Keep this link: it is your access as the organiser, and it is not shown again.",
      organiser: "Organising",
      details: "The round",
      save: "Save",
      saved: "Saved.",
      organiserMaySee: "I as the organiser may see the draw (fixed when drawing)",
      participants: "Participants",
      name: "Name",
      key: "Key",
      household: "Household",
      groups: "Groups",
      partner: "Partner",
      tags: "Tags",
      email: "Email",
      zulip: "Zulip",
      status: "Status",
      add: "Add",
      remove: "Remove",
      edit: "Edit",
      cancel: "Cancel",
      newLink: "New link",
      commaSeparated: "comma-separated",
      none: "—",
      linked: "link handed out",
      notLinked: "no link yet",
      seen: "has looked",
      seenBefore: "looked in an undone draw",
      hasWishlist: "wish list",
      rules: "Rules",
      rulesHelp: "The rules are a small datalog: each line forbids, requires or prefers pairs. docs/rules.md describes them.",
      checkRules: "Check rules",
      saveRules: "Save rules",
      rulesOk: "The rules are fine.",
      examples: "Examples",
      reference: "What the rules know",
      feasibility: "Is a draw possible?",
      check: "Check",
      feasible: "Yes, a draw is possible.",
      infeasible: "No, no draw is possible like this:",
      unknown: "This could not be decided:",
      options: "Possible receivers per person",
      actions: "Draw",
      invite: "Send invitations",
      draw: "Draw now",
      undo: "Undo the draw",
      confirmUndo: "Really undo the draw? Nobody sees a receiver any more, and the messages are lost.",
      readDraw: "Show the draw",
      next: "Create the next round",
      nextCreated: "The next round is created; it knows this one as last year. Its link:",
      drawn: "Drawn",
      notDrawn: "Not drawn yet",
      drawDone: "Drawn! Everyone with email or Zulip has been told.",
      links: "Please pass these links on yourself — each to its one person only. They are not shown again.",
      copy: "Copy",
      copied: "Copied",
      secret: "The draw is secret, from you too.",
      giver: "gives to",
      history: "Earlier rounds of this series",
      secretRound: "drawn in secret: the rules do not know its pairs (gave)",
      secretHistory: "Earlier rounds of this series were drawn in secret. Their pairs are not in gave(G, R, Ago), or they could be found out through the check or the draw. To rule out earlier pairs, draw with \u201corganiser may see the draw\u201d, or write them down as facts: gave(anna, ben, 1).",
      hello: "Hello",
      yourWishlist: "Your wish list",
      wishlistHelp: "Only the one who gives to you sees it.",
      notYetDrawn: "The draw has not happened yet. Write your wish list in the meantime!",
      reveal: "Show whom I give to",
      youGiveTo: "You give to",
      theirWishlist: "Wish list",
      noWishlist: "No wish list yet.",
      firstSeen: "First shown",
      firstSeenHelp: "Was that not you? Then someone else opened your link; tell the organiser.",
      undone: (n, at) => `The draw of this round was undone ${n === 1 ? "once" : n + " times"}, last on ${at}, and drawn again.`,
      seenBeforeNote: (at) => `Your link already showed you someone in an undone draw of this round, first on ${at}. If that was not you, tell the organiser.`,
      seenEarlierNote: (at) => `An earlier link already showed you whom you give to in this draw, first on ${at}. If that was not you, tell the organiser.`,
      reissuedNote: (n) => `Your link was replaced by a new one ${n === 1 ? "once" : n + " times"}.`,
      earlierLink: (n, issued, shown) => `Link ${n}, given on ${issued}: ${shown ? "first showed you someone on " + shown : "showed nobody"}.`,
      linksIssued: (n) => `${n} links given`,
      messages: "Messages",
      toReceiver: "With the person you give to (they do not know it is you)",
      fromGiver: "With your Secret Santa (you do not know who it is)",
      you: "You",
      yourWichtel: "Your Secret Santa",
      them: "Receiver",
      write: "Write…",
      send: "Send",
      badLink: "This link is not valid (any more).",
      error: "Error",
      line: "line",
      warning: "Note",
    },
  };

  /** A list of names: `a`, `a und b`, `a, b und c`. */
  function andList(lang, xs) {
    const and = lang === "de" ? " und " : " and ";
    if (xs.length <= 1) return xs.join("");
    return xs.slice(0, -1).join(", ") + and + xs[xs.length - 1];
  }

  function ruleList(lang, rules) {
    const word = lang === "de" ? "Regel" : "rule";
    const line = lang === "de" ? "Zeile" : "line";
    return andList(lang, rules.map((r) => r.line ? `${word} ${r.index} (${line} ${r.line})` : `${word} ${r.index}`));
  }

  /**
   * An explanation of why no draw is possible, from the server's structured issue
   * (`kind`, `people`, `rules`). German is rendered here; anything else, and any kind this
   * does not know, uses the server's English `message`.
   */
  function explain(lang, issue) {
    if (lang !== "de") return issue.message;
    const p = issue.people || [];
    const r = ruleList("de", issue.rules || []);
    switch (issue.kind) {
      case "too_few": return "Für eine Auslosung braucht es mindestens zwei Teilnehmende.";
      case "require_twice": return `${p[0]} soll laut ${r} sowohl ${p[1]} als auch ${p[2]} beschenken, aber jede/r macht genau ein Geschenk.`;
      case "require_shared": return `${p[2]} soll laut ${r} von ${p[0]} und von ${p[1]} beschenkt werden, aber jede/r bekommt genau ein Geschenk.`;
      case "require_self": return `${r} verlangt, dass ${p[0]} sich selbst beschenkt.`;
      case "require_forbidden": return `${p[0]} soll ${p[1]} beschenken, aber das ist zugleich verboten (${r}).`;
      case "no_receiver": return `${p[0]} kann niemanden beschenken: alle sind ausgeschlossen durch ${r}.`;
      case "no_giver": return `Niemand kann ${p[0]} beschenken: alle sind ausgeschlossen durch ${r}.`;
      case "crowded": {
        const rs = issue.receivers || [];
        return `${andList("de", p)} können nur ${andList("de", rs)} beschenken: ${p.length} Schenkende für ${rs.length} Beschenkte. Alle anderen schließen ${r} für sie aus.`;
      }
      case "short_circle": return `Gewünscht ist ein einziger Kreis durch alle (single_cycle), aber die erzwungenen Paare (${r}) schließen schon den kleineren Kreis ${p.concat(p.slice(0, 1)).join(" → ")}.`;
      case "mutual_required": return `Gegenseitiges Beschenken ist ausgeschlossen (no_mutual), aber ${r} erzwingen ${p[0]} → ${p[1]} und ${p[1]} → ${p[0]}.`;
      case "two_mutual": return "Bei zwei Teilnehmenden können sie sich nur gegenseitig beschenken, was no_mutual ausschließt.";
      case "no_assignment": return "Jede/r hätte jemanden zum Beschenken, aber nicht alle gleichzeitig unter allen Regeln. Es wurden alle Möglichkeiten durchprobiert.";
      case "out_of_time": return `Die Suche hat nach ihrer Zeitgrenze von ${issue.count} Sekunden aufgegeben, ohne eine Auslosung zu finden oder auszuschließen. Die Regeln sind sehr eng; eine zu lockern hilft.`;
      case "gave_up": return `Die Suche hat nach ${issue.count} Schritten aufgegeben, ohne eine Auslosung zu finden oder auszuschließen. Die Regeln sind sehr eng; eine zu lockern hilft.`;
      default: return issue.message;
    }
  }

  function note(lang, n) {
    if (lang !== "de") return n.message;
    const p = n.people || [];
    switch (n.kind) {
      case "only_receiver": return `${p[0]} kann nur ${p[1]} beschenken: wer die Regeln kennt, kennt dieses Paar.`;
      case "only_giver": return `Nur ${p[1]} kann ${p[0]} beschenken: wer die Regeln kennt, kennt dieses Paar.`;
      default: return n.message;
    }
  }

  /** The rules the editor offers to insert, by language. */
  const examples = [
    { de: "Nicht im selben Haushalt", en: "Not within a household", text: "forbid(G, R) :- household(G, H), household(R, H)." },
    { de: "Nicht an den Partner", en: "Not to one's partner", text: "forbid(G, R) :- partner(G, R)." },
    { de: "Nicht dieselbe Person wie in den letzten 2 Runden", en: "Not the same as in the last 2 rounds", text: "forbid(G, R) :- gave(G, R, Ago), Ago <= 2." },
    { de: "Kein gegenseitiges Beschenken", en: "No mutual pairs", text: "no_mutual." },
    { de: "Ein einziger großer Kreis", en: "One big circle", text: "single_cycle." },
    { de: "Lieber über Gruppen hinweg", en: "Prefer across groups", text: "prefer(G, R, 2) :- group(G, X), group(R, Y), X != Y." },
    { de: "Nur innerhalb der Gruppe", en: "Only within a group", text: "forbid(G, R) :- group(G, X), participant(R), not group(R, X)." },
    { de: "A beschenkt B nicht", en: "A does not give to B", text: "forbid(anna, ben)." },
    { de: "A beschenkt B", en: "A gives to B", text: "require(anna, ben)." },
  ];

  const I18N = { strings, explain, note, andList, examples };
  if (typeof module !== "undefined" && module.exports) module.exports = I18N;
  else root.I18N = I18N;
})(this);

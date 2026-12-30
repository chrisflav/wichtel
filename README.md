# wichtel

A **Wichteln** (Secret Santa) service, configurable through rules.

An organiser creates a round — name, date, budget, description, participants — and writes down
the rules: who must not give to whom (same household, partners, last year's receiver), who must,
what is preferred, whether the draw is one big circle. wichtel checks that a draw is possible
(and says *why* not, if it is not), draws at random among all draws the rules allow, and tells
every participant — through a private link, and by email or Zulip where configured — whom they
give to. Nobody else learns it: not the other participants, and by default not the organiser.

- **Rules** in a small datalog: `forbid(G, R) :- household(G, H), household(R, H).` —
  [docs/rules.md](docs/rules.md) describes the language, with examples.
- **Explanations**: "Alice can give to nobody: all receivers are excluded by rule 2 (line 2) and
  rule 4 (line 7)." Checked before the draw, on request.
- **Fair draws**: exactly uniform among the valid draws where rejection sampling succeeds, and
  a Markov chain started from a search result where the rules are tight (converging to uniform
  for `forbid`/`require` rules; see [docs/rules.md](docs/rules.md#how-a-draw-is-made)); soft
  rules weight a draw by `2^weight`.
- **Secret by default**: the organiser cannot read the draw unless the round says so (`reveal.`
  or a setting, fixed when drawing).
- **Wish lists**, visible to the one who gives to you.
- **Anonymous messages** between giver and receiver ("Magst du Krimis?"), without revealing the
  giver.
- **History**: "next round" keeps the series, so `gave(G, R, Ago)` can rule out last year's pairs
  — of rounds whose draw the organiser could read; a secret draw is not handed to the rules.
- **German and English**, for the page and the messages; no third-party resources, no trackers.

It is a Lean 4 server with a JSON API and a small web page, like
[krisis](https://github.com/chrisflav/krisis), storing through [db](https://github.com/chrisflav/db)
on SQLite.

## Running it

With [elan](https://github.com/leanprover/elan) installed:

```sh
lake build
.lake/build/bin/wichtel                      # serves http://127.0.0.1:8080 with ./wichtel.db
```

Open <http://localhost:8080>, create a round, and keep the organiser link it shows: it is the only
way back in. Without email or Zulip configured, the participant links are shown to the organiser
once (when inviting or drawing), to pass on, and printed to the server's output.

Other commands:

```sh
wichtel serve --config config.json   # the server (the default command)
wichtel check rules.dl               # check a rule file, with line and column for every problem
wichtel new-token                    # a creation token, and the hash for creationTokenHash
```

### Configuration

A JSON file (`--config`, default `config.json`; without one, the defaults apply). All fields are
optional; [config.example.json](config.example.json) has all of them.

| Field | Default | |
|---|---|---|
| `host`, `port` | `127.0.0.1`, `8080` | where to listen (IPv4) |
| `dbPath` | `wichtel.db` | the SQLite database |
| `staticDir` | `static` | the page's files |
| `publicOrigin` | `http://localhost:8080` | the start of the links handed out |
| `creationTokenHash` | none | if set, creating a round needs the token (`wichtel new-token`); otherwise anyone who reaches the server can. Required when `email` or `zulip` is set |
| `openCreation` | `false` | allow `email` or `zulip` without `creationTokenHash`, so that anyone who reaches the server can have it send letters |
| `printLinks` | `true`, or `false` with `email` or `zulip` | print letters nobody could be sent to the server's output |
| `searchSeconds` | `10` | how long the search of a check or a draw may run |
| `email` | none | `url` (`smtps://host:465` or `smtp://host:587`, then STARTTLS is required), `from`, `fromName`, `user`, `passwordFile` |
| `zulip` | none | `site`, `botEmail`, `apiKeyFile`: direct messages from a bot |

Secrets are never in the configuration itself: the SMTP password and the Zulip API key are read
from the files it names. Email and Zulip go through the `curl` binary, which has to be installed;
the secrets reach it on its standard input, not in its arguments.

## How a round goes

1. **Create** a round on the start page. The organiser link (`/o#o_…`) is shown once.
2. **Add participants**: name, and optionally a household, groups or teams, a partner, tags, an
   email address or Zulip account. Each gets a *key* (`joerg_mueller`) by which the rules name them.
3. **Write the rules.** A new round starts with: not within a household, not to one's partner, not
   the same as in the last two rounds. The editor checks as you type and offers common rules.
4. **Check** whether a draw is possible. If not, the reasons, with the rules behind them. It also
   points out pairs the rules make predictable.
5. **Invite** (optional): every participant gets their link, to write a wish list before the draw.
6. **Draw.** Whoever has no link yet gets one; whoever can be reached is told. Links for the
   others are shown to the organiser, once.
7. Each participant opens their link, presses "show whom I give to", reads that person's wish
   list, and may write to them — and to their own Wichtel — anonymously.
8. Next year: **create the next round**. It has the same participants and rules. If this year's
   draw was one the organiser could read, its rules see it as `gave(G, R, 1)`; a secret draw stays
   secret, and its pairs are not given to the rules (see
   [docs/rules.md](docs/rules.md#secret-draws-and-later-rounds)).

## The rule language

```prolog
% Nobody gives within their household, or to their partner.
forbid(G, R) :- household(G, H), household(R, H).
forbid(G, R) :- partner(G, R).
% Not the same receiver as in the last two rounds.
forbid(G, R) :- gave(G, R, Ago), Ago <= 2.
% Anna does not give to Ben; Oma gives to Emil.
forbid(anna, ben).
require(oma, emil).
% Rather across teams; kids rather not to kids.
prefer(G, R, 2) :- group(G, X), group(R, Y), X != Y.
avoid(G, R) :- tag(G, kid), tag(R, kid).
% No pairs giving to each other, and one big circle.
no_mutual.
single_cycle.
```

The facts the rules can use are `participant(P)`, `name(P, N)`, `household(P, H)`, `group(P, G)`,
`partner(P, Q)`, `tag(P, T)` and `gave(G, R, Ago)`; what they decide is `forbid`, `require`,
`prefer`/`avoid` (soft, with an optional weight), `single_cycle`, `no_mutual` and `reveal`. Rules
may define predicates of their own and use `not`. [docs/rules.md](docs/rules.md) has the full
description: why datalog, the grammar, validation, the explanations, and how a draw is computed.

## Secrecy

- Tokens (the organiser's, each participant's) are random, shown once, and stored only as SHA-256.
  They travel in the URL fragment (`#…`), which browsers do not send to servers or in referrers.
- The draw is stored in the database. No organiser endpoint returns it unless the round was drawn
  with `revealed` set — by the `reveal` rule or the "organiser may see the draw" setting, as they
  stood at the moment of the draw. A participant's link reads only their own receiver.
- A participant's page says when it first showed them their receiver, and the organiser sees only
  *whether* someone has looked. An organiser who hands out the links themselves could open one;
  the participant would see that it had been opened before. With email or Zulip, the organiser
  never sees the links. A new link for someone makes the old one stop working, and does not show
  the receiver until it is revealed again, which it records: having a link replaced after the
  participant looked does not show the receiver without a trace. The participant's page says how
  often their link was replaced, when each earlier link was given and first showed them someone,
  and when an earlier link first showed them their receiver in this draw.
- Undoing a draw keeps the trace too. Participants are told (by email or Zulip, where they can
  be reached), their page says how often and when the draw was undone, and whether their link had
  shown them someone in an undone draw; the organiser sees *whether* someone had looked then.
- A secret draw stays secret in the later rounds of its series: `gave` lists only the pairs of
  rounds drawn with `revealed`, because the next round's organiser could otherwise find the pairs
  out through the check or the draw.
- Whoever runs the server can read the database, as with any service.
- The page loads only its own files, runs no inline script, and cannot be framed.

## API

JSON over HTTP under `/api`. The organiser and participants authenticate with
`Authorization: Bearer <token>`.

| | Endpoint | |
|---|---|---|
| anyone | `POST /api/rounds` | create a round: `name`, `date`, `budget`, `description`, `locale` (`de`/`en`), `organiserMaySee`, `rules`, `creationToken` |
| | `POST /api/rules/check` | check a rule text: errors and warnings with line and column |
| | `GET /api/rules/reference` | the facts and meanings the rules know |
| | `GET /api/health` | |
| organiser | `GET`, `PATCH /api/round` | the round with its participants (never their receivers or wish lists) |
| | `PUT /api/round/rules` | set the rules (refused with errors) |
| | `POST /api/round/participants`, `PUT`/`DELETE …/{id}` | participants |
| | `POST /api/round/participants/{id}/link` | a new link for one participant; the old one stops working |
| | `POST /api/round/invite` | links for everyone who has none |
| | `GET /api/round/check` | is a draw possible, and if not, why |
| | `POST /api/round/draw`, `DELETE /api/round/draw` | draw; undo the draw |
| | `GET /api/round/draw` | the draw — `403` unless the round was drawn with `revealed` |
| | `POST /api/round/next`, `GET /api/round/history` | the next round of the series; the earlier ones |
| participant | `GET /api/me` | the round, one's own wish list, and the receiver once revealed |
| | `POST /api/me/reveal` | show whom one gives to |
| | `PUT /api/me/wishlist` | |
| | `GET`, `POST /api/me/messages` | anonymous messages, `to`: `receiver` or `giver` |

## Deployment

The image is built from [docker/Dockerfile](docker/Dockerfile), and published to
`ghcr.io/chrisflav/wichtel` from `main` (tagged `latest` and with the commit's sha):

```sh
docker build -f docker/Dockerfile -t wichtel .
docker run -d --name wichtel -p 127.0.0.1:8080:8080 \
  -v wichtel-data:/wichtel/data \
  -v "$PWD/config:/wichtel/config:ro" \
  -v "$PWD/secrets:/run/secrets:ro" \
  wichtel
```

- Without `/wichtel/config/config.json`, it listens on `0.0.0.0:8080` with the database in the
  `/wichtel/data` volume. A mounted configuration should keep `"host": "0.0.0.0"`,
  `"dbPath": "/wichtel/data/wichtel.db"` and `"staticDir": "/usr/share/wichtel/static"`, and set
  `publicOrigin` to the public URL.
- It runs as uid 991; the data volume has to be writable by it.
- Put it behind a reverse proxy that terminates TLS. Links are bearer secrets, so plain HTTP is for
  trying it out only.
- Set `creationTokenHash` on a server reachable from the internet, or anyone can create rounds;
  with email or Zulip configured the server refuses to start without it (unless `openCreation`),
  since anyone could otherwise send letters through it to any address.
- **The log can hold links.** With `printLinks`, every letter that could not be sent — with its
  participant link — is printed to the server's output, so whoever reads the log (`docker logs`,
  the journal) can open those links. That is meant for trying wichtel out; with email or Zulip it
  is off by default, and the organiser is shown the links that could not be sent instead.
- Back up the database file (with its `-wal` file, or after stopping the container).

## Development

```sh
lake build && lake test          # rules, solver, storage, API
scripts/e2e.sh                   # the server over HTTP
node --test tests/*.test.js      # the page's logic that runs without a page
```

The tests include known answers, impossible cases with their messages, property tests (400 random
rounds: every draw satisfies every rule, and a draw is found exactly when brute force finds one),
and uniformity checks (χ² against all draws of small rounds, for rejection sampling and for the
search-and-mix path, and the `2^weight` law for soft rules).

The layout: `Wichtel/Rules/` is the language (`Syntax`, `Parser`, `Check`, `Eval`, `Compile`),
`Wichtel/Solver.lean` the solver, `Wichtel/Db.lean` the storage, `Wichtel/Notify.lean` the
notifiers, `Wichtel/Api.lean` the API and `Wichtel/Server.lean` the HTTP wiring; `static/` is the
page.

## Not done yet

- **PostgreSQL**: the storage is written against `db`'s backend-independent layer, but only SQLite
  is wired up and tested.
- **Sign-in** for organisers: the organiser link is the only credential, as for participants.
  There is no account that collects one's rounds.
- **Rate limiting** of the API; put a reverse proxy in front.
- **Reminders** ("write your wish list", "the exchange is tomorrow") and notifications about
  wish-list changes. A new anonymous message is announced by email or Zulip, without its text.
- **Editing a drawn round**: participants and rules are locked after the draw; undoing the draw
  unlocks them and discards the draw and its messages (not the record of who had looked).
- **Deleting a round**: rounds stay until the database is cleaned by hand.
- **Repeats in a secret series**: ruling out last year's receiver without anyone learning it would
  need each giver to say so privately, in a way that does not let the organiser probe it; for now
  `gave` is empty for secret draws.
- **Exclusions by date**, e.g. `gave` by year rather than by rounds back.
- **Uniformity under very tight rules** is that of a long random walk from a search result rather
  than exact, and with `single_cycle` or `no_mutual` the walk may not reach every valid draw; see
  [docs/rules.md](docs/rules.md#how-a-draw-is-made).

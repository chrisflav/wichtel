# The rule language

A round's rules say who may, must, or would rather give to whom. They are a small
**datalog**: facts about the participants, and rules that derive from them which pairs
giver → receiver are forbidden, required or preferred.

```prolog
% Nobody gives within their household, or to their partner.
forbid(G, R) :- household(G, H), household(R, H).
forbid(G, R) :- partner(G, R).
% Not the same receiver as in the last two rounds.
forbid(G, R) :- gave(G, R, Ago), Ago <= 2.
% Rather across teams.
prefer(G, R, 2) :- group(G, X), group(R, Y), X != Y.
% One big circle.
single_cycle.
```

## Why datalog

The alternative was a TOML or YAML structure with an expression language (`exclude = "giver.household
== receiver.household"`). Datalog won because of what the rules are about:

- **Rules relate two people.** "Same household" is two facts that share a value:
  `household(G, H), household(R, H)`. In an expression language this needs a special form for each
  kind of attribute (single value, list of groups, partner both ways, history); in datalog it is the
  one join, and a new attribute needs no new syntax.
- **Rules can define their own words.** `kid(P) :- group(P, kids).` and then `forbid(G, R) :- kid(G),
  kid(R).` A structure with expressions has no place for definitions.
- **It always terminates and is cheap.** There are no function symbols, so evaluation is a finite
  fixpoint over the participants; negation is *stratified* (a predicate never depends on its own
  negation), so every rule set has one meaning.
- **It explains itself.** Every derived `forbid` fact knows the rules that derived it, which is what
  makes messages like "Alice can give to nobody: all receivers are excluded by rule 2 (line 2) and
  rule 4 (line 7)" possible.
- **It is the house style.** kleis states its access policies in datalog (biscuit); the same reading
  habits apply here.

The cost is a syntax that is new to most organisers. The page therefore starts every round with
sensible default rules, offers the common rules as buttons that insert them, checks the text as it
is typed, and lists what the rules can refer to.

## Values and variables

| Written as | Is |
|---|---|
| `anna`, `north`, `kids` | an **atom**: a string written without quotes; a lowercase letter, then letters, digits and `_` |
| `"Anna-Lena"`, `"Süd"` | a **string** in double quotes; `\"`, `\\` and `\n` are escapes |
| `3`, `-1` | an **integer** |
| `G`, `Receiver`, `_x` | a **variable**: starts with an uppercase letter or `_` |
| `_` | an **anonymous** variable: each `_` is a fresh one, "anything" |

Only the bare `_` is anonymous. `_x` or `_Other` is an ordinary variable that happens to start
with `_`: two `_H` in one rule are the same value, and a `_H` in a head or a `not` has to be bound
like any other variable. The one difference is that a variable starting with `_` is not warned
about when it occurs only once.

An atom is the same value as the string with the same letters: `anna` and `"anna"` are equal.
Participants are named by their **key** (`anna`, `joerg_mueller`), which the page derives from the
name and shows in the participant list.

`%` and `#` start a comment that runs to the end of the line.

## Clauses

Every statement is a **clause** and ends with a `.`:

- a **fact**: `forbid(anna, ben).` — always true; facts contain no variables;
- a **rule**: `head :- condition, condition, … .` — the head holds for every way of making all
  conditions true at once.

Clauses are numbered from 1 in the order they are written; messages name them as `rule 2 (line 5)`.

A condition is one of:

| Condition | Holds when |
|---|---|
| `household(G, H)` | there is such a fact (binding the variables that are not yet bound) |
| `not tag(R, vegan)` or `!tag(R, vegan)` | there is no such fact |
| `not group(P, _)` | there is no fact for *any* value in place of `_` |
| `X = Y`, `X != Y` | the values are equal / differ; `X = t` also binds `X` |
| `A < B`, `A <= B`, `A > B`, `A >= B` | comparison: integers by value, strings alphabetically |

A rule must be **safe**: every variable in its head, in a `not`, or in a comparison has to be bound
by a positive condition (or by `X = …` with a bound right-hand side). `forbid(G, R) :- tag(G, vegan).`
is refused, because nothing says what `R` is; `forbid(G, R) :- tag(G, vegan), participant(R).` is
what was meant.

## What the rules know

These facts are filled in from the round:

| Fact | Meaning |
|---|---|
| `participant(P)` | `P` takes part |
| `name(P, Name)` | `P`'s display name |
| `household(P, H)` | `P` lives in household `H` (none if not given) |
| `group(P, G)` | `P` belongs to group or team `G` — one fact per group |
| `partner(P, Q)` | `P` and `Q` are partners; given for one, it holds both ways |
| `tag(P, T)` | `P` carries the tag `T` (`vegan`, `kid`, `remote`, …) — one fact per tag |
| `gave(G, R, Ago)` | in the round `Ago` rounds back, among those this round was made from, `G` gave to `R` (`1` is the last round) |

`gave` comes from the rounds this round was **made from**: a round made with "create the next
round" sees the round it was made from, that round's own predecessor, and so on — the drawn ones
among them, as they are drawn now. Rounds made later in the same series are not among them, even
if they were drawn first: undoing the draw of an earlier round does not let it look at the rounds
that came after it. Only pairs of people who take part again
are listed, and **only from rounds whose draw the organiser could read** (drawn with `revealed`, see
[Secrecy](#secrecy)). A round drawn in secret still counts for `Ago` — `Ago <= 2` means the last two
rounds either way — but its pairs are not listed. A history from before the service, or pairs the
participants agree to have known, can be written down as facts: `gave(anna, ben, 1).`

Rules may add facts to any of these, and may define predicates of their own.

## What the rules decide

| Head | Meaning |
|---|---|
| `forbid(G, R)` | `G` must not give to `R` |
| `require(G, R)` | `G` must give to `R` |
| `prefer(G, R)` | a draw with `G` → `R` is preferred, weight 1 |
| `prefer(G, R, W)` | the same with weight `W` (an integer) |
| `avoid(G, R)` / `avoid(G, R, W)` | the opposite of `prefer`: weight −1 / −`W` |
| `single_cycle` | the draw is one big circle through everyone, rather than any permutation |
| `no_mutual` | no two people give to each other |
| `reveal` | the organiser may read the draw (see [Secrecy](#secrecy)) |

Nobody ever gives to themselves; that needs no rule.

**Hard and soft.** `forbid`, `require`, `single_cycle` and `no_mutual` are hard: a draw that breaks
one is never made. `prefer` and `avoid` are soft: they only change how likely a draw is. The
*weight* of a draw is the sum of the weights of its pairs, each rule that prefers a pair counting
once; a draw of weight `w` is `2^w` times as likely as a draw of weight 0. So `prefer(G, R, 1)` makes
each such pair twice as likely to be in the draw, all else equal, and a weight of 10 is close to a
requirement without ever making the draw impossible.

## Examples

**Nobody draws themselves.** Built in.

**Not within the same household, group, or couple.**

```prolog
forbid(G, R) :- household(G, H), household(R, H).
forbid(G, R) :- group(G, X), group(R, X).
forbid(G, R) :- partner(G, R).
```

**Not the same receiver as in the last N rounds** (here N = 3).

```prolog
forbid(G, R) :- gave(G, R, Ago), Ago <= 3.
```

**No mutual pairs** (A → B and B → A).

```prolog
no_mutual.
```

**One big circle** instead of any permutation.

```prolog
single_cycle.
```

Without it, a draw may fall into several small circles (Anna → Ben → Anna, Clara → Dirk → Emil →
Clara). With it, everyone is on the one circle, which makes a nice "pass the present on" ritual.

**Must-pairs and forbidden pairs, per participant.**

```prolog
require(oma, emil).        % Oma gives to Emil, whatever else happens.
forbid(anna, ben).         % Anna does not give to Ben.
forbid(G, chef) :- tag(G, new).   % The new ones do not give to the boss.
```

**Only within a group** (each gives to someone of a group of their own):

```prolog
forbid(G, R) :- group(G, X), participant(R), not group(R, X).
```

**Only across groups:**

```prolog
forbid(G, R) :- group(G, X), group(R, X).
```

**Rather across teams** (soft):

```prolog
prefer(G, R, 2) :- group(G, X), group(R, Y), X != Y.
```

**Kids give to adults, adults to anyone:**

```prolog
kid(P) :- tag(P, kid).
forbid(G, R) :- kid(G), kid(R).
```

**People without a household entry are treated as a household of their own** — nothing to write:
`household(G, H), household(R, H)` only matches people who have one.

**Let the organiser see the draw** (for a round where that is wanted, e.g. to buy presents for the
little ones):

```prolog
reveal.
```

## Validation

Rules are checked when they are saved and as they are typed. Every message names the line and
column. Errors stop the rules from being saved; warnings do not.

```
error at line 1, column 17: unknown predicate `housold/2`: no rule defines it; did you mean `household`?
error at line 2, column 1: `R` in the head `forbid(G, R)` is not bound by a positive condition of the body, so it would stand for anything; add a condition such as `participant(R)`
error at line 3, column 10: expected `,` or `)` after an argument, found the variable `R`
error at line 4, column 1: `household(P)` has 1 argument(s), but `household` is written `household(P, H)`
error at line 1, column 1: `bne` in `forbid(anna, bne)` is not a participant of this round; did you mean `ben`?
warning at line 5, column 1: the variable `H` occurs only once in rule 5 (line 5); if it means "anything", write `_`, and if it should be the same as another, check the spelling
warning at line 6, column 1: `kid/1` is defined but no rule uses it, so it has no effect
```

The last kind — a name that is not a participant — can only be found against the round, so it shows
up when the round is checked or drawn, not while editing.

From the command line: `wichtel check rules.dl`.

## Before the draw: is it possible?

"Check" on the organiser page (`GET /api/round/check`) runs the rules against the round and says
whether a draw exists, and if not, why. The reasons it names:

| Reason | Example message |
|---|---|
| someone can give to nobody | Alice can give to nobody: all receivers are excluded by rule 2 (line 2) and rule 4 (line 7). |
| nobody can give to someone | Nobody can give to Bob: all givers are excluded by rule 1 (line 1). |
| a group with too few receivers (Hall's condition) | Kim, Lea and Max can only give to Ute and Jan: three givers for two receivers. Everyone else is excluded for them by rule 1 (line 1). |
| a required pair that is forbidden | rule 1 (line 1) requires Anna to give to Ben, but rule 2 (line 2) forbids it. |
| contradicting requirements | Anna is required to give to Ben (rule 1 (line 1)) and to Clara (rule 2 (line 2)), but everyone gives exactly one present. |
| required pairs closing a small circle under `single_cycle` | The draw is to be one circle through everyone (single_cycle), but the required pairs (rule 2 (line 2) and rule 3 (line 3)) close the smaller circle Anna → Ben → Anna. |
| required pairs giving to each other under `no_mutual` | Pairs that give to each other are excluded (no_mutual), but rule 2 (line 2) and rule 3 (line 3) require Anna → Ben and Ben → Anna. |
| everything else | No draw satisfies all rules: everyone has someone they may give to, but not in one circle (single_cycle). Every possibility was tried. |

It also warns about pairs that the rules make **predictable** — "Anna can only give to Ben: whoever
knows the rules knows this pair" — and shows how many receivers each person has left.

## How a draw is made

1. The rules are evaluated, giving the forbidden, required and weighted pairs.
2. The checks above run first; if one fails, the draw is refused with its explanation.
3. **Rejection sampling:** a uniformly random permutation (or circle, with `single_cycle`) that keeps
   the required pairs is drawn and kept if it satisfies every rule; up to 3000 tries. A draw found
   this way is exactly uniform among all valid draws.
4. If that does not succeed — the rules leave few valid draws — a **backtracking search** with
   propagation finds one: always continue with the giver who has the fewest receivers left, try
   receivers in random order, check that every receiver still has a possible giver, never close a
   circle early. It restarts with a doubling step limit, so one unlucky early choice cannot use up
   the budget, and running to the end without the limit proves that no draw exists.
5. A draw from the search is not uniform, so it is **mixed**: a Markov chain over valid draws
   (swap the receivers of two givers, rotate them among three, or rotate them along a random
   sequence of givers of any length; for a circle, exchange two people's places, or two chains of
   required pairs) accepts each step that stays valid, with the Metropolis probability
   `min(1, 2^Δweight)`. Every move is as likely as the one that undoes it, so the target —
   uniform without soft rules, `∝ 2^weight` with them — is the chain's stationary distribution.
   With soft rules, every draw is mixed this way.

What that does and does not promise:

- **Rejection sampling is exact.** When it succeeds (the rules leave many draws), the draw is
  uniform among the valid ones.
- **The chain reaches every valid draw** when the rules are `forbid`, `require` and soft rules
  only: two valid draws differ along cycles of givers, and moving the receivers one step along
  one such cycle gives a valid draw again, since every pair in it is a pair of one of the two
  draws. The long rotation is that move. The chain therefore converges to the target; after the
  finite number of steps it is run for (`30 n²`, at least 5 000, at most 200 000), it is close to
  it, not exactly on it.
- **With `single_cycle` or `no_mutual`** whether a draw is valid depends on more than its single
  pairs, and there are rule sets whose valid draws these moves do not all connect. Under tight
  rules of that kind the draw is a random one among those the chain reaches from the search's
  result, and no claim of uniformity is made. The tests check small cases of both kinds against
  the exact distribution (χ² over all draws), including a ring of four whose two draws only the
  long rotation connects.

## Secrecy

The draw is stored, and nothing in the organiser's API reads it — unless the round was drawn with
`revealed` set. That is decided at the moment of the draw, from the organiser's setting "the
organiser may see the draw" and the `reveal` rule; changing either afterwards does not change it.
Each participant reads only their own receiver, through their private link.

### Secret draws and later rounds

The organiser of the next round writes its rules, runs the check, draws, can undo and draw again,
and chooses who takes part and where their links go. Anything the rules can see, the organiser can
therefore find out: from the check's notes ("Anna can only give to Ben"), from whether a draw
exists (a yes/no question per try: forbid everything but one pair and ask), from `require` plus
`reveal`, or from the receiver drawn for a participant whose link they hold. No restriction on how
`gave` may be used closes all of these: even `forbid(G, R) :- gave(G, R, 1).` alone, together with
facts the organiser adds, decides whether a draw exists.

So the pairs of a secret draw are not given to the rules at all. What follows, precisely:

- **The organiser learns nothing about a secret draw** from the next rounds of its series: the
  check, the draw and everything derived from them are the same as for a round without that
  history (the tests compare them answer for answer). What they see is that an earlier round was
  drawn in secret, and how many rounds there were.
- **The organiser can learn** what the rules are given: the pairs of rounds drawn with `revealed`
  — which they could read anyway, as the holder of that round's organiser link who created the
  next one — and facts they write themselves.
- **"Not the same as last year" therefore needs a revealed draw**, or the earlier pairs written
  down as facts by someone who knows them. For a secret series, `forbid(G, R) :- gave(G, R, Ago),
  Ago <= 2.` has no effect; the check says so.
- Participants are not affected by this: each learns only their own receiver, in every round.

## Limits

- A rule text is at most 20 000 bytes.
- Evaluation stops after 20 million join steps or a million derived facts, with a message: a rule
  that joins `participant` with itself many times over is the usual cause.
- The search gives up after 400 000 steps (the check: 2 000 000), or after 10 seconds
  (`searchSeconds` in the configuration), whichever comes first, and says so.
- The time limit covers the backtracking search only, the one part whose length depends on how
  hard the rules make it to find a draw. The other parts are bounded by counts and not timed:
  evaluating the rules (the limits above), the checks of the required pairs and of who is left
  with whom, random tries before the search (3 000 for a draw, 200 for the check) and the mixing
  that follows it (between 5 000 and 200 000 steps, growing with the number of participants).

## Grammar

```ebnf
program    = { clause } ;
clause     = atom , [ ":-" , condition , { "," , condition } ] , "." ;
condition  = atom
           | ( "not" | "!" ) , atom
           | term , op , term ;
atom       = name , [ "(" , term , { "," , term } , ")" ] ;
term       = variable | name | string | integer ;
op         = "=" | "==" | "!=" | "<" | "<=" | ">" | ">=" ;
name       = lowercase letter , { letter | digit | "_" } ;
variable   = ( uppercase letter | "_" ) , { letter | digit | "_" } ;
string     = '"' , { character | '\"' | '\\' | '\n' } , '"' ;
integer    = [ "-" ] , digit , { digit } ;
```

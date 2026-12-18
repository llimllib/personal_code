# Countries of the World — design

A third spaced-repetition app alongside `times-tables.html` and `division.html`.

## Goal

Learn to recognise ~100 notable countries on a map, biggest/most famous first.

## Question format

A map zoomed to the country's region highlights one country; the child picks
its name from 4 buttons (or keys 1–4).

- **+ / −** buttons zoom in on the country or out toward the whole world. The
  zoom resets to the region for every question.
- A small world inset in the corner outlines the area currently shown.
- Very small countries get a ring drawn around them so they're findable.

## Data

- Shapes: `countries-50m.json` from Mike Bostock's `world-atlas` (Natural
  Earth, public domain), embedded verbatim at the end of `countries.html`.
  An inline ~30-line TopoJSON decoder and Miller projection render it to SVG;
  no runtime dependencies, works offline.
- Quiz list: a hand-written table of `{ id, name, tier, region }`, keyed by
  ISO numeric code. ~100 countries in 6 tiers of ~16; edit freely.
- 10 regions with fixed lon/lat boxes: North America, Central America &
  Caribbean, South America, Europe, Middle East, Africa, Russia & Central
  Asia, South Asia, East Asia, Southeast Asia, Oceania.

## Scheduling

Same Leitner scheme as times tables: boxes 0–6, intervals 20s, 2m, 10m, 1d,
3d, 7d, 21d. Correct and fast (≤ 6s) moves up; correct but slow stays; wrong
drops to box 0. New countries are introduced in tier order only when fewer than
4 are in boxes 0–1. Last 2 asked are never repeated immediately.

A brand-new country is a lesson, not a question: the card turns yellow with
"✨ New country to learn! This is Mexico 🇲🇽 — tap its name", the right button
pulses and the others are disabled. Tapping it shows "Got it! You'll see it
again soon" and puts the country in box 0 so it returns in 20s for a real
test. Normal questions say "Which country is this?".

## Answer options

The correct name plus 3 distractors drawn from countries already introduced,
weighted 3× toward the same region. When fewer than 3 are available, pad with
the next countries in intro order (so the very first question offers e.g.
USA / Canada / Mexico / Brazil).

## Feedback

- Right: card turns green, short praise, next question.
- Wrong: correct country stays highlighted green, the guessed country lights up
  red ("That's Peru"), the view widens if needed to show both; ~2.5s pause.

## Progress

A world map colored by mastery (same five colors as the times-table grid) plus
"Tier N of 6 · X / 100 learned" (learned = box ≥ 3). Stored in localStorage
under `countries.v1`. Today / streak / reset header identical to the others.

## Advanced mode

`countries.html#advanced`, linked from a small "secret advanced mode (shhh…)"
at the bottom of the page; not on the index. Progress is stored separately
under `countries-advanced.v1`.

- **All 197 countries**: UN members plus Vatican City, Palestine, Taiwan and
  Kosovo, in 12 tiers (the kid tiers, then 6 more ending with microstates).
  Tuvalu isn't in the 50m atlas, so it's drawn as a dot. Samoa, Tonga and
  Kiribati are shifted east of 180° so they sit next to Fiji.
- **Nearest-neighbour distractors**: 3 picked at random from the 6 countries
  whose bounding boxes are closest (Burundi → Rwanda / DR Congo / Tanzania).
- **Test first**: a new country is asked, not taught. Quick and right puts it
  in box 3 (review in a day); slow, box 2; wrong, box 0 and the feedback
  teaches it.
- **Tier skipping**: 5 known-in-a-row in a tier marks the rest of the tier
  known, with reviews spread over the next 1–4 days to catch mistakes.

Small countries that become visible one zoom step in (Luxembourg, Bahrain)
start zoomed in; smaller ones start at the region view with a ring.

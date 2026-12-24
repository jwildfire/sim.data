// Reads a protocol (study.builder/protocol/1) into the settings of a study:
//
//   const { params, reference, notes } = readProtocol(protocol, engine);
//
// protocol is the parsed JSON document, engine the parsed engine.json (for
// its lab catalog). runStudy(db, engine, { protocol }) does it by itself.
//
// This is ds_protocol() of R/protocol.R in JavaScript: the same settings, the
// same notes and the same error messages. Change both, and run
// tools/check-protocol.mjs. The names in a protocol are other people's text:
// they come back as plain values, to be bound as values and shown as text.
//
// No dependencies.

const FORMAT = "study.builder/protocol/1";
const TABLE_KEYS = [
  "lab_panel", "lab_name", "lb_unit", "lb_lo", "lb_hi", "lb_side", "lb_dec", "lb_min", "lb_max",
  "lb_from", "lb_ratio_lo", "lb_ratio_hi", "lb_graded",
];

// What readProtocol() returned, so that runStudy() need not guess from an
// object's keys, which are other people's text, whether it was read here.
const readHere = new WeakSet();
export const isReadProtocol = (x) => typeof x === "object" && x !== null && readHere.has(x);

// Names and values: a plain object. A Map, a Set or an array of bytes, which
// some YAML readers make, has no names of its own, and would pass for empty.
export const isRecord = (x) => Object.prototype.toString.call(x) === "[object Object]";
export const own = (x, key) => (isRecord(x) && Object.hasOwn(x, key) ? x[key] : undefined);
const isWhole = (x) => typeof x === "number" && Number.isInteger(x) && Math.abs(x) <= 2147483647;
// R: one_line(). Someone's text on one line, for a message or a note.
export const oneLine = (x) => x.replace(/[\0-\x1f\x7f-\x9f\u200e\u200f\u2028-\u202e\u2066-\u2069]+/g, " ");
// R: brief(). Someone's text for use in a message.
export function brief(x, most = 200) {
  x = oneLine(x);
  if (x.length <= most) return x;
  const chars = [...x];
  return chars.length > most ? chars.slice(0, most).join("") + "..." : x;
}
// Whether a text can go into the database as it is (R: storable()): no NUL,
// no half of a surrogate pair, and no U+FFFF, which is no character.
export const storable = (x) => !x.includes("\0") && !x.includes("\uffff") && x.isWellFormed();
const MAX_TEXT = 10000;
const isSpace = (c) => c === 32 || c === 9 || c === 13 || c === 10;
// R: clean_text(). Trims by stepping in from each end: a pattern for the end
// takes time that grows with the square of a long run of spaces.
function clean(x) {
  if (typeof x !== "string") return "";
  if (x.length > MAX_TEXT && (x.length > 2 * MAX_TEXT || [...x].length > MAX_TEXT)) {
    throw new Error("The protocol holds a text of more than 10,000 characters.");
  }
  let from = 0;
  let to = x.length;
  while (from < to && isSpace(x.charCodeAt(from))) from += 1;
  while (to > from && isSpace(x.charCodeAt(to - 1))) to -= 1;
  return x.slice(from, to);
}
const text = (x, key) => clean(own(x, key));
const lower = (x) => x.replace(/[A-Z]/g, (c) => c.toLowerCase());
const upper = (x) => x.replace(/[a-z]/g, (c) => c.toUpperCase());
// R: sort_c(). By code point, where < compares by UTF-16 unit.
export function byCodePoint(a, b) {
  const most = Math.min(a.length, b.length);
  for (let i = 0; i < most; i++) {
    if (a.charCodeAt(i) !== b.charCodeAt(i)) return a.codePointAt(i) - b.codePointAt(i);
  }
  return a.length - b.length;
}
function twice(list) {
  const seen = new Set();
  return list.find((x) => seen.size === seen.add(x).size);
}
const byNumber = (a, b) => a - b;

// How many characters a text has, as R counts them: a pair of UTF-16 units as one.
const lengthOf = (x) => (/[\ud800-\udfff]/.test(x) ? [...x].length : x.length);

// R: check_document(). Whether a parsed document can be worked with: not
// nested too deeply, not more than a million values or ten million characters,
// and no text that is longer than `texts` or cannot be stored. An object the
// caller has parsed may hold one list or text in many places (a few lines of
// YAML with aliases make one that stands for more than memory holds), so it
// counts at each; each different text is looked at once. Goes level by level,
// so its own work has the same limits.
const MAX_DEPTH = 100;
export function checkDocument(document, what, texts = Infinity) {
  let level = [document];
  let count = 0;
  let characters = 0;
  for (let depth = 0; depth <= MAX_DEPTH + 1; depth++) {
    const lists = level.filter((x) => typeof x === "object" && x !== null);
    // Counted before anything is made of them: one list may stand here many times.
    for (const x of lists) count += Array.isArray(x) ? x.length : Object.keys(x).length;
    if (count > 1e6) throw new Error("The " + what + " holds more than 1,000,000 values.");
    const words = level.filter((x) => typeof x === "string");
    for (const x of lists) if (!Array.isArray(x)) for (const key of Object.keys(x)) words.push(key);
    const size = new Map();
    for (const x of words) if (!size.has(x)) size.set(x, lengthOf(x));
    for (const n of size.values()) {
      if (n > texts) throw new Error("The " + what + " holds a text of more than " + texts.toLocaleString("en-US") + " characters.");
    }
    for (const x of words) characters += size.get(x);
    if (characters > 1e7) {
      throw new Error("The " + what + " holds more than 10,000,000 characters, counting each text wherever it stands.");
    }
    for (const x of size.keys()) if (!storable(x)) throw new Error("The " + what + " holds a character that cannot be stored.");
    if (lists.some((x) => !Array.isArray(x) && !isRecord(x) && !(x instanceof Date))) {
      throw new Error("The " + what + " holds something that is not text, a number, true or false, a list, or names and values, such as a Map or a Set.");
    }
    if (!lists.length) return;
    level = [];
    for (const x of lists) for (const value of Object.values(x)) level.push(value);
  }
  throw new Error("The " + what + " is nested too deeply to read: at most " + MAX_DEPTH + " levels.");
}

// A list of a protocol, or nothing.
function itemsOf(x, what) {
  if (x === null || x === undefined) return [];
  if (!Array.isArray(x)) throw new Error(what + " must be a list.");
  if (x.length > 5000) throw new Error(what + " must be a list of at most 5,000.");
  return x;
}

// R: unknown_fields(). The fields that the format has, for those it has not:
// of the protocol itself, and of what its lists hold.
const FIELDS = [
  "format", "name", "title", "acronym", "short_title", "source", "phase", "indication", "therapeutic_area", "product",
  "participants", "age", "arms", "epochs", "visits", "activities", "schedule", "design", "eligibility", "notes",
];
const ITEM_FIELDS = {
  arms: ["name", "weight"], visits: ["id", "name", "epoch", "day", "before", "after"],
  activities: ["id", "name", "domain", "collects"],
};
function unknownFields(protocol) {
  const extra = new Set(Object.keys(protocol).filter((key) => !FIELDS.includes(key)));
  for (const [list, known] of Object.entries(ITEM_FIELDS)) {
    for (const x of own(protocol, list) ?? []) {
      if (isRecord(x)) for (const key of Object.keys(x)) if (!known.includes(key)) extra.add(list + "." + key);
    }
  }
  return [...extra].sort(byCodePoint);
}

// R: domain_of(). The domain an activity stands for, by its name and what it
// collects, in words the format's own package uses; "" for none.
const DOMAIN_WORDS = [
  ["VS", /vital|blood pressure|temperature|weight|height|pulse|heart rate|respirat/],
  ["LB", /hematolog|haematolog|chemistry|urinalysis|uninalysis|laborator|\blabs?\b|a1c|serolog|coagulation|specimen|blood sample|serum|plasma/],
  ["AE", /adverse/],
];
function domainOf(words) {
  const said = lower(words.join(" "));
  return DOMAIN_WORDS.find(([, pattern]) => pattern.test(said))?.[0] ?? "";
}

// R: also_names(). Whether the words of an ECG or a score also name vital
// signs, or lab tests: whole words that name a measurement, since "Vitality"
// and "Respiratory Questionnaire" name none. What it collects is looked up in
// lab_catalog besides. An ECG has a heart rate of its own.
const VITALS = "vital signs?|vitals|blood pressure|body weight|height|pulse|temperature|respiratory rate|respiration rate";
const NAMES_VITALS = new RegExp("(^| )(" + VITALS + "|heart rate)( |$)");
const NAMES_VITALS_ECG = new RegExp("(^| )(" + VITALS + ")( |$)");
const NAMES_LABS = /hematolog|haematolog|chemistry|urinalysis|uninalysis|laborator|(^| )labs?( |$)|a1c|serolog|coagulation|specimen|serum|plasma/;
function alsoNames(words, domain) {
  const said = lower(words.join(" | ")).replace(/[^a-z0-9|]+/g, " ");
  return { vitals: (domain === "EG" ? NAMES_VITALS_ECG : NAMES_VITALS).test(said), labs: NAMES_LABS.test(said) };
}

export function readProtocol(protocol, engine) {
  if ((own(protocol, "format") ?? null) === null && typeof own(protocol, "study") === "object" && protocol.study !== null &&
      (Object.hasOwn(protocol, "usdmVersion") || Object.hasOwn(protocol, "systemName"))) {
    throw new Error("This is a CDISC USDM file, which sim.data does not read. Open it in study.builder and save it as a protocol file, " +
      "of the format " + FORMAT + "; then use that file.");
  }
  if (own(protocol, "format") !== FORMAT) throw new Error("This is not a protocol of the format " + FORMAT + ".");
  checkDocument(protocol, "protocol");
  const items = (key) => itemsOf(own(protocol, key), "The protocol's " + key);
  const notes = [];

  const visits = items("visits").map((v) => {
    const id = text(v, "id");
    const said = text(v, "name");
    if (!id) throw new Error((said ? "The visit " + brief(said) : "A visit of the protocol") + " has no id.");
    const name = said || id;
    const day = own(v, "day");
    if (!isWhole(day)) throw new Error("The visit " + brief(name) + " needs a study day, in whole days.");
    if (day === 0) {
      throw new Error(
        "The visit " + brief(name) + " is on study day 0, which does not exist: day 1 is the day of first dose " +
          "and day -1 the day before it."
      );
    }
    return { id, name, epoch: text(v, "epoch"), day, before: own(v, "before") ?? 0, after: own(v, "after") ?? 0 };
  });
  if (!visits.length) throw new Error("The protocol has no visits.");
  visits.sort((a, b) => a.day - b.day);
  const sameName = twice(visits.map((v) => v.name));
  if (sameName !== undefined) throw new Error("There is more than one visit called " + brief(sameName) + ".");
  const sameId = twice(visits.map((v) => v.id));
  if (sameId !== undefined) throw new Error("The protocol has more than one visit with the id " + brief(sameId) + ".");

  // The last visit of a treatment epoch ends treatment.
  const treats = new Set(itemsOf(own(own(protocol, "design"), "epochs"), "The protocol's list of epochs")
    .filter((e) => ["treatment", "treatment epoch"].includes(lower(text(e, "type"))))
    .map((e) => text(e, "name")));
  let ends = visits.findLastIndex((v) => treats.has(v.epoch) && v.day > 0);
  if (ends < 0) {
    ends = visits.length - 1;
    notes.push("The protocol does not say which visits are treatment, so treatment ends at the last visit.");
  }

  // The activities, and the lab tests each stands for.
  const labs = labReader(engine);
  const activities = items("activities").map((a) => {
    const id = text(a, "id");
    const said = text(a, "name");
    const name = said || id;
    if (!id) throw new Error((said ? "The activity " + brief(said) : "An activity of the protocol") + " has no id.");
    const collects = itemsOf(own(a, "collects"), "What the activity " + brief(name) + " collects").map(clean).filter((x) => x !== "");
    // A domain that is left out is worked out: first by what the name says the
    // activity is, then by the words of its name and of what it collects. One
    // of null says that it is not simulated, but for an ECG or a score: see
    // kindOf().
    const words = [name, ...collects];
    const open = !Object.hasOwn(a, "domain");
    const domain = open ? kindOf(name) || domainOf(words) : text(a, "domain");
    // One activity stands for one thing. What the words of an ECG or a score
    // also name is not simulated for it.
    const also = open && ["EG", "QS"].includes(domain) ? alsoNames(words, domain) : {};
    if (open && ["EG", "QS"].includes(domain)) also.labs ||= collects.some(labs.isTest);
    return { id, name, domain, kind: domain || kindOf(name), collects, also };
  });
  const schedule = own(protocol, "schedule") ?? null;
  if (schedule !== null && !isRecord(schedule)) throw new Error("The protocol's schedule must list activities by visit id.");
  // Each visit's activities, in the order of the list of activities.
  const place = new Map();
  activities.forEach((a, k) => place.has(a.id) || place.set(a.id, k));
  const here = visits.map((v) => {
    const ids = itemsOf(own(schedule, v.id), "The schedule of the visit " + brief(v.name)).map(clean);
    const lost = ids.find((id) => !place.has(id));
    if (lost !== undefined) {
      throw new Error(
        "The schedule of the visit " + brief(v.name) + " names the activity " + brief(lost) + ", which the protocol does not have."
      );
    }
    return [...new Set(ids.map((id) => place.get(id)))].sort(byNumber).map((k) => activities[k]);
  });
  const visitIds = new Set(visits.map((v) => v.id));
  const [lost] = Object.keys(schedule ?? {}).filter((id) => !visitIds.has(id)).sort(byCodePoint);
  if (lost !== undefined) throw new Error("The schedule names the visit id " + brief(lost) + ", which the protocol does not have.");

  // What each visit collects.
  const unused = new Set();
  const rated = new Set();
  // The ECGs and scores whose words also name vital signs or lab tests, at a
  // visit that has none from any other activity.
  const noVitals = new Set();
  const noLabs = new Set();
  const visitEcgs = [];
  const visitScores = [];
  const visitForms = [];
  const visitLabs = [];
  visits.forEach((v, i) => {
    for (const a of here[i]) if (!["VS", "LB", "AE", "EG", "QS"].includes(a.kind)) unused.add(a.name);
    if (here[i].some((a) => a.kind === "EG")) visitEcgs.push({ ecg_visit: v.name });
    const drawn = new Set();
    for (const a of here[i]) if (a.domain === "LB") for (const n of labs.testsOf(a)) drawn.add(n);
    const tests = [...drawn].sort(byNumber);
    if (visitLabs.length + tests.length > 20000) {
      throw new Error("The protocol asks for more than 20,000 lab tests, counted at every visit.");
    }
    const forms = ["VISIT"];
    if (i === 0) forms.push("DM", "IE");
    if (here[i].some((a) => a.domain === "VS")) forms.push("VS");
    else for (const a of here[i]) if (a.also.vitals) noVitals.add(a.name);
    if (tests.length) forms.push("LB");
    else for (const a of here[i]) if (a.also.labs) noLabs.add(a.name);
    if (i === ends || i === visits.length - 1) forms.push("DS");
    for (const form of forms) visitForms.push({ form_visit: v.name, form });
    for (const n of tests) visitLabs.push({ lab_visit: v.name, lab_name: labs.nameOf(n) });
  });
  visits.forEach((v, i) => {
    const scores = new Set(here[i].filter((a) => a.kind === "QS").map((a) => a.name));
    if (visitScores.length + scores.size > 20000) {
      throw new Error("The protocol asks for more than 20,000 scores, counted at every visit.");
    }
    for (const score_name of scores) {
      rated.add(score_name);
      visitScores.push({ score_visit: v.name, score_name });
    }
  });

  // An arm is a name, or a name and its weight.
  const arms = items("arms").map((a) => {
    if (!isRecord(a)) return { name: clean(a), weight: 1, weighed: false };
    const name = text(a, "name");
    const weight = own(a, "weight") ?? null;
    if (weight !== null && !Number.isFinite(weight)) throw new Error("The arm " + brief(name) + " needs a weight that is a number.");
    return { name, weight: weight ?? 1, weighed: weight !== null };
  });
  if (!arms.length) {
    notes.push("The protocol has no arms, so the study cannot run until it is given arms (the reference table arms).");
  }
  if (arms.length > 1 && !arms.some((a) => a.weighed)) notes.push("The protocol gives no randomization ratio, so every arm has the same weight.");

  // The study record.
  const params = { study_end: "last_visit" };
  const studyId = text(protocol, "name").replace(/[^A-Za-z0-9]+/g, "-").replace(/^-|-$/g, "");
  if (studyId) params.study_id = studyId;
  const missing = [];
  for (const [nm, key] of [
    ["phase", "phase"], ["indication", "indication"], ["study_title", "title"], ["product", "product"],
  ]) {
    const v = text(protocol, key);
    if (v) params[nm] = v;
    else missing.push(key);
  }
  params.therapeutic_area = text(protocol, "therapeutic_area");
  if (!params.therapeutic_area) {
    // Its default is an area, Oncology, which this protocol does not name.
    notes.push("The protocol names no therapeutic area, so the study record leaves it empty.");
  }
  if (missing.length) notes.push("Not in the protocol, so made up on the study record: " + missing.join(", ") + ".");
  const planned = own(protocol, "participants") ?? null;
  if (Number.isInteger(planned) && planned > 0) {
    params.n_planned = planned;
    notes.push(
      "The protocol plans " + planned + " participants. Unless it is given n_participants, a run screens enough to " +
        "enroll about the number planned: a few more or fewer, by chance."
    );
  } else if (planned !== null) {
    notes.push("The protocol's planned number of participants is not a whole number above 0, so it is not used.");
  }

  const shown = ["acronym", "short_title", "age", "eligibility"].filter((key) => (own(protocol, key) ?? "") !== "");
  if (shown.length) notes.push("In the protocol and not simulated: " + shown.join(", ") + ".");
  const unknown = unknownFields(protocol);
  if (unknown.length) {
    notes.push("Fields of the protocol that sim.data does not know (" + unknown.length + "): " + brief(unknown.join("; "), 1000) + ".");
  }
  const say = (words, names) => {
    const list = [...names];
    if (list.length) notes.push(words + " (" + list.length + "): " + list.join("; ") + ".");
  };
  const catalog = labs.tables();
  say("Activities that are not simulated", unused);
  say("Scores the protocol measures, each simulated only when the reference table scores has a row for it", rated);
  for (const [what, names] of [["vital signs", noVitals], ["lab tests", noLabs]]) {
    if (!names.size) continue;
    notes.push(
      "Activities read as an ECG or a score by their name, at a visit where no other activity gives the " + what +
        " that their words also name, so that visit has none unless you give it some (" + names.size + "): " +
        brief([...names].join("; "), 1000) + "."
    );
  }
  say("Lab tests left out, since their result is not a number", catalog.yesNo);
  say("Lab tests recorded without a result, since the lab catalog has no range for them", catalog.noRange);
  say("Lab activities left out, since the protocol does not say which tests they hold", catalog.noTests);

  // What the file says of itself, such as what a study design held that a
  // protocol file has no place for: its own words, marked as such.
  const said = own(protocol, "notes");
  const theirs = typeof said === "string" ? [clean(said)] : items("notes").map(clean);
  for (const note of new Set(theirs.filter((x) => x !== ""))) notes.push("The protocol file's own words: \"" + brief(note, 1000) + "\"");

  const visitPlan = visits.map((v, i) => ({
    visit_n: i + 1, visit_name: v.name, visit_gaps: null, visit_day: v.day,
    visit_before: v.before, visit_after: v.after, ends_treatment: i === ends, if_left_early: null,
  }));
  visitPlan.forEach((v, i) => {
    for (const key of ["visit_before", "visit_after"]) {
      if (!isWhole(v[key])) throw new Error("Reference table visit_plan, row " + (i + 1) + ": " + key + " must be a whole number.");
    }
  });
  const settings = {
    params,
    reference: {
      arms: arms.map((a, i) => ({ arm_n: i + 1, arm_name: a.name, arm_weight: a.weight })),
      lab_tests: catalog.labTests,
      pk_samples: [],
      visit_ecgs: visitEcgs,
      visit_forms: visitForms,
      visit_labs: visitLabs,
      visit_plan: visitPlan,
      visit_scores: visitScores,
    },
    notes: notes.map(oneLine),
  };
  readHere.add(settings);
  return settings;
}

// R: activity_kind(). What an activity with no domain stands for, by its
// name. So an ECG or a score is simulated by its name also where the file gives
// it a domain of null, as study.builder does: the format has no domain for
// them. A recording that is worn or goes on, and putting on or taking off its
// electrodes, is no ECG of a visit. The scales are those named most often; one
// it does not know is noted as not simulated.
function kindOf(name) {
  const words = lower(name).replace(/[^a-z0-9+]+/g, " ");
  const has = (x) => new RegExp("(^| )(" + x + ")( |$)").test(words);
  const worn =
    has("ambulatory|holter|telemetry|continuous|monitor|monitors|monitoring|recorder|recorders|patch|patches|worn|wearable") ||
    has("electrode|electrodes|placed|placement|removed|removal") ||
    (has("(24|48|72) ?(h|hr|hrs|hour|hours)") && !has("after|post|postdose"));
  if (has("(ecg|ekg|electrocardiogram)s?") && !worn) return "EG";
  const score =
    has("adas|cibic[+]?|cibis|dad|npi|mmse|moca|cdr|hachinski|madrs|hamd|panss|updrs|edss|womac|haq|phq|sf 36|eq 5d") ||
    has("(questionnaire|scale|score|survey)s?|inventory|inventories");
  return score ? "QS" : "";
}

// Words that do not change which test a lab name means, when it ends in them.
const ENDINGS = [
  " concentration", " count", " of blood", " in blood", " in serum or plasma", " in serum plasma", " in serum", " in plasma",
];

// R: read_labs(). Looks lab tests up in lab_catalog by name and collects
// what a protocol asks for.
function labReader(engine) {
  const table = engine.reference.find((r) => r.id === "lab_catalog");
  const catalog = table.rows.map((r) =>
    Object.fromEntries(
      table.columns.map((c, i) => {
        const x = r[i];
        if (x === null) return [c.name, null];
        if (c.type === "BOOLEAN") return [c.name, String(x).toLowerCase() === "true"];
        return [c.name, c.type === "VARCHAR" ? x : Number(x)];
      })
    )
  );
  const known = new Map(catalog.flatMap((row, i) => row.lab_names.split("|").map((n) => [n, i])));
  const used = new Set();
  const extra = new Map();
  const extraNames = [];
  const yesNo = new Set();
  const noTests = new Set();

  const plain = (x) =>
    lower(x)
      .replace(/\([^()]*\)/g, " ")
      .replace(/[^a-z0-9%+]+/g, " ")
      .replace(/^ | $/g, "");
  const lookUp = (x, kinds) => {
    const full = plain(x);
    let short = full;
    for (let end; (end = ENDINGS.find((e) => short.endsWith(e))); ) short = short.slice(0, -end.length);
    for (const key of [full, short]) {
      const i = known.get(key);
      if (i !== undefined && kinds.includes(catalog[i].cat_kind)) return i;
    }
    return -1;
  };
  const isTest = (x) => lookUp(x, ["test"]) >= 0;
  const testNumber = (test, panel) => {
    const i = lookUp(test, ["test", "yes_no"]);
    if (i < 0 && !/(^| )presence( |$)/.test(plain(test))) {
      // Not in the catalog: a test of its own with no range.
      if (!extra.has(test)) {
        extra.set(test, { n: 1001 + extra.size, battery: panel });
        extraNames.push(test);
      }
      return [extra.get(test).n];
    }
    if (i < 0 || catalog[i].cat_kind === "yes_no") {
      yesNo.add(test);
      return [];
    }
    used.add(i);
    return [catalog[i].cat_n];
  };
  const read = new Map();
  const testsOf = (activity) => {
    // Each test once: an activity may list one a thousand times, at every visit.
    if (!read.has(activity)) read.set(activity, [...new Set(readTests(activity))]);
    return read.get(activity);
  };
  const readTests = (activity) => {
    if (activity.collects.length) return activity.collects.flatMap((test) => testNumber(test, activity.name));
    // No tests listed: the activity is one test, or names one or more panels.
    if (lookUp(activity.name, ["test", "yes_no"]) >= 0) return testNumber(activity.name, activity.name);
    const batteries = activity.name
      .split(/[,;&/]| and /)
      .map((part) => lookUp(part, ["panel"]))
      .filter((i) => i >= 0)
      .map((i) => catalog[i].lab_panel);
    if (!batteries.length) {
      noTests.add(activity.name);
      return [];
    }
    return catalog.flatMap((row, i) => {
      if (row.cat_kind !== "test" || !batteries.includes(row.lab_panel)) return [];
      used.add(i);
      return [row.cat_n];
    });
  };
  const tables = () => {
    // A test worked out from another needs that one in the table too.
    const rows = new Set(used);
    for (const i of used) {
      if (catalog[i].lb_from !== null) rows.add(catalog.findIndex((r) => r.cat_n === catalog[i].lb_from));
    }
    const labTests = [...rows].sort(byNumber).map((i) => ({
      lb_test_n: catalog[i].cat_n,
      ...Object.fromEntries(TABLE_KEYS.map((k) => [k, catalog[i][k]])),
    }));
    for (const [test, { n, battery }] of extra) {
      labTests.push({
        lb_test_n: n,
        ...Object.fromEntries(TABLE_KEYS.map((k) => [k, null])),
        lab_panel: upper(battery), lab_name: test, lb_graded: false,
      });
    }
    return { labTests, yesNo, noRange: extra.keys(), noTests };
  };
  const nameOf = (n) => catalog.find((r) => r.cat_n === n)?.lab_name ?? extraNames[n - 1001];
  return { testsOf, isTest, nameOf, tables };
}

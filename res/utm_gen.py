#!/usr/bin/env python3
"""Generic UTM generator.

Given any Turing-machine spec JSON (compatible with this repo's simulator),
produce a UTM that simulates it.

Usage:
    python3 utm_gen.py <spec.json> [--out <out.json>]
    python3 utm_gen.py <spec.json> --input <sim_input>   # also print encoded tape

Encoding:
    - Each simulated state name is mapped to a single lowercase char (a-z).
    - Each simulated alphabet symbol stays as-is on the tape (must already be
      a single char, and must not clash with `|`, `#`, `_`, `>`, `L`, `R`
      or with the chosen state chars).
    - Each simulated alphabet symbol gets a "marked" (head-here) twin from
      the uppercase pool, chosen to avoid clashing with anything used.
    - `|` separates transitions, `#` separates the program from the input,
      `>` is the explicit start-of-input delimiter, `_` is the UTM's blank.

Tape layout:
    |<t1>|<t2>|...|<tn>|<state_register>#><sim_input>
    where <ti> = <from><read><to><write><action>  (5 single chars),
    and `>` is the start-of-input delimiter.

    During init the UTM walks from the leftmost cell past everything until
    it sees `>`, overwrites `>` with a simulated blank, and marks the next
    cell as the head position. The consumed `>` thus becomes a single
    simulated-blank cell to the left of the input -- enough for machines
    that read at most one blank on the left (palindrome, 0n1n).

    If your machine reads more than one blank to the left, prepend extra
    simulated blanks before `>` manually.

Right edge:
    The UTM auto-extends rightward: a fresh UTM-blank cell encountered by
    the simulated head is treated as a freshly-encountered simulated blank.
"""

import argparse
import json
import sys
from pathlib import Path

# Reserved UTM tape characters that the user's alphabet must avoid.
PIPE = "|"
HASH = "#"
BLANK = "_"
START = ">"
ACTION_CHARS = ["L", "R"]
RESERVED = {PIPE, HASH, BLANK, START, "L", "R"}

STATE_POOL = "abcdefghijklmnopqrstuvwxyz"
MARKER_POOL = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"


def make_encoding(spec):
    """Return (state_map, marker_map) — name/char dictionaries."""
    alpha = spec["alphabet"]
    blank_sim = spec["blank"]
    state_names = spec["states"]

    # Validate alphabet characters.
    for c in alpha:
        if len(c) != 1:
            raise ValueError(f"alphabet symbol {c!r} is not a single char")
        if c in RESERVED:
            raise ValueError(
                f"alphabet symbol {c!r} clashes with reserved {sorted(RESERVED)}"
            )
    if blank_sim not in alpha:
        raise ValueError("simulated blank not in alphabet")

    used = set(RESERVED) | set(alpha)

    state_map = {}
    for name in state_names:
        candidate = next((c for c in STATE_POOL if c not in used), None)
        if candidate is None:
            raise ValueError(
                f"out of single-char state codes (have {len(state_names)} states)"
            )
        state_map[name] = candidate
        used.add(candidate)

    marker_map = {}
    for c in alpha:
        candidate = None
        if c.isalpha() and c.upper() not in used:
            candidate = c.upper()
        if candidate is None:
            candidate = next((m for m in MARKER_POOL if m not in used), None)
        if candidate is None:
            raise ValueError(f"no marker available for alphabet symbol {c!r}")
        marker_map[c] = candidate
        used.add(candidate)

    return state_map, marker_map


def build_utm(spec):
    state_map, marker_map = make_encoding(spec)
    sim_blank = spec["blank"]

    sim_states = list(state_map.values())
    sim_alpha = list(spec["alphabet"])
    markers = list(marker_map.values())
    halt_chars = set(state_map[n] for n in spec["finals"])
    init_char = state_map[spec["initial"]]

    enc_trans = {}
    for name, trs in spec["transitions"].items():
        fc = state_map[name]
        for tr in trs:
            ac = "L" if tr["action"].upper() == "LEFT" else "R"
            enc_trans[(fc, tr["read"])] = (state_map[tr["to_state"]], tr["write"], ac)

    output_triples = sorted(set(enc_trans.values()))
    output_qw = sorted(set((q, w) for q, w, _ in output_triples))
    output_qa = sorted(set((q, a) for q, _, a in output_triples))
    reads_used = sorted(set(r for _, r in enc_trans.keys()))

    table_chars = [PIPE] + sim_states + sim_alpha + ACTION_CHARS

    alphabet = (
        [PIPE, HASH, BLANK, START]
        + sim_states
        + sim_alpha
        + ACTION_CHARS
        + markers
    )

    states = []
    transitions = {}

    def add(name, trs):
        states.append(name)
        transitions[name] = trs

    def t(read, to_state, write, action):
        return {
            "read": read,
            "to_state": to_state,
            "write": write,
            "action": action,
        }

    # --- find_input_start: walk R until the '>' start-of-input delimiter ---
    # Consumes '>' by overwriting it with a simulated blank, then steps R
    # onto the first real input cell. Any number of '.' pad cells (or other
    # transition-table chars) between '#' and '>' is fine -- we just walk
    # past everything until '>'.
    trs = []
    for s in [PIPE, HASH] + sim_states + sim_alpha + ACTION_CHARS:
        trs.append(t(s, "find_input_start", s, "RIGHT"))
    trs.append(t(START, "mark_first", sim_blank, "RIGHT"))
    add("find_input_start", trs)

    # --- mark_first: mark the first real input cell, then enter get_state ---
    trs = []
    for plain, marker in marker_map.items():
        if plain in reads_used:
            trs.append(t(plain, f"get_state/symbol:{plain}", marker, "LEFT"))
    if sim_blank in reads_used:
        # Empty input (no chars after pad): treat fresh UTM-blank as sim-blank.
        trs.append(
            t(BLANK, f"get_state/symbol:{sim_blank}", marker_map[sim_blank], "LEFT")
        )
    add("mark_first", trs)

    # --- get_state/symbol:S: walk left through input to '#' ---
    for S in reads_used:
        name = f"get_state/symbol:{S}"
        trs = []
        for s in sim_alpha:
            trs.append(t(s, name, s, "LEFT"))
        trs.append(t(HASH, f"read_state/symbol:{S}", HASH, "LEFT"))
        add(name, trs)

    # --- read_state/symbol:S: dispatch by Q ---
    for S in reads_used:
        name = f"read_state/symbol:{S}"
        trs = []
        for Q in sim_states:
            trs.append(t(Q, f"go_to_start/symbol:{S}/state:{Q}", Q, "LEFT"))
        add(name, trs)

    # --- go_to_start: walk left to UTM blank, then turn around ---
    for S in reads_used:
        for Q in sim_states:
            name = f"go_to_start/symbol:{S}/state:{Q}"
            trs = []
            for s in table_chars:
                trs.append(t(s, name, s, "LEFT"))
            trs.append(t(BLANK, f"match_state/symbol:{S}/state:{Q}", BLANK, "RIGHT"))
            add(name, trs)

    # --- match_state: consume '|' or compare <from> ---
    for S in reads_used:
        for Q in sim_states:
            name = f"match_state/symbol:{S}/state:{Q}"
            trs = [t(PIPE, name, PIPE, "RIGHT")]
            for q2 in sim_states:
                target = (
                    f"match_symbol/symbol:{S}/state:{Q}"
                    if q2 == Q
                    else f"skip_transition/symbol:{S}/state:{Q}"
                )
                trs.append(t(q2, target, q2, "RIGHT"))
            add(name, trs)

    # --- match_symbol: compare <read>, drop carry on full match ---
    for S in reads_used:
        for Q in sim_states:
            name = f"match_symbol/symbol:{S}/state:{Q}"
            trs = []
            for s in sim_alpha:
                target = (
                    "read_to" if s == S else f"skip_transition/symbol:{S}/state:{Q}"
                )
                trs.append(t(s, target, s, "RIGHT"))
            add(name, trs)

    # --- skip_transition: walk right to next '|', then retry match_state ---
    for S in reads_used:
        for Q in sim_states:
            name = f"skip_transition/symbol:{S}/state:{Q}"
            trs = []
            for s in sim_states + sim_alpha + ACTION_CHARS:
                trs.append(t(s, name, s, "RIGHT"))
            trs.append(t(PIPE, f"match_state/symbol:{S}/state:{Q}", PIPE, "RIGHT"))
            add(name, trs)

    # --- read_to: dispatch by to_state Q ---
    trs = []
    for Q in sim_states:
        trs.append(t(Q, f"read_write/state:{Q}", Q, "RIGHT"))
    add("read_to", trs)

    # --- read_write/state:Q: dispatch by write symbol W ---
    for Q in sim_states:
        name = f"read_write/state:{Q}"
        trs = []
        for qq, w in output_qw:
            if qq == Q:
                trs.append(t(w, f"read_action/state:{Q}/write:{w}", w, "RIGHT"))
        add(name, trs)

    # --- read_action/state:Q/write:W: dispatch by action A ---
    for Q, W in output_qw:
        name = f"read_action/state:{Q}/write:{W}"
        trs = []
        for qq, w, a in output_triples:
            if qq == Q and w == W:
                trs.append(
                    t(a, f"to_register/state:{Q}/write:{W}/action:{a}", a, "RIGHT")
                )
        add(name, trs)

    # --- to_register: walk right to '#', step left onto register ---
    for Q, W, A in output_triples:
        name = f"to_register/state:{Q}/write:{W}/action:{A}"
        trs = []
        for s in table_chars:
            trs.append(t(s, name, s, "RIGHT"))
        trs.append(
            t(HASH, f"write_register/state:{Q}/write:{W}/action:{A}", HASH, "LEFT")
        )
        add(name, trs)

    # --- write_register: overwrite register with Q, step right ---
    for Q, W, A in output_triples:
        name = f"write_register/state:{Q}/write:{W}/action:{A}"
        trs = []
        for qq in sim_states:
            trs.append(t(qq, f"find_marker/state:{Q}/write:{W}/action:{A}", Q, "RIGHT"))
        add(name, trs)

    # --- find_marker: walk right to a marker, write W, move per A ---
    for Q, W, A in output_triples:
        name = f"find_marker/state:{Q}/write:{W}/action:{A}"
        trs = [t(HASH, name, HASH, "RIGHT")]
        for s in sim_alpha:
            trs.append(t(s, name, s, "RIGHT"))
        direction = "LEFT" if A == "L" else "RIGHT"
        for plain, marker in marker_map.items():
            trs.append(t(marker, f"mark_new/state:{Q}/action:{A}", W, direction))
        add(name, trs)

    # --- mark_new: mark the new cell, step L, loop or HALT ---
    # When halting, write the *plain* symbol instead of a marker, so the
    # final tape contains no UTM bookkeeping characters.
    for Q, A in output_qa:
        name = f"mark_new/state:{Q}/action:{A}"
        trs = []
        halting = Q in halt_chars
        for plain, marker in marker_map.items():
            if halting:
                target = "HALT"
                write_val = plain
            elif plain in reads_used:
                target = f"get_state/symbol:{plain}"
                write_val = marker
            else:
                continue
            trs.append(t(plain, target, write_val, "LEFT"))
        # Auto-extend rightward: a fresh UTM-blank counts as a simulated blank.
        if halting:
            trs.append(t(BLANK, "HALT", sim_blank, "LEFT"))
        elif sim_blank in reads_used:
            trs.append(
                t(BLANK, f"get_state/symbol:{sim_blank}", marker_map[sim_blank], "LEFT")
            )
        add(name, trs)

    states.append("HALT")
    transitions["HALT"] = []

    # --- sanity checks ---
    names = set(states)
    for st, tl in transitions.items():
        for tr in tl:
            assert tr["to_state"] in names, f"bad target {tr['to_state']} from {st}"
    alpha_set = set(alphabet)
    for st, tl in transitions.items():
        for tr in tl:
            for f in ("read", "write"):
                assert tr[f] in alpha_set, f"{tr[f]!r} in {st}/{f} not in alphabet"
    for st, tl in transitions.items():
        seen = set()
        for tr in tl:
            assert tr["read"] not in seen, f"duplicate read {tr['read']!r} in {st}"
            seen.add(tr["read"])

    utm_spec = {
        "name": f"utm_{spec['name']}",
        "alphabet": alphabet,
        "blank": BLANK,
        "states": states,
        "initial": "find_input_start",
        "finals": ["HALT"],
        "transitions": transitions,
    }

    return utm_spec, state_map, marker_map, init_char, enc_trans


def program_prefix(state_map, enc_trans, init_char):
    """The fixed left part of any UTM input tape for this machine."""
    parts = []
    for (fc, rc), (tc, wc, ac) in sorted(enc_trans.items()):
        parts.append(f"|{fc}{rc}{tc}{wc}{ac}")
    return "".join(parts) + f"|{init_char}#"


def encode_input(spec, state_map, enc_trans, init_char, sim_input):
    """Produce the full UTM input tape for a simulated input string.

    Layout:
        <program prefix>#><sim_input>
    `>` is the start-of-input delimiter; the UTM consumes it during init
    (overwriting it with a simulated blank), giving the simulated machine
    exactly one simulated-blank cell to the left of its input. If your
    machine reads more than one blank to the left, prepend extra simulated
    blanks before '>' manually.
    """
    return program_prefix(state_map, enc_trans, init_char) + START + sim_input


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("spec", type=Path)
    ap.add_argument("--out", type=Path)
    ap.add_argument("--input", help="encode a simulated input and print the UTM tape")
    args = ap.parse_args()

    spec = json.loads(args.spec.read_text())
    utm_spec, state_map, marker_map, init_char, enc_trans = build_utm(spec)

    out_path = args.out or args.spec.parent / f"utm_{spec['name']}.json"
    out_path.write_text(json.dumps(utm_spec, indent=2) + "\n")

    print(f"Wrote {out_path}", file=sys.stderr)
    print(
        f"  {len(utm_spec['states'])} states, "
        f"{sum(len(v) for v in utm_spec['transitions'].values())} transitions",
        file=sys.stderr,
    )
    print(file=sys.stderr)
    print("State encoding:", file=sys.stderr)
    for name, c in state_map.items():
        tag = []
        if name == spec["initial"]:
            tag.append("initial")
        if name in spec["finals"]:
            tag.append("final")
        suf = f"  ({', '.join(tag)})" if tag else ""
        print(f"  {name!r:>25} -> {c!r}{suf}", file=sys.stderr)
    print(file=sys.stderr)
    print("Marker encoding (alphabet -> head-marked):", file=sys.stderr)
    for c, m in marker_map.items():
        tag = "  (simulated blank)" if c == spec["blank"] else ""
        print(f"  {c!r} -> {m!r}{tag}", file=sys.stderr)
    print(file=sys.stderr)
    print("Program prefix:", file=sys.stderr)
    print(
        f"  {program_prefix(state_map, enc_trans, init_char)}{START}<simulated_input>",
        file=sys.stderr,
    )

    if args.input is not None:
        tape = encode_input(
            spec, state_map, enc_trans, init_char, args.input
        )
        print(tape)


if __name__ == "__main__":
    main()

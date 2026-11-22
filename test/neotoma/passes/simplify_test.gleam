import birdie
import gleam/list
import gleam/option
import gleam/pair
import gleam/string
import neotoma/ir/norep as g
import neotoma/passes/simplify
import pprint

pub fn simplify_peephole_flatten_redundant_sequences_test() {
  let input =
    g.Grammar(
      name: "simplify_peephole_flatten_redundant_sequences_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Sequence(
            [
              g.Primary(g.Atomic(g.Terminal(g.String("neotoma")))),
            ],
            option.None,
          ),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(title: "simplify_peephole_flatten_redundant_sequences_test")
}

pub fn simplify_peephole_flatten_redundant_choices_test() {
  let input =
    g.Grammar(
      name: "simplify_peephole_flatten_redundant_choices_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Choice([g.Primary(g.Atomic(g.Terminal(g.String("neotoma"))))]),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(title: "simplify_peephole_flatten_redundant_choices_test")
}

pub fn simplify_peephole_flatten_nested_redundant_sequences_test() {
  let input =
    g.Grammar(
      name: "simplify_peephole_flatten_nested_redundant_sequences_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Primary(
            g.Optional(g.Sequence(
              [g.Primary(g.Atomic(g.Terminal(g.String("neotoma"))))],
              option.None,
            )),
          ),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(
    title: "simplify_peephole_flatten_nested_redundant_sequences_test",
  )
}

pub fn simplify_peephole_flatten_nested_redundant_choices_test() {
  let input =
    g.Grammar(
      name: "simplify_peephole_flatten_nested_redundant_choices_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Primary(
            g.Assert(
              g.Choice([g.Primary(g.Atomic(g.Terminal(g.String("neotoma"))))]),
            ),
          ),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(
    title: "simplify_peephole_flatten_nested_redundant_choices_test",
  )
}

pub fn simplify_peephole_flatten_deep_nested_redundant_test() {
  let input =
    g.Grammar(
      name: "simplify_peephole_flatten_deep_nested_redundant_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Choice([
            g.Sequence(
              [
                g.Choice([
                  g.Sequence(
                    [
                      g.Primary(g.Atomic(g.Terminal(g.String("neotoma")))),
                    ],
                    option.None,
                  ),
                ]),
              ],
              option.None,
            ),
          ]),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(title: "simplify_peephole_flatten_deep_nested_redundant_test")
}

pub fn simplify_flatten_choice_in_choice_test() {
  let input =
    g.Grammar(
      name: "simplify_flatten_choice_in_choice_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Choice([
            g.Primary(g.Atomic(g.Terminal(g.Anything))),
            g.Choice([
              g.Primary(g.Atomic(g.Terminal(g.Anything))),
              g.Primary(g.Atomic(g.Terminal(g.String("neotoma")))),
            ]),
            g.Primary(g.Atomic(g.Terminal(g.Anything))),
          ]),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(title: "simplify_flatten_choice_in_choice_test")
}

pub fn simplify_flatten_sequence_in_sequence_test() {
  let input =
    g.Grammar(
      name: "simplify_flatten_sequence_in_sequence_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Sequence(
            [
              g.Primary(g.Atomic(g.Terminal(g.Anything))),
              g.Sequence(
                [
                  g.Primary(g.Atomic(g.Terminal(g.Anything))),
                  g.Primary(g.Atomic(g.Terminal(g.String("neotoma")))),
                ],
                option.None,
              ),
              g.Primary(g.Atomic(g.Terminal(g.Anything))),
            ],
            option.None,
          ),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(title: "simplify_flatten_sequence_in_sequence_test")
}

pub fn simplify_inlines_small_nonterminal_test() {
  let input =
    g.Grammar(
      name: "simplify_inlines_small_nonterminal_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Sequence(
            [
              g.Primary(g.Atomic(g.Nonterminal("ws"))),
              g.Primary(g.Atomic(g.Terminal(g.String("neotoma")))),
              g.Primary(g.Atomic(g.Nonterminal("ws"))),
            ],
            option.None,
          ),
        ),
        g.Definition(
          name: "ws",
          expr: g.Primary(g.Atomic(g.Nonterminal("ws_star"))),
        ),
        // We manually expanded repetition here
        g.Definition(
          name: "ws_star",
          expr: g.Choice([
            g.Sequence(
              [
                g.Choice([
                  g.Primary(g.Atomic(g.Terminal(g.String(" ")))),
                  g.Primary(g.Atomic(g.Terminal(g.String("\t")))),
                ]),
                g.Primary(g.Atomic(g.Nonterminal("ws_star"))),
              ],
              option.None,
            ),
            g.Primary(g.Atomic(g.Epsilon)),
          ]),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(title: "simplify_inlines_small_nonterminal_test")
}

pub fn simplify_deletes_unused_nonterminal_test() {
  let input =
    g.Grammar(
      name: "simplify_deletes_unused_nonterminal_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Sequence(
            [
              g.Primary(g.Atomic(g.Terminal(g.String("neotoma")))),
            ],
            option.None,
          ),
        ),
        g.Definition(
          name: "ws",
          expr: g.Choice([
            g.Primary(g.Atomic(g.Terminal(g.String(" ")))),
            g.Primary(g.Atomic(g.Terminal(g.String("\t")))),
          ]),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(title: "simplify_deletes_unused_nonterminal_test")
}

pub fn simplify_converts_raw_terminals_switch_test() {
  let input =
    g.Grammar(
      name: "simplify_converts_raw_terminals_switch_test",
      rules: [
        g.Definition(
          name: "top",
          expr: g.Choice([
            g.Primary(g.Atomic(g.Terminal(g.String("neotoma")))),
            g.Primary(g.Atomic(g.Terminal(g.String("neov")))),
            g.Primary(g.Atomic(g.Terminal(g.String("neo")))),
            g.Primary(g.Atomic(g.Terminal(g.String("neon")))),
            g.Primary(g.Atomic(g.Terminal(g.String("neoverse")))),
            g.Primary(g.Atomic(g.Terminal(g.String("new")))),
            g.Primary(g.Atomic(g.Terminal(g.String("nee")))),
            g.Primary(g.Atomic(g.Terminal(g.String("neon-lights")))),
          ]),
        ),
      ],
      top_level_code: option.None,
    )

  input
  |> simplify.simplify
  |> pprint.format
  |> birdie.snap(title: "simplify_converts_raw_terminals_switch_test")
}

pub fn simplify_sorts_switch_ops_largest_first_test() {
  let terminals = [
    ">>>=",
    ">>=",
    "<<=",
    ">>>",
    ">>",
    "<<",
    "+=",
    "-=",
    "*=",
    "/=",
    "%=",
    "&=",
    "^=",
    "|=",
    "++",
    "--",
    "&&",
    "||",
    "<=",
    ">=",
    "==",
    "!=",
    ";",
    ":",
    ",",
    ".",
    "{",
    "}",
    "(",
    ")",
    "[",
    "]",
    "!",
    "~",
    "+",
    "-",
    "*",
    "/",
    "%",
    "<",
    ">",
    "=",
    "&",
    "^",
    "|",
    "?",
  ]

  let sorted_ops =
    terminals
    |> list.map(fn(s) { #(s, option.None) })
    |> simplify.sort_switch_ops
    |> list.map(pair.first)
  let biggest_first = terminals |> list.sort(string.compare) |> list.reverse

  assert sorted_ops == biggest_first
}

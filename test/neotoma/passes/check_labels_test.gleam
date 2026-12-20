import birdie
import gleam/option
import neotoma/ir/grammar as g
import neotoma/passes/check_labels
import pprint

pub fn is_valid_label_test() {
  // Acceptable Erlang variable names can be labels
  assert check_labels.is_valid_label("A")
  assert check_labels.is_valid_label("Foo")
  assert check_labels.is_valid_label("Z123878")
  assert check_labels.is_valid_label("B_a_r__")

  // Valid variables with leading underscores are not allowed
  assert False == check_labels.is_valid_label("_Ignored")
  assert False == check_labels.is_valid_label("_")
  assert False == check_labels.is_valid_label("____")

  // Invalid variable names are not allowed
  assert False == check_labels.is_valid_label("foo")
  assert False == check_labels.is_valid_label("12345")
  assert False == check_labels.is_valid_label("-^%&$!~")
  assert False == check_labels.is_valid_label(" ")
  assert False == check_labels.is_valid_label("\t")
  assert False == check_labels.is_valid_label("\n")
  assert False == check_labels.is_valid_label("\r")
}

pub fn check_labels_in_grammar_test() {
  let title = "check_labels_in_grammar_test"
  // 1. Traverse deep expressions to find labels
  // 2. Invalid labels have the expression context and the rule
  let anything = g.Primary(g.Atomic(g.Terminal(g.Anything)))
  let assert Error(errs) =
    check_labels.check_labels(g.Grammar(
      name: title,
      rules: [
        g.Definition(
          name: "top",
          expr: g.Sequence(
            [
              g.Primary(g.Labeled(anything, "_")),
              g.Primary(g.Labeled(anything, "Valid")),
              g.Primary(g.Labeled(
                g.Primary(g.Atomic(g.Nonterminal("other"))),
                "%&$&#^&",
              )),
            ],
            option.None,
          ),
        ),
        g.Definition(
          name: "other",
          expr: g.Choice([
            g.Primary(g.Labeled(
              g.Primary(g.Atomic(g.Nonterminal("other"))),
              "-",
            )),
            g.Primary(g.Labeled(anything, "\t")),
          ]),
        ),
      ],
      top_level_code: option.None,
    ))

  errs
  |> pprint.format
  |> birdie.snap(title)
}

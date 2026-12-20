import birdie
import gleam/option
import neotoma/code
import neotoma/ir/grammar as g
import neotoma/ir/mini_erl
import neotoma/passes/eliminate_dead_matches
import neotoma/passes/expand_charclasses
import neotoma/passes/expand_repetition
import neotoma/passes/flatten_cases
import neotoma/passes/generate_abstract
import neotoma/passes/memo_analysis
import neotoma/passes/process_code_blocks
import neotoma/passes/prohibit_indirect_lr
import neotoma/passes/prune_unused_vars
import neotoma/passes/rename_rules
import neotoma/passes/rewrite_simple_lr
import neotoma/passes/simplify
import neotoma/passes/uniquify
import pprint

pub fn eliminate_dead_matches_lookahead_test() {
  let title = "eliminate_dead_matches_lookahead_test"
  let p1 =
    g.Grammar(
      name: title,
      rules: [
        g.Definition(
          name: "root",
          // root <- &"neo" Name:("neotoma" / "neo-natal" / "neo") %{ Name }
          expr: g.Sequence(
            [
              g.Primary(
                g.Assert(g.Primary(g.Atomic(g.Terminal(g.String("neo"))))),
              ),
              g.Primary(g.Labeled(
                g.Choice([
                  g.Primary(g.Atomic(g.Terminal(g.String("neotoma")))),
                  g.Primary(g.Atomic(g.Terminal(g.String("neo-natal")))),
                  g.Primary(g.Atomic(g.Terminal(g.String("neo")))),
                ]),
                "Name",
              )),
            ],
            code: option.Some(
              code.Generated(mini_erl.Variable("Name", mini_erl.User)),
            ),
          ),
        ),
      ],
      top_level_code: option.None,
    )
    |> prepasses

  let p2 = eliminate_dead_matches.eliminate_dead_matches(p1)

  // assert p2 == p1
  //
  p2
  |> pprint.format
  |> birdie.snap(title)
}

fn prepasses(grammar: g.Grammar) -> List(mini_erl.Form) {
  let assert Ok(g1) =
    grammar
    |> rename_rules.rename_rules
    |> expand_charclasses.expand_charclasses
    |> expand_repetition.expand_repetition
    |> rewrite_simple_lr.rewrite_simple_lr
    |> prohibit_indirect_lr.prohibit_indirect_lr
  let g = simplify.simplify(g1)
  let memos = memo_analysis.memo_analysis(g)

  let assert Ok(phase2) = process_code_blocks.process_code_blocks(g)

  phase2
  |> generate_abstract.generate_abstract_rule_functions(memos)
  |> flatten_cases.flatten_cases
  |> uniquify.uniquify
  |> prune_unused_vars.prune_unused_vars
}

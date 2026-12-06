import gleam/option
import neotoma/ir/grammar as g
import neotoma/ir/no_classes as out
import neotoma/passes/expand_charclasses

pub fn expand_charclasses_single_chars_test() {
  // punct <- [_-]
  let g1 =
    g.Grammar(
      name: "punct",
      rules: [
        g.Definition(
          "punct",
          g.Primary(
            g.Atomic(
              g.Terminal(
                kind: g.CharacterClass([
                  g.SingleCharacter("_"),
                  g.SingleCharacter("-"),
                ]),
              ),
            ),
          ),
        ),
      ],
      top_level_code: option.None,
    )

  let g2 = expand_charclasses.expand_charclasses(g1)
  assert g2
    == out.Grammar(
      "punct",
      [
        out.Definition(
          "punct",
          out.Choice([
            out.Primary(out.Atomic(out.Terminal(out.String("_")))),
            out.Primary(out.Atomic(out.Terminal(out.String("-")))),
          ]),
        ),
      ],
      option.None,
    )
}

pub fn expand_charclasses_single_range_test() {
  // punct <- [a-b]
  let g1 =
    g.Grammar(
      "punct",
      [
        g.Definition(
          "punct",
          g.Primary(
            g.Atomic(
              g.Terminal(kind: g.CharacterClass([g.CharacterRange("a", "b")])),
            ),
          ),
        ),
      ],
      option.None,
    )

  let g2 = expand_charclasses.expand_charclasses(g1)
  assert g2
    == out.Grammar(
      "punct",
      [
        out.Definition(
          "punct",
          out.Choice([
            out.Primary(out.Atomic(out.Terminal(out.String("b")))),
            out.Primary(out.Atomic(out.Terminal(out.String("a")))),
          ]),
        ),
      ],
      option.None,
    )
}

pub fn expand_charclasses_ranges_and_chars_test() {
  // punct <- [a-b*+]
  let g1 =
    g.Grammar(
      "punct",
      [
        g.Definition(
          "punct",
          g.Primary(
            g.Atomic(
              g.Terminal(
                kind: g.CharacterClass([
                  g.CharacterRange("a", "b"),
                  g.SingleCharacter("*"),
                  g.SingleCharacter("+"),
                ]),
              ),
            ),
          ),
        ),
      ],
      option.None,
    )

  let g2 = expand_charclasses.expand_charclasses(g1)
  assert g2
    == out.Grammar(
      "punct",
      [
        out.Definition(
          "punct",
          out.Choice([
            out.Primary(out.Atomic(out.Terminal(out.String("b")))),
            out.Primary(out.Atomic(out.Terminal(out.String("a")))),
            out.Primary(out.Atomic(out.Terminal(out.String("*")))),
            out.Primary(out.Atomic(out.Terminal(out.String("+")))),
          ]),
        ),
      ],
      option.None,
    )
}

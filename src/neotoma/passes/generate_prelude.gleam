import gleam/list
import gleam/option
import neotoma/code
import neotoma/ir/mini_erl as a
import neotoma/ir/norep_code as g
import neotoma/reserved

pub fn generate_prelude(
  rules: List(a.Form),
  grammar: g.Grammar,
) -> List(a.Form) {
  let module_attrs = [a.Module(grammar.name), a.Export([#("string", 1)])]
  let user_code = case grammar.top_level_code {
    option.Some(code.TopLevelCode(syntax_trees)) -> [a.ParsedForm(syntax_trees)]
    option.None -> []
  }
  let funs = [
    generate_string_entrypoint(grammar),
    generate_advance_position(),
  ]
  list.flatten([module_attrs, user_code, funs, rules])
}

pub fn generate_string_entrypoint(grammar: g.Grammar) -> a.Form {
  let assert [g.Definition(name:, ..), ..] = grammar.rules
  let subject =
    a.Apply(a.LocalFunction(name), [
      a.Variable("Input", a.Generated),
      a.MapConstructor([
        #(a.Atom("offset"), a.Integer(0)),
        #(a.Atom("line"), a.Integer(1)),
        #(a.Atom("column"), a.Integer(1)),
      ]),
      a.MapConstructor([]),
    ])
  a.Function(
    "string",
    a.FunctionClause([a.VariablePattern("Input", a.Generated)], [
      a.Case(subject, [
        a.CaseClause(
          a.TuplePattern([
            a.AtomPattern("ok"),
            a.TuplePattern([
              a.VariablePattern("Result", a.Generated),
              a.VariablePattern("Remainder", a.Generated),
              a.VariablePattern("Position", a.Generated),
              a.Ignore,
            ]),
          ]),
          [
            a.Tuple([
              a.Atom("ok"),
              a.Tuple([
                a.Variable("Result", a.Generated),
                a.Variable("Remainder", a.Generated),
                a.Variable("Position", a.Generated),
              ]),
            ]),
          ],
        ),
        a.CaseClause(
          a.TuplePattern([
            a.AtomPattern("error"),
            a.TuplePattern([
              a.VariablePattern("Error", a.Generated),
              a.Ignore,
            ]),
          ]),
          [
            a.Tuple([
              a.Atom("error"),
              a.Variable("Error", a.Generated),
            ]),
          ],
        ),
      ]),
    ]),
  )
}

// advance_position_from_match(Bin, Position) ->
//     #{offset := Offset, line := Line, column := Column} = Position,
//     case Bin of
//         <<>> -> Position;
//         <<"\r\n", Rest/binary>> ->
//             advance_position_from_match(Rest,
//                 #{offset => Offset+2, line => Line+1, column => 1});
//         <<"\n", Rest/binary>> ->
//             advance_position_from_match(Rest,
//                 #{offset => Offset+1, line => Line+1, column => 1 });
//         <<Char/utf8, Rest/binary>> ->
//             CharLen = byte_size(unicode:characters_to_binary([Char], utf8)),
//             advance_position_from_match(Rest,
//                 Position#{offset :=Offset+CharLen, column :=Column+1})
//     end.
fn generate_advance_position() -> a.Form {
  a.Function(
    reserved.advance_fun_name,
    a.FunctionClause(
      [
        a.VariablePattern("Bin", a.Generated),
        a.VariablePattern("Position", a.Generated),
      ],
      [
        a.Match(
          a.MapPattern([
            #(a.AtomPattern("offset"), a.VariablePattern("Offset", a.Generated)),
            #(a.AtomPattern("line"), a.VariablePattern("Line", a.Generated)),
            #(a.AtomPattern("column"), a.VariablePattern("Column", a.Generated)),
          ]),
          a.Variable("Position", a.Generated),
        ),
        a.Case(a.Variable("Bin", a.Generated), [
          a.CaseClause(a.BinaryPattern([]), [
            a.Variable("Position", a.Generated),
          ]),
          a.CaseClause(
            a.BinaryPattern([
              a.BinaryStringField("\r\n"),
              a.BinaryVariable("Rest", [a.Bytes], a.Generated),
            ]),
            [
              a.Apply(a.LocalFunction(reserved.advance_fun_name), [
                a.Variable("Rest", a.Generated),
                a.MapConstructor([
                  #(
                    a.Atom("offset"),
                    a.Infix(
                      a.Variable("Offset", a.Generated),
                      a.Plus,
                      a.Integer(2),
                    ),
                  ),
                  #(
                    a.Atom("line"),
                    a.Infix(
                      a.Variable("Line", a.Generated),
                      a.Plus,
                      a.Integer(1),
                    ),
                  ),
                  #(a.Atom("column"), a.Integer(1)),
                ]),
              ]),
            ],
          ),
          a.CaseClause(
            a.BinaryPattern([
              a.BinaryStringField("\n"),
              a.BinaryVariable("Rest", [a.Bytes], a.Generated),
            ]),
            [
              a.Apply(a.LocalFunction(reserved.advance_fun_name), [
                a.Variable("Rest", a.Generated),
                a.MapConstructor([
                  #(
                    a.Atom("offset"),
                    a.Infix(
                      a.Variable("Offset", a.Generated),
                      a.Plus,
                      a.Integer(1),
                    ),
                  ),
                  #(
                    a.Atom("line"),
                    a.Infix(
                      a.Variable("Line", a.Generated),
                      a.Plus,
                      a.Integer(1),
                    ),
                  ),
                  #(a.Atom("column"), a.Integer(1)),
                ]),
              ]),
            ],
          ),
          a.CaseClause(
            a.BinaryPattern([
              a.BinaryVariable("Char", [a.Utf8], a.Generated),
              a.BinaryVariable("Rest", [a.Bytes], a.Generated),
            ]),
            [
              a.Match(
                a.VariablePattern("CharLen", a.Generated),
                a.Apply(a.LocalFunction("byte_size"), [
                  a.Apply(a.RemoteFunction("unicode", "characters_to_binary"), [
                    a.ListExpr([a.Variable("Char", a.Generated)]),
                    a.Atom("utf8"),
                  ]),
                ]),
              ),
              a.Apply(a.LocalFunction(reserved.advance_fun_name), [
                a.Variable("Rest", a.Generated),
                a.MapUpdate(a.Variable("Position", a.Generated), [
                  #(
                    a.Atom("offset"),
                    a.Infix(
                      a.Variable("Offset", a.Generated),
                      a.Plus,
                      a.Variable("CharLen", a.Generated),
                    ),
                  ),
                  #(
                    a.Atom("column"),
                    a.Infix(
                      a.Variable("Column", a.Generated),
                      a.Plus,
                      a.Integer(1),
                    ),
                  ),
                ]),
              ]),
            ],
          ),
        ]),
      ],
    ),
  )
}

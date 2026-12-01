import gleam/list
import gleam/string
import glox/abstract_syntax_tree as ast
import glox/parser_combinator as pc
import glox/util.{type Position, Position}

// Main function

pub fn parse(str: String) -> pc.Parsed(ast.Program) {
  pc.new_state(str)
  |> parse_program()()
  |> pc.consumed_to_parsed()
}

// Helper functions

/// Matches a whitespace character.
/// 
/// Whitespace in this function is the set of characters stripped from a string by the gleam/string `string.trim` function.  
fn whitespace() -> pc.Parser(String) {
  pc.satisfy(fn(character) {
    case character {
      " " -> True
      "\u{000A}" -> True
      // Line feed
      "\u{000B}" -> True
      // Vertical tabulation
      "\u{000C}" -> True
      // Form feed
      "\u{000D}" -> True
      // Carriage return
      "\u{0085}" -> True
      // Next line
      "\u{2028}" -> True
      // Line separator
      "\u{2029}" -> True
      // Paragraph separator
      _ -> False
    }
  })
}

fn discard_trailing_whitespace(parser: pc.Parser(a)) -> pc.Parser(a) {
  use value <- pc.sequence(parser)
  use _ <- pc.sequence(pc.many(whitespace()))
  pc.return(value)
}

fn character_without_trailing_whitespace(
  character: String,
) -> pc.Parser(String) {
  discard_trailing_whitespace(pc.char(character))
}

fn string_without_trailing_whitespace(str: String) -> pc.Parser(String) {
  discard_trailing_whitespace(pc.string(str))
}

// AST Parsing functions

fn parse_token(
  token_string: String,
  constructor_function: fn(Position) -> a,
) -> pc.Parser(a) {
  {
    use current_position <- pc.sequence(pc.get_position())
    pc.parse_as(
      string_without_trailing_whitespace(token_string),
      constructor_function(current_position),
    )
  }
  |> pc.label(token_string)
}

fn parse_indentifier() -> pc.Parser(ast.Identifier) {
  use position <- pc.sequence(pc.get_position())
  use identifier_name <- pc.sequence(pc.label(
    discard_trailing_whitespace(pc.many1(pc.choice(pc.letter(), pc.char("_")))),
    "identifier",
  ))
  pc.return(ast.Identifier(
    ast.IdentifierName(string.concat(identifier_name)),
    position,
  ))
}

fn parse_grouping() -> pc.Parser(ast.Expr) {
  {
    use _ <- pc.sequence(character_without_trailing_whitespace("("))
    use result <- pc.sequence(parse_expr())
    use _ <- pc.sequence(character_without_trailing_whitespace(")"))
    pc.return(ast.Grouping(result))
    // use result <- pc.sequence(pc.bracket(character_without_trailing_whitespace("("), parse_expr(), pc.char(")")))
    // pc.return(ast.Grouping(result))
  }
  |> pc.label("a Grouping")
}

fn parse_literal_string() -> pc.Parser(ast.Expr) {
  {
    use current_position <- pc.sequence(pc.get_position())
    use _ <- pc.sequence(pc.char("\""))
    use str <- pc.sequence(pc.string_until("\""))
    use _ <- pc.sequence(character_without_trailing_whitespace("\""))
    pc.return(ast.LiteralString(str, current_position))
  }
  |> pc.label("a String")
}

fn parse_literal_number() -> pc.Parser(ast.Expr) {
  {
    use current_position <- pc.sequence(pc.get_position())
    use num <- pc.sequence(discard_trailing_whitespace(pc.number()))
    pc.return(ast.LiteralNumber(num, current_position))
  }
  |> pc.label("a Number")
}

fn parse_literal_bool() -> pc.Parser(ast.Expr) {
  {
    pc.choice(
      parse_token("true", ast.LiteralBool(True, _)),
      parse_token("false", ast.LiteralBool(False, _)),
    )
  }
  |> pc.label("a Boolean")
}

fn parse_variable() -> pc.Parser(ast.Expr) {
  {
    use identifier_to_wrap <- pc.sequence(parse_indentifier())
    pc.return(ast.Variable(identifier_to_wrap))
  }
  |> pc.label("a Variable")
}

fn parse_expr() -> pc.Parser(ast.Expr) {
  { parse_assignment() }
  |> pc.label("an Expression")
}

fn parse_primary() -> pc.Parser(ast.Expr) {
  {
    pc.choice_list([
      parse_literal_number(),
      parse_literal_string(),
      parse_literal_bool(),
      parse_token("Nil", ast.LoxNil),
      parse_grouping(),
      parse_variable(),
    ])
  }
  |> pc.label("a Primary Expression")
}

fn parse_unary_operator() -> pc.Parser(ast.UnaryOperator) {
  pc.choice(parse_token("-", ast.NUMNEGATE), parse_token("!", ast.BOOLNEGATE))
}

fn parse_unary() -> pc.Parser(ast.Expr) {
  pc.choice(
    {
      use token <- pc.sequence(parse_unary_operator())
      use right <- pc.sequence(parse_unary())
      pc.return(ast.Unary(token, right))
    },
    parse_primary(),
  )
}

fn parse_factor_token() -> pc.Parser(ast.BinaryOperator) {
  pc.choice(parse_token("/", ast.DIVIDE), parse_token("*", ast.TIMES))
}

fn parse_factor() -> pc.Parser(ast.Expr) {
  parse_binary(parse_unary(), parse_factor_token())
}

fn parse_term_token() -> pc.Parser(ast.BinaryOperator) {
  pc.choice(parse_token("-", ast.MINUS), parse_token("+", ast.PLUS))
}

fn parse_term() -> pc.Parser(ast.Expr) {
  parse_binary(parse_factor(), parse_term_token())
}

fn parse_comparator_token() -> pc.Parser(ast.BinaryOperator) {
  pc.choice_list([
    pc.try(parse_token(">=", ast.GREATEREQUAL)),
    parse_token(">", ast.GREATER),
    pc.try(parse_token("<=", ast.LESSEQUAL)),
    parse_token("<", ast.LESS),
  ])
}

fn parse_comparison() -> pc.Parser(ast.Expr) {
  parse_binary(parse_term(), parse_comparator_token())
}

fn parse_equality_token() -> pc.Parser(ast.BinaryOperator) {
  pc.choice(parse_token("==", ast.EQUAL), parse_token("!=", ast.NOTEQUAL))
}

fn parse_equality() -> pc.Parser(ast.Expr) {
  parse_binary(parse_comparison(), parse_equality_token())
}

fn parse_binary(
  argument_parser: pc.Parser(ast.Expr),
  token_parser: pc.Parser(ast.BinaryOperator),
) -> pc.Parser(ast.Expr) {
  use left <- pc.sequence(argument_parser)
  use token_and_right_pairs <- pc.sequence(
    pc.many({
      use token <- pc.sequence(token_parser)
      use right <- pc.sequence(argument_parser)
      pc.return(#(token, right))
    }),
  )
  let tree =
    list.fold(token_and_right_pairs, left, fn(acc, item) {
      ast.Binary(acc, item.0, item.1)
    })
  pc.return(tree)
}

fn parse_logical_and() -> pc.Parser(ast.Expr) {
  parse_logical(parse_equality(), parse_token("and", ast.LOGICALAND))
}

fn parse_logical_or() -> pc.Parser(ast.Expr) {
  parse_logical(parse_logical_and(), parse_token("or", ast.LOGICALOR))
}

fn parse_logical(
  argument_parser: pc.Parser(ast.Expr),
  token_parser: pc.Parser(ast.LogicalOperator),
) -> pc.Parser(ast.Expr) {
  use left <- pc.sequence(argument_parser)
  use token_and_right_pairs <- pc.sequence(
    pc.many({
      use token <- pc.sequence(token_parser)
      use right <- pc.sequence(argument_parser)
      pc.return(#(token, right))
    }),
  )
  let tree =
    list.fold(token_and_right_pairs, left, fn(acc, item) {
      ast.Logical(acc, item.0, item.1)
    })
  pc.return(tree)
}

fn parse_assignment() -> pc.Parser(ast.Expr) {
  pc.choice(
    pc.try({
      use identifier <- pc.sequence(parse_indentifier())
      use _ <- pc.sequence(character_without_trailing_whitespace("="))
      use expression <- pc.sequence(parse_assignment())
      pc.return(ast.Assignment(identifier, expression))
    }),
    parse_logical_or(),
  )
}

fn parse_print_statement() -> pc.Parser(ast.Declaration) {
  {
    use _ <- pc.sequence(pc.try(string_without_trailing_whitespace("print ")))
    use expression <- pc.sequence(parse_expr())
    use _ <- pc.sequence(character_without_trailing_whitespace(";"))
    pc.return(ast.PrintStatement(expression))
  }
  |> pc.label("a Print Statement")
}

fn parse_expression_statement() -> pc.Parser(ast.Declaration) {
  {
    use expression <- pc.sequence(parse_expr())
    use _ <- pc.sequence(character_without_trailing_whitespace(";"))
    pc.return(ast.ExpressionStatement(expression))
  }
  |> pc.label("an Expression Statement")
}

fn parse_if_statement() -> pc.Parser(ast.Declaration) {
  {
    use _ <- pc.sequence(pc.try(string_without_trailing_whitespace("if")))
    use _ <- pc.sequence(character_without_trailing_whitespace("("))
    use condition <- pc.sequence(parse_expr())
    use _ <- pc.sequence(character_without_trailing_whitespace(")"))
    use if_branch <- pc.sequence(parse_statement())
    use else_branch <- pc.sequence(
      pc.once_or_none({
        use _ <- pc.sequence(string_without_trailing_whitespace("else "))
        parse_statement()
      }),
    )
    pc.return(ast.IfStatement(condition:, if_branch:, else_branch:))
  }
  |> pc.label("an If Statement")
}

fn parse_while_statement() -> pc.Parser(ast.Declaration) {
  {
    use _ <- pc.sequence(pc.try(string_without_trailing_whitespace("while")))
    use _ <- pc.sequence(character_without_trailing_whitespace("("))
    use condition <- pc.sequence(parse_expr())
    use _ <- pc.sequence(character_without_trailing_whitespace(")"))
    use body <- pc.sequence(parse_statement())
    pc.return(ast.WhileStatement(condition:, body:))
  }
  |> pc.label("a While Loop")
}

fn parse_for_statement() -> pc.Parser(ast.Declaration) {
  {
    use _ <- pc.sequence(pc.try(string_without_trailing_whitespace("for")))
    use _ <- pc.sequence(character_without_trailing_whitespace("("))
    use initializer <- pc.sequence(parse_variable_declaration())
    use condition <- pc.sequence(parse_expr())
    use _ <- pc.sequence(string_without_trailing_whitespace(";"))
    use increment <- pc.sequence(parse_expr())
    use _ <- pc.sequence(string_without_trailing_whitespace(")"))
    use body <- pc.sequence(parse_statement())
    pc.return(
      ast.Block(statement_list: [
        initializer,
        ast.WhileStatement(
          condition: condition,
          body: ast.Block(statement_list: [
            body,
            ast.ExpressionStatement(increment),
          ]),
        ),
      ]),
    )
  }
}

fn parse_block() -> pc.Parser(ast.Declaration) {
  {
    use _ <- pc.sequence(character_without_trailing_whitespace("{"))
    use statements <- pc.sequence(pc.many(parse_declaration()))
    use _ <- pc.sequence(character_without_trailing_whitespace("}"))
    pc.return(ast.Block(statements))
  }
  |> pc.label("a Block")
}

fn parse_statement() -> pc.Parser(ast.Declaration) {
  pc.choice_list([
    parse_print_statement(),
    parse_if_statement(),
    parse_while_statement(),
    parse_for_statement(),
    parse_expression_statement(),
    parse_block(),
  ])
  |> pc.label("a Statement")
}

fn parse_variable_declaration() -> pc.Parser(ast.Declaration) {
  {
    use _ <- pc.sequence(pc.try(string_without_trailing_whitespace("var ")))
    use identifier <- pc.sequence(parse_indentifier())
    use value_to_assign <- pc.sequence(
      pc.once_or_none({
        use _ <- pc.sequence(character_without_trailing_whitespace("="))
        parse_expr()
      }),
    )
    use current_position <- pc.sequence(pc.get_position())
    let value_to_assign = {
      case value_to_assign {
        Error(Nil) -> ast.LoxNil(current_position)
        Ok(other) -> other
      }
    }
    use _ <- pc.sequence(character_without_trailing_whitespace(";"))
    pc.return(ast.VariableDeclaration(identifier, value_to_assign))
  }
  |> pc.label("a Variable Declaration")
}

fn parse_declaration() -> pc.Parser(ast.Declaration) {
  pc.choice(parse_variable_declaration(), parse_statement())
  |> pc.label("a Declaration")
}

fn parse_program() -> pc.Parser(ast.Program) {
  // Discard whitespace at beginning of file
  use _ <- pc.sequence(pc.many(whitespace()))
  use program <- pc.sequence(pc.many(parse_declaration()))
  use _ <- pc.sequence(pc.eof())
  pc.return(program)
}

use std::{collections::HashMap, io::{self, Write}, iter::Peekable, slice::Iter};

#[derive(Debug, Clone)]
struct Token<'a> {
    token_type: TokenType,
    lexeme: &'a str,
    start: usize,
}

impl<'a> Token<'a> {
    fn new(token_type: TokenType, lexeme: &'a str, start: usize) -> Self {
        Token{token_type, lexeme, start}
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone)]
enum TokenType {
    Plus,
    Minus,
    Mul,
    Div,
    Number,
    Error(&'static str),
}

impl TokenType {
    fn as_str(&self) -> &str {
        match self {
            TokenType::Plus => "+",
            TokenType::Minus => "-",
            TokenType::Mul => "*",
            TokenType::Div => "/",
            TokenType::Number => "number",
            TokenType::Error(_) => "error",
        }
    }
}

struct Lexer<'a> {
    start: usize,
    current: usize,
    source: &'a str,
}

impl<'a> Lexer<'a> {
    fn new(source: &'a str) -> Self {
        Lexer {
            start: 0,
            current: 0,
            source,
        }
    }

    fn advance(&mut self) -> Option<char> {
        if self.current >= self.source.len() {
            return None;
        }
        let ch = self.source[self.current..].chars().next();
        self.current += 1;
        ch
    }

    fn scan_number(&mut self) -> Option<Token<'a>> {
        // check if the current character is a number or not
        // if it is not a number meaning the self.current is at the position of the new token
        // we can simply return the token
        // if it is numeric then we continue to iterate
        while self.current < self.source.len() && let Some(ch) = self.source.chars().nth(self.current) {
            if ch.is_numeric() {
                self.advance();
            } else {
                break;
            }
        }

        Some(self.create_token(TokenType::Number))
    }

    fn create_token(&self, token_type: TokenType) -> Token<'a> {
        Token::new(token_type, &self.source[self.start..self.current], self.start)
    }

    fn skip_whitespace(&mut self) {
        while self.current < self.source.len() && let Some(ch) = self.source.chars().nth(self.current) {
            if ch.is_whitespace() {
                self.advance();
            } else {
                break;
            }
        }
    }

    fn scan_token(&mut self) -> Option<Token<'a>> {
        // here we are going to assume ascii input
        self.skip_whitespace();
        self.start = self.current;
        let ch = self.advance();
        match ch {
            Some(ch) => {
                match ch {
                    '+' => return Some(self.create_token(TokenType::Plus)),
                    '-' => return Some(self.create_token(TokenType::Minus)),
                    '*' => return Some(self.create_token(TokenType::Mul)),
                    '/' => return Some(self.create_token(TokenType::Div)),
                    _ => {
                        // we are only going to support numbers
                        if ch.is_numeric() {
                            return self.scan_number();
                        } else {
                            // we have some error
                            return Some(Token::new(TokenType::Error("Unsupported character"), "", self.start));
                        }
                    },
                }
            },
            None => None,
        }
    }

    fn scan_tokens(&mut self) -> Vec<Token<'a>> {
        let mut token_list = Vec::new();
        while let Some(token) = self.scan_token() {
            token_list.push(token);
        }
        token_list
    }
}


#[derive(Debug)]
enum Expression {
    Number(u64),
    BinaryExpression{
        left: Box<Expression>,
        operator: TokenType,
        right: Box<Expression>,
    }
}

impl Expression {
    fn print(&self, prefix: String, is_last: bool) {
        let connector = if is_last { "└──" } else { "├──" };

        match self {
            Expression::Number(value) => {
                println!("{}{} Number({})", prefix, connector, value);
            }

            Expression::BinaryExpression { left, operator, right } => {
                println!("{}{} Binary({})", prefix, connector, operator.as_str());

                let new_prefix = if is_last {
                    format!("{}    ", prefix)
                } else {
                    format!("{}│   ", prefix)
                };

                left.print(new_prefix.clone(), false);
                right.print(new_prefix, true);
            }
        }
    }
}

enum ParseError<'a> {
    UnexpectedToken(Token<'a>),
    UnsupportedCharacter{token: Token<'a>, message: &'static str},
    UnexpectedEof,
    MissingNud(Token<'a>),
    MissingLed(Token<'a>),
    InvalidNumber(Token<'a>),
}

type NudFn<'a> = fn(&mut Parser<'a>, token: &'a Token<'a>) -> Result<Expression, ParseError<'a>>;
type LedFn<'a> = fn(&mut Parser<'a>, left: Expression, op_token: &'a Token<'a>) -> Result<Expression, ParseError<'a>>;

struct ParseRule<'a> {
    nud: Option<NudFn<'a>>,
    led: Option<LedFn<'a>>,
    prec: usize,
}

struct Parser<'a> {
    token_iter: Peekable<Iter<'a, Token<'a>>>,
    parse_rules: HashMap<TokenType, ParseRule<'a>>,
}

impl<'a> Parser<'a> {
    fn new(tokens: &'a Vec<Token<'a>>) -> Self {
        let mut parse_rules = HashMap::<TokenType, ParseRule<'a>>::new();
        parse_rules.insert(TokenType::Number, ParseRule { nud: Some(Self::number_nud), led: None, prec: 0 });
        parse_rules.insert(TokenType::Plus, ParseRule { nud: None, led: Some(Self::binary_expression_led), prec: 10 });
        parse_rules.insert(TokenType::Minus, ParseRule { nud: None, led: Some(Self::binary_expression_led), prec: 10 });
        parse_rules.insert(TokenType::Mul, ParseRule { nud: None, led: Some(Self::binary_expression_led), prec: 20 });
        parse_rules.insert(TokenType::Div, ParseRule { nud: None, led: Some(Self::binary_expression_led), prec: 20 });
        Parser {
            token_iter: tokens.iter().peekable(),    
            parse_rules,
        }
    }

    fn parse_expression(&mut self, rbp: usize) -> Result<Expression, ParseError<'a>> {
        let token = self.token_iter.next().ok_or(ParseError::UnexpectedEof)?;
        if let TokenType::Error(error) = token.token_type {
            return Err(ParseError::UnsupportedCharacter { token: token.clone(), message: error });
        }
        let nud = self.parse_rules.get(&token.token_type).ok_or(ParseError::UnexpectedToken(token.clone()))?.nud.ok_or(ParseError::MissingNud(token.clone()))?;
        let mut left = nud(self, token)?;
        
        loop {
            // we check for the next token
            if let Some(next_token) = self.token_iter.peek() {
                // we do the processing here
                let next_rule = self.parse_rules.get(&next_token.token_type).ok_or(ParseError::UnexpectedToken((*next_token).clone()))?;
                if rbp >= next_rule.prec { break; }
                let op_token = self.token_iter.next().ok_or(ParseError::UnexpectedEof)?;
                let led = next_rule.led.ok_or(ParseError::MissingLed(op_token.clone()))?;
                left = led(self, left, op_token)?;
            } else {
                break;
            }
        }

        Ok(left)
    }

    fn number_nud(&mut self, token: &'a Token<'a>) -> Result<Expression, ParseError<'a>> {
        match token.lexeme.parse::<u64>() {
            Ok(value) => Ok(Expression::Number(value)),
            Err(_) => Err(ParseError::InvalidNumber(token.clone())),
        }
    }

    fn binary_expression_led(&mut self, left: Expression, op_token: &'a Token<'a>) -> Result<Expression, ParseError<'a>> {
        let rule = self.parse_rules.get(&op_token.token_type).ok_or(ParseError::UnexpectedToken(op_token.clone()))?;
        let rbp = rule.prec;
        let right = self.parse_expression(rbp)?;
        Ok(Expression::BinaryExpression { left: Box::new(left), operator: op_token.token_type.clone(), right: Box::new(right) })
    }
}

fn main() {
    let mut running = true;
    let mut user_input = String::new();
    
    while running {
        print!(">> ");
        io::stdout().flush().expect("Error flushing data to stdout");
        // we need to read the user's input
        io::stdin().read_line(&mut user_input).expect("Error in reading from stdin");
        
        match user_input.trim() {
            ".exit" => {
                running = false;
                continue
            }
            _ => {
                let mut lexer = Lexer::new(user_input.trim());
                let token_list = lexer.scan_tokens();
                //token_list.iter().for_each(|e| println!("{:?}", e));
                let mut parser = Parser::new(&token_list);
                let ast = parser.parse_expression(0);
                match ast {
                    Ok(ast) => {
                        println!("AST: ");
                        ast.print(String::new(), true);
                    },
                    Err(err) => match err {
                        ParseError::UnexpectedToken(token) => {println!("Unexpected token: {}", token.lexeme)},
                        ParseError::UnexpectedEof => {},
                        ParseError::MissingNud(token) => {println!("Missing nud: {}", token.lexeme)},
                        ParseError::MissingLed(token) => {println!("Missing Led: {}", token.lexeme)},
                        ParseError::InvalidNumber(token) => {println!("Invalid number: {}", token.lexeme)},
                        ParseError::UnsupportedCharacter { token, message } => {println!("{}: {}", message, token.lexeme)},
                    } 
                };
            },
        }

        user_input.truncate(0);
    }
}


#[cfg(test)]
mod tests {
    use super::*;

    fn lex<'a>(input: &'a str) -> Vec<Token<'a>> {
        let mut lexer = Lexer::new(input);
        lexer.scan_tokens()
    }

    fn assert_token(token: &Token, token_type: TokenType, lexeme: &str, start: usize) {
        match (&token.token_type, &token_type) {
            (TokenType::Error(a), TokenType::Error(b)) => assert_eq!(a, b),
            _ => assert!(std::mem::discriminant(&token.token_type) == std::mem::discriminant(&token_type)),
        }
        assert_eq!(token.lexeme, lexeme);
        assert_eq!(token.start, start);
    }

    // -------------------------
    // BASIC OPERATOR TESTS
    // -------------------------

    #[test]
    fn single_operators() {
        let tokens = lex("+-*/");

        assert_token(&tokens[0], TokenType::Plus, "+", 0);
        assert_token(&tokens[1], TokenType::Minus, "-", 1);
        assert_token(&tokens[2], TokenType::Mul, "*", 2);
        assert_token(&tokens[3], TokenType::Div, "/", 3);
    }

    #[test]
    fn operators_with_spacing() {
        let tokens = lex("+ - * /");

        // NOTE: your lexer does NOT skip whitespace → should produce errors
        assert_token(&tokens[0], TokenType::Plus, "+", 0);
        assert_token(&tokens[1], TokenType::Minus, "-", 2);
        assert_token(&tokens[2], TokenType::Mul, "*", 4);
        assert_token(&tokens[3], TokenType::Div, "/", 6);
    }

    // -------------------------
    // NUMBER TESTS
    // -------------------------

    #[test]
    fn single_digit_number() {
        let tokens = lex("7");

        assert_token(&tokens[0], TokenType::Number, "7", 0);
    }

    #[test]
    fn multi_digit_number() {
        let tokens = lex("12345");

        assert_token(&tokens[0], TokenType::Number, "12345", 0);
    }

    #[test]
    fn multiple_numbers() {
        let tokens = lex("12 34");
                
        // whitespace not handled → expect error between
        assert_token(&tokens[0], TokenType::Number, "12", 0);
        assert_token(&tokens[1], TokenType::Number, "34", 3);
    }

    // -------------------------
    // MIXED EXPRESSIONS
    // -------------------------

    #[test]
    fn simple_expression() {
        let tokens = lex("1+2");

        assert_token(&tokens[0], TokenType::Number, "1", 0);
        assert_token(&tokens[1], TokenType::Plus, "+", 1);
        assert_token(&tokens[2], TokenType::Number, "2", 2);
    }

    #[test]
    fn longer_expression() {
        let tokens = lex("12+34*5-6/2");

        assert_token(&tokens[0], TokenType::Number, "12", 0);
        assert_token(&tokens[1], TokenType::Plus, "+", 2);
        assert_token(&tokens[2], TokenType::Number, "34", 3);
        assert_token(&tokens[3], TokenType::Mul, "*", 5);
        assert_token(&tokens[4], TokenType::Number, "5", 6);
        assert_token(&tokens[5], TokenType::Minus, "-", 7);
        assert_token(&tokens[6], TokenType::Number, "6", 8);
        assert_token(&tokens[7], TokenType::Div, "/", 9);
        assert_token(&tokens[8], TokenType::Number, "2", 10);
    }

    // -------------------------
    // ERROR HANDLING
    // -------------------------

    #[test]
    fn invalid_character() {
        let tokens = lex("1a2");

        assert_token(&tokens[0], TokenType::Number, "1", 0);
        assert!(matches!(tokens[1].token_type, TokenType::Error(_)));
        assert_token(&tokens[2], TokenType::Number, "2", 2);
    }

    #[test]
    fn only_invalid() {
        let tokens = lex("@");

        assert!(matches!(tokens[0].token_type, TokenType::Error(_)));
    }

    // -------------------------
    // EDGE CASES
    // -------------------------

    #[test]
    fn empty_input() {
        let tokens = lex("");

        assert_eq!(tokens.len(), 0);
    }

    #[test]
    fn only_whitespace() {
        let tokens = lex("   ");

        // all should be errors (since whitespace not skipped)
        for token in tokens.iter().take(tokens.len() - 1) {
            assert!(matches!(token.token_type, TokenType::Error(_)));
        }
    }

    #[test]
    fn number_followed_by_operator() {
        let tokens = lex("99+");

        assert_token(&tokens[0], TokenType::Number, "99", 0);
        assert_token(&tokens[1], TokenType::Plus, "+", 2);
    }

    #[test]
    fn operator_followed_by_number() {
        let tokens = lex("+99");

        assert_token(&tokens[0], TokenType::Plus, "+", 0);
        assert_token(&tokens[1], TokenType::Number, "99", 1);
    }

    // -------------------------
    // EOF VALIDATION
    // -------------------------

    #[test]
    fn always_ends_with_eof() {
        let inputs = vec!["", "1", "+", "123+456"];

        for input in inputs {
            let tokens = lex(input);
        }
    }
}
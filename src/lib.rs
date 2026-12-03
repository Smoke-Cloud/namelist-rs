pub mod namelists;
pub mod tokenizer;
use namelists::parse_namelist;
use std::{collections::HashMap, fmt::Display, io::Read, slice::Iter};
use tokenizer::{LocatedToken, NmlParseError, Span, Token, TokenIter, TokenizerError};

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NamelistFile {
    pub namelists: Vec<Namelist>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Namelist {
    Actual { tokens: Vec<LocatedToken> },
    Other { tokens: Vec<LocatedToken> },
}

impl Namelist {
    pub fn tokens(&self) -> &[LocatedToken] {
        match self {
            Self::Actual { tokens } => tokens,
            Self::Other { tokens } => tokens,
        }
    }
    pub fn tokens_mut(&mut self) -> &mut Vec<LocatedToken> {
        match self {
            Self::Actual { tokens } => tokens,
            Self::Other { tokens } => tokens,
        }
    }
    pub fn into_tokens(self) -> Vec<LocatedToken> {
        match self {
            Self::Actual { tokens } => tokens,
            Self::Other { tokens } => tokens,
        }
    }
    pub fn append_token(&mut self, token: Token) {
        let located = LocatedToken { span: None, token };
        let tokens = match self {
            Self::Actual { tokens } => tokens,
            Self::Other { tokens } => tokens,
        };
        if tokens.last().map(|l| &l.token) == Some(&Token::RightSlash) {
            tokens.insert(tokens.len() - 1, located);
        } else {
            tokens.push(located);
        }
    }

    /// Returns true if successfull.
    pub fn remove_parameter(&mut self, parameter_name: &str) -> bool {
        // TODO: This consumes a comma and whitespace after the parameter, but not before
        if let Some((start, mut length)) = self.find_parameter(parameter_name) {
            for next_token in self.tokens().iter().skip(start + length) {
                match next_token.token() {
                    Token::Comma | Token::Whitespace(_) => length += 1,
                    _ => break,
                }
            }
            let tokens = self.tokens_mut();
            tokens.drain(start..(start + length));
            true
        } else {
            false
        }
    }

    pub fn find_parameter(&self, parameter_name: &str) -> Option<(usize, usize)> {
        let tokens = match self {
            Self::Actual { tokens } => tokens,
            Self::Other { tokens } => tokens,
        };
        let mut iter = tokens.iter().enumerate();
        while let Some((i, located_token)) = iter.next() {
            if located_token.token() == &Token::Identifier(parameter_name.to_string()) {
                let start = i;
                let mut length = 1;
                // Take any whitespace.
                for (_, located_token) in iter.by_ref() {
                    let token = located_token.token();
                    if token.is_whitespace() || token.is_comment() || matches!(token, Token::Equals)
                    {
                        length += 1;
                        continue;
                    } else {
                        break;
                    }
                }
                // TODO: this is incorrect as params might have multiple values.
                length += 1;
                return Some((start, length));
            }
        }
        None
    }

    pub fn find_group(&self) -> Option<&str> {
        let find_index = self
            .tokens()
            .iter()
            .position(|c| matches!(c.token, Token::Ampersand))?;
        let t = self.tokens().get(find_index + 1)?;
        match t.token() {
            Token::Identifier(s) => Some(s),
            _ => None,
        }
    }
}

impl Display for Namelist {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for token in self.tokens() {
            write!(f, "{token}")?;
        }
        Ok(())
    }
}

pub struct NmlParser<R: Read> {
    tokenizer: TokenIter<R>,
    state: ParserState,
    next_namelist: Vec<LocatedToken>,
}

impl<R: Read> NmlParser<R> {
    pub fn new(input: R) -> Self {
        NmlParser {
            tokenizer: TokenIter::new(input),
            state: ParserState::Start,
            next_namelist: Vec::new(),
        }
    }
}

#[derive(Copy, Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum ParserState {
    Start,
    InNamelist,
}

impl<R: Read> Iterator for NmlParser<R> {
    type Item = Result<Namelist, TokenizerError>;

    fn next(&mut self) -> Option<Self::Item> {
        let tokens = loop {
            let token = match self.tokenizer.next() {
                Some(Ok(token)) => token,
                Some(Err(err)) => {
                    return Some(Err(err));
                }
                None => {
                    if !self.next_namelist.is_empty() {
                        let tokens = std::mem::take(&mut self.next_namelist);
                        break Some(tokens);
                    } else {
                        break None;
                    }
                }
            };
            match self.state {
                ParserState::Start => {
                    if token.token == Token::Ampersand {
                        let tokens = std::mem::take(&mut self.next_namelist);
                        self.next_namelist.push(token);
                        self.state = ParserState::InNamelist;
                        if !tokens.is_empty() {
                            break Some(tokens);
                        }
                    } else {
                        self.next_namelist.push(token);
                    }
                }
                ParserState::InNamelist => {
                    if token.token == Token::Ampersand {
                        self.state = ParserState::Start;
                        let tokens = std::mem::take(&mut self.next_namelist);
                        self.next_namelist.push(token);
                        break Some(tokens);
                    } else if token.token == Token::RightSlash {
                        self.next_namelist.push(token);
                        self.state = ParserState::Start;
                        let tokens = std::mem::take(&mut self.next_namelist);
                        break Some(tokens);
                    } else {
                        self.next_namelist.push(token);
                    }
                }
            }
        }?;
        parse_namelist(tokens).map(Ok)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ParsedNamelist {
    pub group: String,
    pub span: Option<Span>,
    pub parameters: HashMap<String, ParameterValues>,
}

impl ParsedNamelist {
    pub fn from_namelist(nml: &Namelist) -> Result<ParsedNamelist, NmlParseError> {
        let mut tokens = nml.tokens().iter();
        let first_token = tokens.next().ok_or(NmlParseError::NoTokens)?;
        if first_token.token != Token::Ampersand {
            return Err(NmlParseError::NoAmpersand(first_token.span));
        }

        let (group, group_span) = {
            let gn = tokens.next().ok_or(NmlParseError::NoTokens)?;
            if let Token::Identifier(s) = &gn.token {
                (s.to_string(), gn.span())
            } else {
                return Err(NmlParseError::InvalidGroupName(gn.span));
            }
        };
        let mut parameters: HashMap<String, ParameterValues> = Default::default();
        let mut token_buf: Vec<LocatedToken> = vec![];
        while let Some(pn) = token_buf
            .pop()
            .or_else(|| next_non_ws(&mut tokens).cloned())
        {
            // Take parameter name
            let parameter_name = pn.clone();
            let mut location_tokens: Vec<LocatedToken> = vec![];
            if parameter_name.token == Token::RightSlash {
                break;
            }
            if let Token::Identifier(name) = &parameter_name.token {
                let mut in_location = false;
                loop {
                    let b = token_buf.pop();
                    let located_token = b.as_ref().or_else(|| next_non_ws(&mut tokens));
                    if let Some(token) = located_token {
                        match &token.token {
                            Token::LeftBracket => {
                                in_location = true;
                                location_tokens.push(token.clone());
                            }
                            Token::RightBracket => {
                                in_location = false;
                                location_tokens.push(token.clone());
                            }
                            Token::Equals => {
                                if in_location {
                                    panic!("Found '=' in location");
                                } else {
                                    break;
                                }
                            }
                            t => {
                                if t.is_location_token() {
                                    location_tokens.push(token.clone());
                                } else {
                                    panic!("invalid location token {:?}", t);
                                }
                            }
                        }
                    } else {
                        return Err(NmlParseError::NoEquals(located_token.and_then(|t| t.span)));
                    };
                }
                let mut value_tokens: Vec<LocatedToken> = vec![];
                while let Some(token) = token_buf
                    .pop()
                    .as_ref()
                    .or_else(|| next_non_ws(&mut tokens))
                {
                    if token.token == Token::RightSlash {
                        break;
                    }
                    if token.token == Token::Equals {
                        token_buf.push(token.clone());
                        if let Some(t) = value_tokens.pop() {
                            token_buf.push(t);
                        }
                        break;
                    }
                    value_tokens.push(token.clone());
                }
                parameters.insert(
                    name.to_string(),
                    ParameterValues {
                        span: pn.span,
                        dimensions: location_tokens,
                        values: value_tokens,
                    },
                );
                // loop until we hit equals or right slash
                continue;
            } else {
                return Err(NmlParseError::InvalidParameterName(parameter_name.span));
            }
        }
        Ok(ParsedNamelist {
            group,
            span: group_span,
            parameters,
        })
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ParameterValues {
    pub span: Option<Span>,
    pub dimensions: Vec<LocatedToken>,
    pub values: Vec<LocatedToken>,
}

fn next_non_ws<'a>(tokens: &'a mut Iter<LocatedToken>) -> Option<&'a LocatedToken> {
    loop {
        let token = tokens.next()?;
        match token.token {
            Token::Whitespace(_) | Token::Comma => {
                continue;
            }
            _ => return Some(token),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tokenizer::Span;

    #[test]
    fn single_nml() {
        let input = "&Head val = 2 /";
        let parser = NmlParser::new(std::io::Cursor::new(input));
        let nmls = parser
            .collect::<Result<Vec<Namelist>, _>>()
            .expect("test parse failed");
        let expected = vec![Namelist::Actual {
            tokens: vec![
                LocatedToken {
                    token: Token::Ampersand,
                    span: Some(Span {
                        lo: 0,
                        len: 1,
                        column: 0,
                        line: 0,
                    }),
                },
                LocatedToken {
                    token: Token::Identifier("Head".to_string()),
                    span: Some(Span {
                        lo: 1,
                        len: 4,
                        column: 1,
                        line: 0,
                    }),
                },
                LocatedToken {
                    token: Token::Whitespace(" ".to_string()),
                    span: Some(Span {
                        lo: 5,
                        len: 1,
                        column: 5,
                        line: 0,
                    }),
                },
                LocatedToken {
                    token: Token::Identifier("val".to_string()),
                    span: Some(Span {
                        lo: 6,
                        len: 3,
                        column: 6,
                        line: 0,
                    }),
                },
                LocatedToken {
                    token: Token::Whitespace(" ".to_string()),
                    span: Some(Span {
                        lo: 9,
                        len: 1,
                        column: 9,
                        line: 0,
                    }),
                },
                LocatedToken {
                    token: Token::Equals,
                    span: Some(Span {
                        lo: 10,
                        len: 1,
                        column: 10,
                        line: 0,
                    }),
                },
                LocatedToken {
                    token: Token::Whitespace(" ".to_string()),
                    span: Some(Span {
                        lo: 11,
                        len: 1,
                        column: 11,
                        line: 0,
                    }),
                },
                LocatedToken {
                    token: Token::Number("2".to_string()),
                    span: Some(Span {
                        lo: 12,
                        len: 1,
                        column: 12,
                        line: 0,
                    }),
                },
                LocatedToken {
                    token: Token::Whitespace(" ".to_string()),
                    span: Some(Span {
                        lo: 13,
                        len: 1,
                        column: 13,
                        line: 0,
                    }),
                },
                LocatedToken {
                    token: Token::RightSlash,
                    span: Some(Span {
                        lo: 14,
                        len: 1,
                        column: 14,
                        line: 0,
                    }),
                },
            ],
        }];
        assert_eq!(nmls, expected);
    }
    #[test]
    fn single_nml_append() {
        let input = "&Head val = 2 /";
        let parser = NmlParser::new(std::io::Cursor::new(input));
        let mut nmls = parser
            .collect::<Result<Vec<Namelist>, _>>()
            .expect("test parse failed");
        if let Some(nml) = nmls.last_mut() {
            nml.append_token(Token::Identifier("hello".to_string()))
        }
        let nmls: Vec<Vec<Token>> = nmls
            .into_iter()
            .map(|x| x.tokens().iter().map(|x| x.token.clone()).collect())
            .collect();
        let expected = vec![vec![
            Token::Ampersand,
            Token::Identifier("Head".to_string()),
            Token::Whitespace(" ".to_string()),
            Token::Identifier("val".to_string()),
            Token::Whitespace(" ".to_string()),
            Token::Equals,
            Token::Whitespace(" ".to_string()),
            Token::Number("2".to_string()),
            Token::Whitespace(" ".to_string()),
            Token::Identifier("hello".to_string()),
            Token::RightSlash,
        ]];
        assert_eq!(nmls, expected);
    }

    #[test]
    fn location1() {
        let input = "&Head val(1:3)= 1,2,3 /";
        let parser = NmlParser::new(std::io::Cursor::new(input));
        let mut nmls = parser
            .collect::<Result<Vec<Namelist>, _>>()
            .expect("test parse failed");
        if let Some(nml) = nmls.last_mut() {
            nml.append_token(Token::Identifier("hello".to_string()))
        }
        let nmls: Vec<Vec<Token>> = nmls
            .into_iter()
            .map(|x| x.tokens().iter().map(|x| x.token.clone()).collect())
            .collect();
        let expected = vec![vec![
            Token::Ampersand,
            Token::Identifier("Head".to_string()),
            Token::Whitespace(" ".to_string()),
            Token::Identifier("val".to_string()),
            Token::LeftBracket,
            Token::Number("1".to_string()),
            Token::Colon,
            Token::Number("3".to_string()),
            Token::RightBracket,
            Token::Equals,
            Token::Whitespace(" ".to_string()),
            Token::Number("1".to_string()),
            Token::Comma,
            Token::Number("2".to_string()),
            Token::Comma,
            Token::Number("3".to_string()),
            Token::Whitespace(" ".to_string()),
            Token::Identifier("hello".to_string()),
            Token::RightSlash,
        ]];
        assert_eq!(nmls, expected);
    }

    #[test]
    fn parsenml1() {
        let input = "&Head val= 1,2,3 /";
        let parser = NmlParser::new(std::io::Cursor::new(input));
        let nmls = parser
            .collect::<Result<Vec<Namelist>, _>>()
            .expect("test parse failed");
        for nml in nmls {
            ParsedNamelist::from_namelist(&nml).unwrap();
        }
    }

    #[test]
    fn parsenml2() {
        let input = "&Head val(1:3)= 1,2,3 /";
        let parser = NmlParser::new(std::io::Cursor::new(input));
        let nmls = parser
            .collect::<Result<Vec<Namelist>, _>>()
            .expect("test parse failed");
        for nml in nmls {
            let pnml = ParsedNamelist::from_namelist(&nml).unwrap();
            assert_eq!(pnml.group, "Head");
            let p = pnml.parameters.get("val").unwrap();
            eprintln!("pnml: {pnml:#?}");
            assert_eq!(p.dimensions.len(), 5);
            assert_eq!(
                p.dimensions[0],
                LocatedToken {
                    span: Some(Span {
                        lo: 9,
                        column: 9,
                        line: 0,
                        len: 1
                    }),
                    token: Token::LeftBracket
                }
            );
            assert_eq!(
                p.dimensions[1],
                LocatedToken {
                    span: Some(Span {
                        lo: 10,
                        column: 10,
                        line: 0,
                        len: 1
                    }),
                    token: Token::Number("1".to_string())
                }
            );
            assert_eq!(
                p.dimensions[2],
                LocatedToken {
                    span: Some(Span {
                        lo: 11,
                        column: 11,
                        line: 0,
                        len: 1
                    }),
                    token: Token::Colon
                }
            );
            assert_eq!(
                p.dimensions[3],
                LocatedToken {
                    span: Some(Span {
                        lo: 12,
                        column: 12,
                        line: 0,
                        len: 1
                    }),
                    token: Token::Number("3".to_string())
                }
            );
            assert_eq!(
                p.dimensions[4],
                LocatedToken {
                    span: Some(Span {
                        lo: 13,
                        column: 13,
                        line: 0,
                        len: 1
                    }),
                    token: Token::RightBracket
                }
            );
        }
    }
    #[test]
    fn parsenml3() {
        let input = "&Head val(1:  3)= 1,2,3 /";
        let parser = NmlParser::new(std::io::Cursor::new(input));
        let nmls = parser
            .collect::<Result<Vec<Namelist>, _>>()
            .expect("test parse failed");
        for nml in nmls {
            let pnml = ParsedNamelist::from_namelist(&nml).unwrap();
            assert_eq!(pnml.group, "Head");
            let p = pnml.parameters.get("val").unwrap();
            eprintln!("pnml: {pnml:#?}");
            assert_eq!(p.dimensions.len(), 5);
            assert_eq!(p.dimensions[0].token, Token::LeftBracket);
            assert_eq!(p.dimensions[1].token, Token::Number("1".to_string()));
            assert_eq!(p.dimensions[2].token, Token::Colon);
            assert_eq!(p.dimensions[3].token, Token::Number("3".to_string()));
            assert_eq!(p.dimensions[4].token, Token::RightBracket,);
        }
    }

    #[test]
    fn two_nmls() {
        let input = "&Head val = 2 /\n&DUMP x=2,3,4 /";
        let parser = NmlParser::new(std::io::Cursor::new(input));
        let nmls: Vec<Vec<Token>> = parser
            .map(|nml| {
                let tokens: Result<Vec<Token>, _> =
                    nml.map(|nml| nml.into_tokens().into_iter().map(|x| x.token).collect());
                tokens
            })
            .collect::<Result<Vec<Vec<Token>>, _>>()
            .expect("test parse failed");
        let expected = vec![
            vec![
                Token::Ampersand,
                Token::Identifier("Head".to_string()),
                Token::Whitespace(" ".to_string()),
                Token::Identifier("val".to_string()),
                Token::Whitespace(" ".to_string()),
                Token::Equals,
                Token::Whitespace(" ".to_string()),
                Token::Number("2".to_string()),
                Token::Whitespace(" ".to_string()),
                Token::RightSlash,
            ],
            vec![Token::Comment("\n".to_string())],
            vec![
                Token::Ampersand,
                Token::Identifier("DUMP".to_string()),
                Token::Whitespace(" ".to_string()),
                Token::Identifier("x".to_string()),
                Token::Equals,
                Token::Number("2".to_string()),
                Token::Comma,
                Token::Number("3".to_string()),
                Token::Comma,
                Token::Number("4".to_string()),
                Token::Whitespace(" ".to_string()),
                Token::RightSlash,
            ],
        ];
        assert_eq!(nmls, expected);
    }
}

#![deny(clippy::all)]
#![warn(clippy::pedantic, clippy::nursery)]

use origlang_lexer::token::Token;
use origlang_lexer::Lexer;
use origlang_source_span::{Pointed, SourcePosition};
use std::cell::Cell;

pub struct TokenStream {
    concrete: Vec<Pointed<Token>>,
    /// Position immediately after the source, including trailing whitespace.
    pub last_position: SourcePosition,
    current_index: Cell<usize>,
}

impl TokenStream {
    /// Returns the current token, or `None` at EOF.
    pub fn peek(&self) -> Option<&Pointed<Token>> {
        self.concrete.get(self.current_index.get())
    }

    /// Returns the token after the current one without advancing the stream.
    pub fn peek_next(&self) -> Option<&Pointed<Token>> {
        self.concrete.get(self.current_index.get() + 1)
    }

    pub const fn end_of_file_token(&self) -> Pointed<Token> {
        Pointed {
            data: Token::EndOfFile,
            position: self.last_position,
        }
    }

    /// Advances by one token if the stream has not reached EOF.
    pub fn next(&self) {
        let index = self.current_index.get();
        if index < self.concrete.len() {
            self.current_index.set(index + 1);
        }
    }

    /// パースに失敗するかも知れないものをパースしようと試みる。
    /// 成功したならパースした値
    /// 失敗したならNoneを返しつつ内部インデックスをこの関数を呼び出したときの値に戻す:
    ///   これによってコパーサがどれだけ壊れていたとしても失敗時にもとのインデックスに戻ることが保証される
    /// # Errors
    /// もしfがErrを返したとき、パーサーの位置を戻し、その後fの値を伝播する。
    pub fn parse_fallible<T, E>(&self, f: impl FnOnce() -> Result<T, E>) -> Result<T, E> {
        let old_position = self.current_index.get();
        match f() {
            Ok(t) => Ok(t),
            Err(e) => {
                self.current_index.set(old_position);
                Err(e)
            }
        }
    }
}

impl From<Lexer<'_>> for TokenStream {
    fn from(value: Lexer<'_>) -> Self {
        let mut buf = vec![];

        let eof_position = loop {
            let n = value.next();
            if n.data.is_end() {
                break n.position;
            }

            buf.push(n);
        };

        Self {
            concrete: buf,
            last_position: eof_position,
            current_index: Cell::new(0),
        }
    }
}

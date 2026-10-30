use std::fmt::Formatter;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(u16)]
pub enum SyntaxKind {
    // --- tokens ---
    Ident,
    IntNumber,
    String,

    // keywords
    KwFun,
    KwLet,

    // type keywords
    I32,

    // operator
    Plus,      // +
    Minus,     // -
    Star,      // *
    Slash,     // /
    Eq,        // =
    LParen,    // (
    RParen,    // )
    LBrace,    // {
    RBrace,    // }
    Semicolon, // ;
    Arrow,     // ->
    Comma,     // ,
    Colon,     // :

    // special
    Whitespace,
    Comment,
    ErrorToken,
    Eof,

    // --- nodes ---
    SourceFile,
    Function,
    ParamList,
    Param,
    Block,
    LetStmt,
    ExprStmt,
    BinaryExpr,
    ParenExpr,
    Literal,
    NameRef,     // ident in value
    Name,        // ident in define
    LiteralType, // builtin types such as `i32`, etc.
    ErrorNode,

    /// Placeholder for a node whose kind is backpatched on completion.
    Tombstone,
}

macro_rules! kind_text {
    ($($kind:ident => $text:literal),* $(,)?) => {
        impl SyntaxKind {
            pub const fn text(self) -> &'static str {
                match self {
                    $(SyntaxKind::$kind => $text,)*
                }
            }
        }

        impl std::fmt::Display for SyntaxKind {
            fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
                f.write_str(self.text())
            }
        }
    };
}

kind_text! {
    // --- tokens ---
    Ident      => "<identifier>",
    IntNumber  => "<number>",
    String     => "<string>",

    KwFun      => "`fun`",
    KwLet      => "`let`",

    I32        => "`i32`",

    Plus       => "`+`",
    Minus      => "`-`",
    Star       => "`*`",
    Slash      => "`/`",
    Eq         => "`=`",
    LParen     => "`(`",
    RParen     => "`)`",
    LBrace     => "`{`",
    RBrace     => "`}`",
    Semicolon  => "`;`",
    Arrow      => "`->`",
    Comma      => "`,`",
    Colon      => "`:`",

    Whitespace => "<whitespace>",
    Comment    => "<comment>",
    ErrorToken => "<error token>",
    Eof        => "<eof>",

    // --- nodes ---
    SourceFile  => "<source file>",
    Function    => "<function>",
    ParamList   => "<parameter list>",
    Param       => "<parameter>",
    Block       => "<block>",
    LetStmt     => "<let statement>",
    ExprStmt    => "<expression statement>",
    BinaryExpr  => "<binary expression>",
    ParenExpr   => "<parenthesized expression>",
    Literal     => "<literal>",
    NameRef     => "<name reference>",
    Name        => "<name>",
    LiteralType => "<builtin-type>",
    ErrorNode   => "<error node>",
    Tombstone   => "<tombstone>",
}

impl SyntaxKind {
    pub fn is_trivia(self) -> bool {
        matches!(self, SyntaxKind::Whitespace | SyntaxKind::Comment)
    }

    pub fn from_raw(raw: rowan::SyntaxKind) -> SyntaxKind {
        assert!(raw.0 <= SyntaxKind::Tombstone as u16);
        // SAFETY: The enumeration is #[repr(u16)], and the range has been checked above
        unsafe { std::mem::transmute(raw.0) }
    }

    pub fn to_raw(self) -> rowan::SyntaxKind {
        rowan::SyntaxKind(self as u16)
    }
}

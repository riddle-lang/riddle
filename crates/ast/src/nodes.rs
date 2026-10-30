use crate::AstNode;
use riddle_syntax::{SyntaxKind, SyntaxNode};
use std::path::Iter;

macro_rules! ast_node {
    ($name:ident, $kind:ident) => {
        #[derive(Debug)]
        pub struct $name {
            syntax: SyntaxNode,
        }

        impl AstNode for $name {
            fn cast(node: SyntaxNode) -> Option<Self> {
                (node.kind() == SyntaxKind::$kind).then_some(Self { syntax: node })
            }
            fn syntax(&self) -> &SyntaxNode {
                &self.syntax
            }
        }
    };
}

ast_node!(NodeSourceFile, SourceFile);
impl NodeSourceFile {
    pub fn items(&self) -> impl Iterator<Item = NodeItem> + '_ {
        self.syntax.children().filter_map(NodeItem::cast)
    }
}

ast_node!(NodeName, Name);
impl NodeName {
    fn text(&self) -> String {
        self.syntax.to_string()
    }
}

// ==== Items ====

#[derive(Debug)]
pub enum NodeItem {
    Function(NodeFunc),
}

impl AstNode for NodeItem {
    fn cast(node: SyntaxNode) -> Option<Self> {
        Some(match node.kind() {
            SyntaxKind::Function => Self::Function(NodeFunc::cast(node)?),
            _ => return None,
        })
    }

    fn syntax(&self) -> &SyntaxNode {
        match self {
            NodeItem::Function(f) => f.syntax(),
        }
    }
}

ast_node!(NodeFunc, Function);
impl NodeFunc {
    fn name(&self) -> Option<NodeName> {
        self.child()
    }
}

// ==== Type ====

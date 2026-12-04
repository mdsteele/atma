//! Facilities for parsing assembly code and debugger scripts.

mod ads;
mod asm;
mod atom;
mod attr;
mod error;
mod expr;
mod id;
mod link;
mod lvalue;
mod symbols;

pub use ads::{AdsModuleAst, AdsStmtAst, BreakpointAst};
pub use asm::{
    AsmAssertAst, AsmBinaryAst, AsmCharmapAst, AsmChunkAst, AsmChunkKind,
    AsmCondAst, AsmDataTypeAst, AsmDeclareAst, AsmEnumAst, AsmEnumFieldAst,
    AsmIntDataAst, AsmIntType, AsmInvokeAst, AsmLabelAst, AsmMacroArgAst,
    AsmMacroAst, AsmModuleAst, AsmRelAddrAst, AsmRelType, AsmRepeatAst,
    AsmReserveAst, AsmScopeAst, AsmSetAst, AsmStmtAst, AsmStrDataAst,
    AsmStrType, AsmStructAst, AsmStructFieldAst, AsmUseAst, AsmWithAst,
};
pub use atom::Language;
pub use attr::AttributeAst;
pub use error::{ParseError, ParseResult};
pub use expr::{BinOpAst, ExprAst, ExprAstNode, HereLabelKind, UnOpAst};
pub use id::{CompoundIdAst, IdentifierAst, IdentifierKind};
pub use link::{
    LinkAssertAst, LinkBlockAst, LinkConfigAst, LinkDirectiveAst, LinkEntryAst,
};
pub use lvalue::{
    AssignOpAst, AssignOpKind, DeclarationKind, LValueAst, LValueAstNode,
};
pub use symbols::{SymbolEntry, SymbolTable};

//===========================================================================//

use super::binary::{BinaryIo, Decoder, Encoder};
use super::chunk::ObjChunk;
use super::expr::ObjExpr;
use super::import::ObjImport;
use std::collections::HashMap;
use std::io;
use std::rc::Rc;

//===========================================================================//

/// Represents an object file assembled from a source file.
pub struct ObjFile {
    /// The config flags that this object file was compiled with.
    pub cfg: HashMap<Rc<str>, Rc<str>>,
    /// The section chunks to be linked.
    pub chunks: Vec<ObjChunk>,
    /// External symbols imported by this object file.
    pub imports: Vec<ObjImport>,
    /// Local non-static variables declared in this object file, which are to
    /// evaluated (in order) after all symbols have been resolved, and can then
    /// be used by assertion and patch expressions (or by later variables).
    pub variables: Vec<ObjExpr>,
}

impl BinaryIo for ObjFile {
    fn read_from<R: io::BufRead>(
        decoder: &mut Decoder<R>,
    ) -> io::Result<Self> {
        let cfg = HashMap::<Rc<str>, Rc<str>>::read_from(decoder)?;
        let chunks = Vec::<ObjChunk>::read_from(decoder)?;
        let imports = Vec::<ObjImport>::read_from(decoder)?;
        let variables = Vec::<ObjExpr>::read_from(decoder)?;
        Ok(ObjFile { cfg, chunks, imports, variables })
    }

    fn write_to<W: io::Write>(
        &self,
        encoder: &mut Encoder<W>,
    ) -> io::Result<()> {
        self.cfg.write_to(encoder)?;
        self.chunks.write_to(encoder)?;
        self.imports.write_to(encoder)?;
        self.variables.write_to(encoder)?;
        Ok(())
    }
}

//===========================================================================//

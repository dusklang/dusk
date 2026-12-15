use std::{collections::HashMap, ffi::CStr};

use crate::{backend::{CodeBlob, CodeBlobExt, Indirection}, index_vec::IndexVec, linker::dex::DexExe, mir};

define_index_type!(pub struct DynLibId = u32;);
define_index_type!(pub struct ImportedSymbolId = u32;);
define_index_type!(pub struct FixupLocationId = u32;);
define_index_type!(pub struct ExeFuncId = u32;);

pub struct Fixup {
    pub offset: usize,
    pub id: FixupLocationId,
}

#[derive(Default)]
pub struct ExeCodeLayout {
    func_offsets: IndexVec<ExeFuncId, usize>,
    len: usize,
}

impl ExeCodeLayout {
    pub fn len(&self) -> usize { self.len }

    pub fn is_empty(&self) -> bool { self.len == 0 }

    pub fn func_offset(&self, index: ExeFuncId) -> usize {
        self.func_offsets[index]
    }
}

#[derive(Default)]
pub struct ExeCode {
    mir_func_map: HashMap<mir::FuncId, ExeFuncId>,
    func_blobs: IndexVec<ExeFuncId, Option<Box<dyn CodeBlob>>>,
}

impl ExeCode {
    pub fn register_func(&mut self, func: mir::FuncId) -> ExeFuncId {
        *self.mir_func_map.entry(func).or_insert_with(|| {
            self.func_blobs.push(None)
        })
    }

    pub fn add_func_code(&mut self, func: ExeFuncId, blob: Box<dyn CodeBlob>) {
        assert!(self.func_blobs[func].is_none(), "func {:?} already has code", func);
        self.func_blobs[func] = Some(blob);
    }

    pub fn get_blob(&self, index: ExeFuncId) -> Option<&dyn CodeBlob> {
        self.func_blobs[index].as_deref()
    }

    pub fn get_blob_mut(&mut self, index: ExeFuncId) -> Option<&mut dyn CodeBlob> {
        self.func_blobs[index].as_deref_mut().map(|blob| blob as &mut dyn CodeBlob)
    }

    pub fn perform_layout(&self) -> ExeCodeLayout {
        let mut layout = ExeCodeLayout::default();

        for (func, blob) in self.func_blobs.iter_enumerated() {
            let blob = blob.as_deref().expect("All functions must have code blocks before performing layout");
            let offset = layout.len;
            layout.len += blob.len();
            layout.func_offsets.push_at(func, offset);
        }

        layout
    }

    pub fn perform_fixups(&mut self, layout: &ExeCodeLayout, code_addr: usize, mut get_fixup_addr: impl FnMut(FixupLocationId) -> (usize, Indirection)) -> Vec<u8> {
        let mut code = Vec::new();
        for (blob, &offset) in self.func_blobs.iter_mut().zip(&layout.func_offsets) {
            let blob = blob.as_deref_mut().expect("All functions must have code blocks before performing fixups");
            assert_eq!(offset, code.len());
            let code_addr = code_addr + code.len();
            let blob_code = blob.perform_fixups(code_addr, &mut get_fixup_addr);
            code.extend(blob_code);
        }

        code
    }
}

pub trait Exe {
    fn import_dynamic_library(&mut self, name: &str) -> DynLibId;

    fn import_symbol(&mut self, dyn_lib: DynLibId, name: String) -> ImportedSymbolId;

    fn use_imported_symbol(&mut self, symbol: ImportedSymbolId) -> FixupLocationId;

    fn use_dusk_func(&mut self, func: ExeFuncId) -> FixupLocationId;

    // TODO: as a performance optimization, perhaps we should have separate methods to intern and use C strings?
    fn use_cstring(&mut self, string: &CStr) -> FixupLocationId;

    fn register_func(&mut self, func: mir::FuncId) -> ExeFuncId;

    // TODO: CodeBlob is not usable for Dex files. I should think of a better interface.
    fn add_func_code(&mut self, func: ExeFuncId, blob: Box<dyn CodeBlob>);

    // Platform or runtime-specific extensions (a bit hacky, but also kind of unavoidable I think)
    fn as_objc_exe(&mut self) -> Option<&mut dyn ObjCExe> { None }
    fn as_dex_exe(&mut self) -> Option<&mut DexExe> { None }
}

/// Implemented by an executable format that supports Objective-C interop. In theory, we could support Objective-C interop on any platform or executable format.
/// In practice, this is synonymous with Mach-O.
pub trait ObjCExe: Exe {
    fn import_framework(&mut self, name: &str) -> DynLibId;
    fn use_constant_nsstring(&mut self, string: &CStr) -> FixupLocationId;
    fn use_objc_selector(&mut self, name: &CStr) -> FixupLocationId;
}

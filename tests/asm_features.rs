use atma::obj::ObjFile;
use std::collections::HashMap;
use std::rc::Rc;

//===========================================================================//

fn assemble(source: &str) -> ObjFile {
    let asm_path = Rc::<str>::from("input");
    let asm_source = Rc::<str>::from(source);
    let mut cache = atma::error::StrSrcCache::new();
    cache.add_source(asm_path.clone(), asm_source.clone());
    let cfg = HashMap::new();
    atma::asm::assemble_source(&mut cache, cfg, asm_path, &asm_source).unwrap()
}

fn static_data(obj_file: ObjFile) -> Vec<Vec<u8>> {
    assert!(obj_file.variables.is_empty());
    obj_file
        .chunks
        .into_iter()
        .map(|obj_chunk| {
            assert!(obj_chunk.patches.is_empty());
            obj_chunk.data.to_vec()
        })
        .collect()
}

//===========================================================================//

#[test]
fn anonymous_labels() {
    let source = r#"\
    .SECTION "TEST", start=$10
        .u8 1
    $:  .u8 2
    Foo: {
        .u8 3
    $:  .u8 4
        .a8 $-
    }
        .a8 $-  ; This should skip over the inner scope.
    $:  .a8 $-- ; So should this.
        .a8 $-
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![1, 2, 3, 4, 0x13, 0x11, 0x11, 0x16]]
    );
}

#[test]
fn charmap_data() {
    let source = r#"\
    .CHARMAP "Foo" {
        " " -> $00
        ("A", "Z") -> ($01, $1a)
        "!" -> $1b
        "," -> $1c
        "<SMILE>" -> {$1e, $1f}
        ("a", "z") -> ($21, $3a)
    }
    .SECTION "TEST", charmap="Foo"
        .chars "Oh, hi! <SMILE>"
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![0x0f, 0x28, 0x1c, 0x00, 0x28, 0x29, 0x1b, 0x00, 0x1e, 0x1f]]
    );
}

#[test]
fn charmap_inheritence() {
    let source = r#"\
    .CHARMAP "Foo" {
        " " -> $00
        ("A", "Z") -> ($01, $1a)
        "<SMILE>" -> {$1e, $1f}
        ("a", "z") -> ($21, $3a)
        "!" -> $3f
    }
    .CHARMAP "Bar" : "Foo" {
        "!" -> $1b  ; override existing mapping
        "," -> $1c  ; add an additional mapping
    }
    .SECTION "TEST", charmap="Bar"
        .chars "Oh, hi! <SMILE>"
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![0x0f, 0x28, 0x1c, 0x00, 0x28, 0x29, 0x1b, 0x00, 0x1e, 0x1f]]
    );
}

#[test]
fn compound_id_for_named_scope() {
    let source = r#"\
    .SECTION "TEST"
        .a8 Foo::Bar
    Foo: {
        .u8 1
    Bar:
        .u8 2
    }
    .END
    "#;
    assert_eq!(assemble(source).chunks[0].patches.len(), 1);
}

#[test]
fn declare_tuple_lvalue() {
    let source = r#"\
    .LET (foo, _, bar) = (1, 2, 3)
    .SECTION "TEST"
        .u8 foo
        .u8 bar
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![1, 3]]);
}

#[test]
fn elsewhere_chunk() {
    let source = r#"\
    .SECTION "TEST"
        .u8 1
    .ELSEWHERE "OTHER"
        .u8 4
    .END
        .u8 2
        .u8 3
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![0x01, 0x02, 0x03], vec![0x04]]
    );
}

#[test]
fn enum_automatic_values() {
    let source = r#"\
    .ENUM eFoobar {
        Foo
        Bar
        Baz
    }
    .ASSERT eFoobar::Foo == 0
    .ASSERT eFoobar::Bar == 1
    .ASSERT eFoobar::Baz == 2
    .ASSERT eFoobar::%values == {0, 1, 2}
    "#;
    assert!(assemble(source).variables.is_empty());
}

#[test]
fn enum_manual_values() {
    let source = r#"\
    .ENUM eFoobar {
        Foo = 3
        Bar
        Baz = Bar - Foo
    }
    .ASSERT eFoobar::Foo == 3
    .ASSERT eFoobar::Bar == 4
    .ASSERT eFoobar::Baz == 1
    .ASSERT eFoobar::%values == {3, 4, 1}
    "#;
    assert!(assemble(source).variables.is_empty());
}

#[test]
fn label_bitwise_and() {
    let source = r#"\
    .SECTION "TEST", start=$1230
        .a8 $< & $ff
        .assert $ff00 & $< == *$1200
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![0x30]]);
}

#[test]
fn label_references() {
    let source = r#"\
    .SECTION "TEST"
        .a16le Foo::Bar
    Foo: {
        .a16le Foo
        .a16le Bar
    Bar:
        .a16le Bar
        .a16le Foo
    }
        .a16le Foo::Bar
    .END
    "#;
    assemble(source);
}

#[test]
fn loadable_chunk() {
    let source = r#"\
    .SECTION "TEST", start=$10
        .u8 1
    .LOADABLE "OTHER", start=$20
        .u8 2
        .a8 $<
    .END
        .a8 $<
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![0x01, 0x02, 0x21, 0x13], vec![]]
    );
}

#[test]
fn macro_with_expression() {
    let source = r#"\
    .MACRO foo %BAR {
        .u8 %BAR * 2
    }
    .SECTION "TEST"
        foo 5
        foo 7 + 3
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![10, 20]]);
}

#[test]
fn macro_with_identifier() {
    let source = r#"\
    .MACRO foo %BAR {
        .IMPORT %BAR
        .u8 %BAR - %BAR
    }
    .SECTION "TEST"
        foo Blarg
        .u8 (Blarg + 5) - (Blarg + 2)
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![0, 3]]);
}

#[test]
fn macro_with_tuple_lvalue() {
    let source = r#"\
    .MACRO foo %BAR, %BAZ {
        .set %BAR = %BAZ
        .utf8 "{}" %% %BAR
    }
    .SECTION "TEST"
        .var (baz, bar) = (1, 2)
        foo (bar, baz), (3, 7)
        .u8 baz, bar
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![b'(', b'3', b',', b' ', b'7', b')', 7, 3]]
    );
}

#[test]
fn macro_with_variable_lvalue() {
    let source = r#"\
    .MACRO foo %BAR, %BAZ {
        .set %BAR = %BAZ
        .utf8 "{}" %% %BAR
    }
    .SECTION "TEST"
        .var blarg = 4
        foo blarg, 17
        .u8 blarg
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![b'1', b'7', 17]]);
}

#[test]
fn repeat_with_integer_count() {
    let source = r#"\
    .SECTION "TEST"
    .REPEAT 3 {
        .u8 7
    }
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![7, 7, 7]]);
}

#[test]
fn repeat_with_integer_variable() {
    let source = r#"\
    .SECTION "TEST"
    .REPEAT i <- 3 {
        .u8 i
    }
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![0, 1, 2]]);
}

#[test]
fn repeat_with_list() {
    let source = r#"\
    .SECTION "TEST"
    .REPEAT fib <- {1, 1, 2, 3, 5, 8} {
        .u8 fib
    }
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![1, 1, 2, 3, 5, 8]]);
}

#[test]
fn repeat_with_tuple_lvalue() {
    let source = r#"\
    .SECTION "TEST"
    .REPEAT (foo, _, bar) <- {(1, 2, 3), (4, 5, 6), (7, 8, 9)} {
        .u8 foo
        .u8 bar
    }
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![1, 3, 4, 6, 7, 9]]);
}

#[test]
fn set_list_indexed() {
    let source = r#"\
    .SECTION "TEST"
        .var bytes = {0, 1, 2, 3}
        .set bytes[1] = 7
    .REPEAT byte <- bytes {
        .u8 byte
    }
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![0, 7, 2, 3]]);
}

#[test]
fn set_list_indexed_with_assign_op() {
    let source = r#"\
    .SECTION "TEST"
        .var bytes = {4, 4, 4, 4}
    .REPEAT i <- 4 {
        .set bytes[i] += i
    }
    .REPEAT byte <- bytes {
        .u8 byte
    }
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![4, 5, 6, 7]]);
}

#[test]
fn set_tuple_indexed() {
    let source = r#"\
    .SECTION "TEST"
        .var tuple = (0, "foobar")
        .set tuple[0] = 4
        .set tuple[1] = "baz"
        .u8 tuple[0]
        .ascii tuple[1]
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![4, b'b', b'a', b'z']]);
}

#[test]
fn set_tuple_indexed_with_assign_op() {
    let source = r#"\
    .SECTION "TEST"
        .var tuple = (8, "ba")
        .set tuple[0] /= 2
        .set tuple[1] ++= "z"
        .u8 tuple[0]
        .ascii tuple[1]
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![4, b'b', b'a', b'z']]);
}

#[test]
fn set_var_with_assign_op() {
    let source = r#"\
    .SECTION "TEST"
        .var foo = -3
    .REPEAT 3 {
        .set foo += 7
        .u8 foo
    }
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![4, 11, 18]]);
}

#[test]
fn static_here_address() {
    let source = r#"\
    .SECTION "TEST", start=$10
        .u8 1
        .a8 $<
    {
        .u8 3
        .a8 $^
    }
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![0x01, 0x11, 0x03, 0x12]]
    );
}

#[test]
fn static_label_address() {
    let source = r#"\
    .SECTION "TEST", start=$10
        .u8 1
    Foo:
        .u8 2
        .a8 Foo
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![0x01, 0x02, 0x11]]);
}

#[test]
fn static_label_delta() {
    let source = r#"\
    .SECTION "TEST", start=$10
    .LET Bar = Foo + 3
        .u8 1
    Foo:
        .u8 2
        .u8 Bar - Foo
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![0x01, 0x02, 0x03]]);
}

#[test]
fn string_data() {
    let source = r#"\
    .SECTION "TEST", fill=$ab
        .ascii "Foo", $1b
        .utf8 "\u{1F602}", $80
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![0x46, 0x6f, 0x6f, 0x1b, 0xf0, 0x9f, 0x98, 0x82, 0xc2, 0x80]]
    );
}

#[test]
fn struct_field_offsets() {
    let source = r#"\
    .STRUCT sFoo {
        Bar_u8_arr3 : .u8, 3
        Baz_u16     : .u16
        Blarg_u8    : .u8
    }
    .SECTION "TEST", fill=$ab
        .reserve sFoo
        .u8 sFoo::Bar_u8_arr3
        .u8 sFoo::Baz_u16
        .u8 sFoo::Blarg_u8
        .u8 sFoo::%size
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![0xab, 0xab, 0xab, 0xab, 0xab, 0xab, 0x00, 0x03, 0x05, 0x06]]
    );
}

#[test]
fn with_addr_operator() {
    let source = r#"\
    .SECTION "TEST", start=$8000
        .u8 %sqrtx($< - *$7edf)
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![0x11]]);
}

#[test]
fn with_arch_attr() {
    let source = r#"\
    .WITH arch="6502"
    .SECTION "TEST"
        cld
        .with arch="SM83"
        halt
        .end
        dex
    .END
    .END
    "#;
    assert_eq!(static_data(assemble(source)), vec![vec![0xd8, 0x76, 0xca]]);
}

#[test]
fn with_fill_attr() {
    let source = r#"\
    .WITH fill=$01
    .SECTION "TEST"
        .reserve .u8
        .with fill=$02
        .reserve .u8
        .end
        .reserve .u8
        .u8 $03
        .with fill=$04
        .reserve .u8
        .end
    .END
    .END
    "#;
    assert_eq!(
        static_data(assemble(source)),
        vec![vec![0x01, 0x02, 0x01, 0x03, 0x04]]
    );
}

//===========================================================================//

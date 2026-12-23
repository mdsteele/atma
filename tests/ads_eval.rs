use atma::db::{AdsEnvironment, AdsTermination};
use atma::error::StrSrcCache;
use atma::parse::SymbolTable;
use atma::system::SimSystem;
use std::io::Write;
use std::rc::Rc;

//===========================================================================//

fn make_nop_proc_env<'a>(
    source: &str,
    output: &'a mut Vec<u8>,
) -> AdsEnvironment<&'a mut Vec<u8>> {
    let mut cache = StrSrcCache::new();
    let path = Rc::<str>::from("input");
    let bus = atma::bus::new_ram_bus(Box::new([0u8; 0x100]));
    let cpu = atma::proc::NopProc::new();
    let system = SimSystem::new(
        vec![(Rc::from("CPU"), (Box::new(cpu), bus))],
        Vec::new(),
    );
    let symbols = SymbolTable::default();
    let mut env = AdsEnvironment::create(system, &symbols, output);
    env.append_program(&mut cache, path, source).unwrap();
    env
}

fn run_to_completion<W: Write>(env: &mut AdsEnvironment<W>) {
    loop {
        match env.step() {
            Ok(AdsTermination::StillRunning) => {}
            Ok(_) => break,
            Err(err) => panic!("{err:?}"),
        }
    }
}

fn compile_and_run(source: &str) -> String {
    let mut output = Vec::<u8>::new();
    let mut ads = make_nop_proc_env(source, &mut output);
    run_to_completion(&mut ads);
    String::from_utf8(output).unwrap()
}

//===========================================================================//
// Expressions:

#[test]
fn print_statement() {
    assert_eq!(compile_and_run("print 42\n"), "42\n");
}

#[test]
fn bitwise_operators() {
    assert_eq!(compile_and_run("print %1010_0000 | $ab_0d & 2_55\n"), "173\n");
}

#[test]
fn byte_selection_operator() {
    assert_eq!(compile_and_run("print $090507 ! 0\n"), "7\n");
    assert_eq!(compile_and_run("print $090507 ! 1\n"), "5\n");
    assert_eq!(compile_and_run("print $090507 ! 2\n"), "9\n");
    assert_eq!(compile_and_run("print $090507 ! 3\n"), "0\n");
    assert_eq!(compile_and_run("print -$fcf4f8 ! 0\n"), "8\n");
    assert_eq!(compile_and_run("print -$fcf4f8 ! 1\n"), "11\n");
    assert_eq!(compile_and_run("print -$fcf4f8 ! 2\n"), "3\n");
    assert_eq!(compile_and_run("print -$fcf4f8 ! 3\n"), "255\n");
}

#[test]
fn exponentiation_operator() {
    assert_eq!(compile_and_run("print 3 ** 3\n"), "27\n");
    assert_eq!(compile_and_run("print (3 ** 3) ** 3\n"), "19683\n");
    assert_eq!(compile_and_run("print 3 ** (3 ** 3)\n"), "7625597484987\n");
    assert_eq!(compile_and_run("print 3 ** 3 ** 3\n"), "7625597484987\n");
}

#[test]
fn interpolation_operator() {
    assert_eq!(
        compile_and_run("print \"foo{}\" %% \"bar\"\n"),
        "\"foobar\"\n"
    );
    assert_eq!(compile_and_run("print \"foo\" %% ()\n"), "\"foo\"\n");
    assert_eq!(compile_and_run("print \"{}\" %% ()\n"), "\"()\"\n");
    assert_eq!(compile_and_run("print \"{}\" %% (1, 2)\n"), "\"(1, 2)\"\n");
    assert_eq!(
        compile_and_run("print \"{1}{}{1}\" %% (7, \"bar\")\n"),
        "\"bar7bar\"\n"
    );
    assert_eq!(compile_and_run("print \"0x{:x}\" %% 250\n"), "\"0xfa\"\n");
    assert_eq!(
        compile_and_run("print \"{:?}\" %% \"bar\"\n"),
        "\"\\\"bar\\\"\"\n"
    );
    assert_eq!(compile_and_run("print \"{:6}\" %% \"foo\"\n"), "\"foo   \"\n");
    assert_eq!(compile_and_run("print \"{:4}\" %% 25\n"), "\"  25\"\n");
    assert_eq!(compile_and_run("print \"{:+4}\" %% 25\n"), "\" +25\"\n");
    assert_eq!(compile_and_run("print \"{:04}\" %% 25\n"), "\"0025\"\n");
    assert_eq!(compile_and_run("print \"{:+#04x}\" %% 10\n"), "\"+$0a\"\n");
    assert_eq!(compile_and_run("print \"{:#07b}\" %% 10\n"), "\"%001010\"\n");
    assert_eq!(compile_and_run("print \"{:\\0<3}\" %% 10\n"), "\"10\\0\"\n");
    assert_eq!(
        compile_and_run("print \"{:>12}\" %% {1, 2, 3}\n"),
        "\"   {1, 2, 3}\"\n"
    );
    assert_eq!(compile_and_run("print \"{:^6}\" %% 123\n"), "\" 123  \"\n");
}

#[test]
fn length_operator() {
    assert_eq!(compile_and_run("print {1, 2, 4, 8, 16}#\n"), "5\n");
    assert_eq!(compile_and_run("print {{}, {1, 2}}[1]#\n"), "2\n");
}

#[test]
fn logical_operators() {
    assert_eq!(compile_and_run("print 1 == 1 ^^ 1 == 2\n"), "%true\n");
    assert_eq!(compile_and_run("print 1 == 1 ^^ 2 == 2\n"), "%false\n");
    assert_eq!(compile_and_run("print 1 == 1 || {}[0]\n"), "%true\n");
    assert_eq!(compile_and_run("print 1 == 2 && {}[0]\n"), "%false\n");
}

#[test]
fn unary_prefix_operators() {
    assert_eq!(compile_and_run("print -(1 + 2)\n"), "-3\n");
    assert_eq!(compile_and_run("print +(1 - 3)\n"), "-2\n");
    assert_eq!(compile_and_run("print ~(1 + 2)\n"), "-4\n");
    assert_eq!(compile_and_run("print !(1 == 3)\n"), "%true\n");
}

#[test]
fn word_selection_operator() {
    assert_eq!(compile_and_run("print $090507 !! 0\n"), "1287\n");
    assert_eq!(compile_and_run("print $090507 !! 1\n"), "2309\n");
    assert_eq!(compile_and_run("print $090507 !! 2\n"), "9\n");
    assert_eq!(compile_and_run("print $090507 !! 3\n"), "0\n");
    assert_eq!(compile_and_run("print -$fcf4f8 !! 0\n"), "2824\n");
    assert_eq!(compile_and_run("print -$fcf4f8 !! 1\n"), "779\n");
    assert_eq!(compile_and_run("print -$fcf4f8 !! 2\n"), "65283\n");
    assert_eq!(compile_and_run("print -$fcf4f8 !! 3\n"), "65535\n");
}

//===========================================================================//
// Functions:

#[test]
fn log_functions() {
    assert_eq!(compile_and_run("print %log2c(32)\n"), "5\n");
    assert_eq!(compile_and_run("print %log2c(33)\n"), "6\n");
    assert_eq!(compile_and_run("print %log2f(31)\n"), "4\n");
    assert_eq!(compile_and_run("print %log2f(32)\n"), "5\n");
    assert_eq!(compile_and_run("print %log2x(32)\n"), "5\n");
}

#[test]
fn sqrt_functions() {
    assert_eq!(compile_and_run("print %sqrtc(25)\n"), "5\n");
    assert_eq!(compile_and_run("print %sqrtc(26)\n"), "6\n");
    assert_eq!(compile_and_run("print %sqrtf(24)\n"), "4\n");
    assert_eq!(compile_and_run("print %sqrtf(25)\n"), "5\n");
    assert_eq!(compile_and_run("print %sqrtr(42)\n"), "6\n");
    assert_eq!(compile_and_run("print %sqrtr(43)\n"), "7\n");
    assert_eq!(compile_and_run("print %sqrtx(36)\n"), "6\n");
}

//===========================================================================//
// Variables:

#[test]
fn declare_mixed_lvalue() {
    let source = r#"\
      let ((foo, bar), ((_, baz), _)) = ((1, "2"), ((3, %true), {5}))
      print foo
      print bar
      print baz
    "#;
    assert_eq!(compile_and_run(source), "1\n\"2\"\n%true\n");
}

#[test]
fn declare_tuple_lvalue() {
    let source = r#"\
      let (foo, bar) = (1, "2")
      print foo
      print bar
    "#;
    assert_eq!(compile_and_run(source), "1\n\"2\"\n");
}

#[test]
fn declare_wildcard_lvalue() {
    let source = r#"\
      let _ = (1, 2)
      let foo = (3, 4)
      print foo
    "#;
    assert_eq!(compile_and_run(source), "(3, 4)\n");
}

#[test]
fn get_and_set_pc() {
    // Unlike user-defined variables, "PC" is case-insensitive.
    let source = r#"\
      run until at $10
      print pc
      set Pc = $20
      print pC
      set PC *= 3
      print PC
    "#;
    assert_eq!(compile_and_run(source), "16\n32\n96\n");
}

#[test]
fn set_index_lvalue_with_list() {
    let source = r#"\
      var list = {0, 1, 2}
      set list[1] = 3
      print list
    "#;
    assert_eq!(compile_and_run(source), "{0, 3, 2}\n");
}

#[test]
fn set_index_lvalue_with_list_of_lists() {
    let source = r#"\
      var list = {{0}, {1, 2}, {3, 4, 5}}
      set list[0] = {6}
      set list[2][1] = 7
      print list
    "#;
    assert_eq!(compile_and_run(source), "{{6}, {1, 2}, {3, 7, 5}}\n");
}

#[test]
fn set_index_lvalue_with_tuple() {
    let source = r#"\
      var tuple = (42, %true, "foo")
      set tuple[2] = "bar"
      set tuple[1] = %false
      print tuple
    "#;
    assert_eq!(compile_and_run(source), "(42, %false, \"bar\")\n");
}

#[test]
fn set_memory_lvalue() {
    let source = r#"\
      set ([$00], [$01]) = (37, 42)
      when read 0 {
        print DATA
      }
      step
      set [$01] -= 1
      print [$01]
    "#;
    assert_eq!(compile_and_run(source), "37\n41\n");
}

#[test]
fn set_tuple_lvalue() {
    let source = r#"\
      var integer = 0
      var list = {0}
      let tuple = (1, "2", {3, 4})
      set (integer, _, list) = tuple
      print (integer, list)
    "#;
    assert_eq!(compile_and_run(source), "(1, {3, 4})\n");
}

#[test]
fn set_tuple_lvalue_with_aliased_memory() {
    let source = r#"\
      set [$00] = 0
      set [$01] = 7
      set [$02] = 9
      set ([$00], [$00], [[$00]]) = (1, 2, 3)
      print ([$00], [$01], [$02])
    "#;
    assert_eq!(compile_and_run(source), "(2, 7, 3)\n");
}

#[test]
fn set_tuple_lvalue_with_aliased_variable() {
    let source = r#"\
      var foo = 0
      set (foo, foo, foo) = (1, 2, 3)
      print foo
    "#;
    assert_eq!(compile_and_run(source), "3\n");
}

#[test]
fn set_tuple_lvalue_with_aliased_indexed_list() {
    let source = r#"\
      var foo = {0, 1, 2, 3}
      set (foo[1], foo[2]) = (4, 5)
      print foo
    "#;
    assert_eq!(compile_and_run(source), "{0, 4, 5, 3}\n");
}

#[test]
fn set_tuple_lvalue_with_aliased_indexed_tuple() {
    let source = r#"\
      var foo = (%false, 1, "2", {3})
      set (foo[1], foo[2]) = (4, "5")
      print foo
    "#;
    assert_eq!(compile_and_run(source), "(%false, 4, \"5\", {3})\n");
}

#[test]
fn set_tuple_lvalue_with_aliased_indexed_list_of_tuples() {
    let source = r#"\
      var foo = {(0, 1), (2, 3), (4, 5)}
      set (foo[1][0], foo[2][1], foo[1][1]) = (6, 7, 8)
      print foo
    "#;
    assert_eq!(compile_and_run(source), "{(0, 1), (6, 8), (4, 7)}\n");
}

#[test]
fn set_tuple_lvalue_indexed() {
    let source = r#"\
      var foo = 0
      var bar = 2
      set (foo, bar)[1] = 3  ; this is weird, but permitted
      print (foo, bar)
    "#;
    assert_eq!(compile_and_run(source), "(0, 3)\n");
}

#[test]
fn set_mixed_lvalue() {
    let source = r#"\
      var foo = {(0, {}), (1, {10}), (2, {20, 21})}
      var bar = 0
      set (_, (bar, [$07]), foo[2][1][0]) = ("6", (7, 8), 9)
      print foo
      print bar
      print [$07]
    "#;
    assert_eq!(
        compile_and_run(source),
        "{(0, {}), (1, {10}), (2, {9, 21})}\n7\n8\n"
    );
}

//===========================================================================//
// Control flow:

#[test]
fn for_loop() {
    let source = r#"\
      var sum = 0
      for value <- {1, 2, 3, 4} {
        print value
        set sum += value
      }
      print "sum={}" %% sum
    "#;
    assert_eq!(compile_and_run(source), "1\n2\n3\n4\n\"sum=10\"\n");
}

#[test]
fn for_loop_over_tuples() {
    let source = r#"\
      let tuples = {(1, (2, 3)), (4, (5, 6)), (7, (8, 9))}
      for (first, (second, _)) <- tuples {
        print first ** second
      }
    "#;
    assert_eq!(compile_and_run(source), "1\n1024\n5764801\n");
}

//===========================================================================//
// Handlers:

#[test]
fn when_handler() {
    let source = r#"\
      when at $01 {
        print 2
      }
      print 1
      step
      print 3
    "#;
    assert_eq!(compile_and_run(source), "1\n2\n3\n");
}

#[test]
fn when_handler_with_local_variable() {
    let source = r#"\
      var x = 1
      when at $01 {
        var y = 2
        print x
        print y
      }
      var z = 3
      step
      print z
    "#;
    assert_eq!(compile_and_run(source), "1\n2\n3\n");
}

#[test]
fn run_until_statement() {
    let source = r#"\
      var x = 1
      when at $10 {
        set x = 2
      }
      run until at $20
      print x
    "#;
    assert_eq!(compile_and_run(source), "2\n");
}

#[test]
fn nested_handlers() {
    let source = r#"\
      when at $10 {
        print 1
        var x = 2
        when at $20 {
          print x
          set x = 3
        }
        run until at $30
        print x
      }
      run until at $40
      print 4
    "#;
    assert_eq!(compile_and_run(source), "1\n2\n3\n4\n");
}

#[test]
fn mid_instruction_handler() {
    let source = r#"\
      when read $00 {
        print pc  ; still mid-instruction, so PC has not advanced yet
      }
      step        ; read and execute the NOP at $00
      print pc    ; now PC has advanced
    "#;
    assert_eq!(compile_and_run(source), "0\n1\n");
}

//===========================================================================//

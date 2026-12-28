use std::{fs::File, io::Read, path::PathBuf};

use similar::{ChangeTag, TextDiff};
use vhdl_syntax::{
    self, parser,
    parser::error::display_errors,
    standard::VHDLStandard,
    syntax::{node::SyntaxElement, validate::error::Validation},
};

// PSL is not supported yet by vhdl_syntax
const EXCLUDED_FILES: [&str; 1] =
    ["example_project/vunit/examples/vhdl/array_axis_vcs/src/fifo.vhd"];

fn check_file(path: impl Into<std::path::PathBuf>, standard: VHDLStandard) {
    let path = path.into();
    println!("Visiting file {}", path.display());
    if EXCLUDED_FILES.iter().any(|f| path.ends_with(f)) {
        return;
    }
    let mut buf = Vec::new();
    File::open(&path)
        .expect("Failed to open file")
        .read_to_end(&mut buf)
        .expect("Failed to read file");

    let (file, diagnostics) = parser::parse_with_standard(standard, buf.as_slice());
    assert!(
        diagnostics.is_empty(),
        "Found diagnostics for file {}:\n{}",
        path.display(),
        display_errors(&diagnostics)
    );
    let mut expected_buf = Vec::new();
    file.write_to(&mut expected_buf)
        .expect("Cannot write to vec");
    if buf != expected_buf {
        let diff = TextDiff::from_lines(&buf, &expected_buf);
        for change in diff.iter_all_changes() {
            let sign = match change.tag() {
                ChangeTag::Delete => "-",
                ChangeTag::Insert => "+",
                ChangeTag::Equal => " ",
            };
            if change.tag() != ChangeTag::Equal {
                println!("{}{:?}", sign, change.value());
            } else {
                print!("{}{}", sign, change);
            }
        }
        panic!()
    }
    if let Err(err) = file.validate() {
        println!("Parser <-> AST validation failed: {err}");
        for item in err.items() {
            match item {
                Validation::Missing(missing) => println!(
                    "  missing {:?} in {:?}",
                    missing.kind(),
                    missing.parent().kind()
                ),
                Validation::Extraneous(SyntaxElement::Node(node)) => {
                    println!("  extraneous node {:?}", node.kind())
                }
                Validation::Extraneous(SyntaxElement::Token(token)) => {
                    println!("  extraneous token {:?}", token.kind())
                }
            }
        }
        panic!();
    }
}

// TODO: This is likely IO-bound, so should be parallelized to speed up tests.
fn visit_dirs(dir: &std::path::Path) {
    for entry in std::fs::read_dir(dir).expect("Failed to read directory") {
        let entry = entry.expect("Failed to read directory entry");
        let path = entry.path();
        if path.is_dir() {
            visit_dirs(&path);
        } else if matches!(
            path.extension().and_then(|s| s.to_str()),
            Some("vhd" | "vhdl")
        ) {
            check_file(path, VHDLStandard::default());
        }
    }
}

/// Path to `dir` relative to the workspace root.
fn workspace_dir(dir: &str) -> PathBuf {
    let mut path = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    path = path.parent().unwrap().to_path_buf();
    path.push(dir);
    path
}

#[test]
fn parse_and_re_emit_example_project_files() {
    visit_dirs(&workspace_dir("example_project"));
}

#[test]
fn parse_and_re_emit_vhdl_libraries() {
    visit_dirs(&workspace_dir("vhdl_libraries"));
}

#[test]
fn parse_and_re_emit_vhdl_2019_file() {
    check_file(
        workspace_dir("vhdl_syntax/tests/data/vhdl_2019.vhd"),
        VHDLStandard::VHDL2019,
    );
}

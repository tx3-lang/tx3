//! End-to-end tests for `tx3c codegen --options`.

use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
    process::{Command, Output},
};

struct TempDir(PathBuf);

impl TempDir {
    fn new(name: &str) -> Self {
        let dir = std::env::temp_dir().join(format!("tx3c-options-{}-{name}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).expect("creating temp dir");
        Self(dir)
    }

    fn path(&self) -> &Path {
        &self.0
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn transfer_fixture() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/codegen/fixtures/transfer.tii")
}

fn run_codegen(template: &str, output: &Path, options: Option<&str>) -> Output {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_tx3c"));
    cmd.arg("codegen")
        .arg("--tii")
        .arg(transfer_fixture())
        .arg("--template")
        .arg(template)
        .arg("--output")
        .arg(output);
    if let Some(options) = options {
        cmd.arg("--options").arg(options);
    }
    cmd.output().expect("running tx3c codegen")
}

fn read_tree(dir: &Path) -> BTreeMap<String, String> {
    fn visit(root: &Path, dir: &Path, files: &mut BTreeMap<String, String>) {
        let mut entries: Vec<PathBuf> = fs::read_dir(dir)
            .expect("reading output dir")
            .map(|entry| entry.expect("directory entry").path())
            .collect();
        entries.sort();
        for path in entries {
            if path.is_dir() {
                visit(root, &path, files);
            } else {
                let relative = path
                    .strip_prefix(root)
                    .expect("path below root")
                    .to_string_lossy()
                    .replace('\\', "/");
                let content = fs::read_to_string(&path).expect("reading rendered file");
                files.insert(relative, content);
            }
        }
    }

    let mut files = BTreeMap::new();
    if dir.exists() {
        visit(dir, dir, &mut files);
    }
    files
}

#[test]
fn custom_template_gates_and_injects_options_verbatim() {
    let template_dir = TempDir::new("custom-tpl");
    fs::write(
        template_dir.path().join("gated.txt.hbs"),
        "{{#if options.standalone}}standalone={{options.standalone}};label={{options.label}};count={{options.count}};nested={{options.nested.key}}{{/if}}",
    )
    .unwrap();
    fs::write(
        template_dir.path().join("always.txt.hbs"),
        "protocol={{tii.protocol.name}};label={{options.label}}",
    )
    .unwrap();

    let template = template_dir.path().to_str().unwrap();

    let out_default = TempDir::new("custom-default");
    let res = run_codegen(template, out_default.path(), None);
    assert!(
        res.status.success(),
        "{}",
        String::from_utf8_lossy(&res.stderr)
    );
    assert_eq!(
        read_tree(out_default.path()),
        BTreeMap::from([(
            "always.txt".to_string(),
            "protocol=unknown;label=".to_string()
        )])
    );

    let out_false = TempDir::new("custom-false");
    let res = run_codegen(
        template,
        out_false.path(),
        Some(r#"{"standalone":false,"label":"off"}"#),
    );
    assert!(
        res.status.success(),
        "{}",
        String::from_utf8_lossy(&res.stderr)
    );
    assert_eq!(
        read_tree(out_false.path()),
        BTreeMap::from([(
            "always.txt".to_string(),
            "protocol=unknown;label=off".to_string()
        )])
    );

    let out_true = TempDir::new("custom-true");
    let res = run_codegen(
        template,
        out_true.path(),
        Some(r#"{"standalone":true,"label":"custom-val","count":42,"nested":{"key":"deep"}}"#),
    );
    assert!(
        res.status.success(),
        "{}",
        String::from_utf8_lossy(&res.stderr)
    );
    assert_eq!(
        read_tree(out_true.path()),
        BTreeMap::from([
            (
                "always.txt".to_string(),
                "protocol=unknown;label=custom-val".to_string(),
            ),
            (
                "gated.txt".to_string(),
                "standalone=true;label=custom-val;count=42;nested=deep".to_string(),
            ),
        ])
    );
}

#[test]
fn custom_template_output_paths_can_use_options() {
    let template_dir = TempDir::new("custom-path-tpl");
    let subdir = template_dir.path().join("{{options.dir}}");
    fs::create_dir_all(&subdir).unwrap();
    fs::write(subdir.join("out.txt.hbs"), "ok={{tii.protocol.name}}").unwrap();

    let out = TempDir::new("custom-path-out");
    let res = run_codegen(
        template_dir.path().to_str().unwrap(),
        out.path(),
        Some(r#"{"dir":"gen"}"#),
    );
    assert!(
        res.status.success(),
        "{}",
        String::from_utf8_lossy(&res.stderr)
    );
    assert_eq!(
        read_tree(out.path()),
        BTreeMap::from([("gen/out.txt".to_string(), "ok=unknown".to_string())])
    );
}

#[test]
fn ts_client_standalone_option_gates_package_and_tsconfig() {
    let out_default = TempDir::new("ts-default");
    let res = run_codegen("ts-client", out_default.path(), None);
    assert!(
        res.status.success(),
        "{}",
        String::from_utf8_lossy(&res.stderr)
    );
    let default_files = read_tree(out_default.path());
    assert_eq!(
        default_files.keys().cloned().collect::<Vec<_>>(),
        vec!["README.md", "protocol.ts"]
    );

    let out_false = TempDir::new("ts-false");
    let res = run_codegen(
        "ts-client",
        out_false.path(),
        Some(r#"{"standalone":false}"#),
    );
    assert!(
        res.status.success(),
        "{}",
        String::from_utf8_lossy(&res.stderr)
    );
    assert_eq!(read_tree(out_false.path()), default_files);

    let out_true = TempDir::new("ts-true");
    let res = run_codegen("ts-client", out_true.path(), Some(r#"{"standalone":true}"#));
    assert!(
        res.status.success(),
        "{}",
        String::from_utf8_lossy(&res.stderr)
    );
    let standalone_files = read_tree(out_true.path());
    assert_eq!(
        standalone_files.keys().cloned().collect::<Vec<_>>(),
        vec!["README.md", "package.json", "protocol.ts", "tsconfig.json"]
    );
    assert_eq!(
        standalone_files.get("protocol.ts"),
        default_files.get("protocol.ts")
    );
    assert_eq!(
        standalone_files.get("README.md"),
        default_files.get("README.md")
    );

    let pkg: serde_json::Value =
        serde_json::from_str(&standalone_files["package.json"]).expect("valid package.json");
    assert_eq!(pkg["name"], "unknown");
    assert_eq!(pkg["version"], "0.0.1");
    assert!(pkg.get("type").is_none());

    let tsconfig: serde_json::Value =
        serde_json::from_str(&standalone_files["tsconfig.json"]).expect("valid tsconfig.json");
    assert_eq!(tsconfig["compilerOptions"]["target"], "ES2022");

    let out_module = TempDir::new("ts-module");
    let res = run_codegen(
        "ts-client",
        out_module.path(),
        Some(r#"{"standalone":true,"package_type":"module"}"#),
    );
    assert!(
        res.status.success(),
        "{}",
        String::from_utf8_lossy(&res.stderr)
    );
    let module_files = read_tree(out_module.path());
    let module_pkg: serde_json::Value =
        serde_json::from_str(&module_files["package.json"]).expect("valid package.json");
    assert_eq!(module_pkg["type"], "module");
}

#[test]
fn invalid_options_fail_before_creating_output_dir() {
    let parent = TempDir::new("invalid-parent");

    let out_malformed = parent.path().join("malformed");
    let res = run_codegen("ts-client", &out_malformed, Some("{invalid"));
    assert!(!res.status.success());
    assert!(
        String::from_utf8_lossy(&res.stderr).contains("parsing --options as JSON"),
        "{}",
        String::from_utf8_lossy(&res.stderr)
    );
    assert!(!out_malformed.exists());

    for raw in ["[]", "true"] {
        let out_non_object = parent.path().join(format!("non-object-{raw}"));
        let res = run_codegen("ts-client", &out_non_object, Some(raw));
        assert!(!res.status.success());
        assert!(
            String::from_utf8_lossy(&res.stderr).contains("--options must be a JSON object"),
            "for {raw}: {}",
            String::from_utf8_lossy(&res.stderr)
        );
        assert!(!out_non_object.exists());
    }
}

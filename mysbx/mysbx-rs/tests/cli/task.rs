// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
use super::*;
use std::fs;

fn task_tmpdir(name: &str) -> PathBuf {
    let label = format!("mysbx-task-{}-{name}", std::process::id());
    let mut roots = vec![
        Path::new(env!("CARGO_TARGET_TMPDIR")).to_path_buf(),
        std::env::temp_dir(),
    ];
    roots.extend(["/var/tmp", "/build"].iter().map(PathBuf::from));
    if let Some(home) = std::env::var_os("HOME") {
        roots.push(PathBuf::from(home));
    }
    for root in roots {
        let base = root.join(&label);
        if mysbx::bwrap::check_dest(&base.to_string_lossy(), false).is_some() {
            continue;
        }
        let _ = std::fs::remove_dir_all(&base);
        if std::fs::create_dir_all(&base).is_ok() {
            return base;
        }
    }
    panic!("no writable non-protected fixture root for {label}");
}

fn fixture_task(name: &str, script: &str) -> (Invocation, PathBuf) {
    let (inv, repo, sidecar) = fixture_at(task_tmpdir(name), &[]);
    fs::remove_dir(sidecar).unwrap();
    let base = repo.parent().unwrap();
    fs::create_dir(repo.join(".git")).unwrap();
    fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    fs::write(
        inv.xdg.join("mysbx/config.toml"),
        "default-agent = \"pi\"\n",
    )
    .unwrap();
    fs::write(base.join("agents.toml"), "[pi]\ncommand = \"pi\"\nargs = [\"--offline\"]\nprompt-args = [\"-p\"]\n[other]\ncommand = \"other\"\n").unwrap();
    fs::create_dir(repo.join(".mysbx")).unwrap();
    fs::write(repo.join(".mysbx/config.toml"), "invalid").unwrap();
    doctor_stub(base, "bwrap", script);
    let dir = inv.home.join("work here");
    fs::create_dir(&dir).unwrap();
    fs::create_dir(base.join("inputs")).unwrap();
    (inv, dir)
}

fn task_cmd(inv: &Invocation, args: &[&str]) -> Command {
    let base = inv.cwd.parent().unwrap();
    let mut cmd = spawn_with_args(inv, &["task", "--dir", "~/work here", "--ro", "../inputs"]);
    cmd.args(args)
        .env("MYSBX_BWRAP", base.join("bwrap"))
        .env("MYSBX_AGENT_NAMES", "pi other")
        .env("MYSBX_AGENTS_FILE", base.join("agents.toml"))
        .env("MYSBX_SSH_KEYGEN", fake_ssh_keygen(base));
    cmd
}

#[test]
fn detached_task_returns_while_running_and_survives_the_launcher() {
    let (inv, dir) = fixture_task(
        "task-background",
        "while [ ! -f ../release ]; do :; done; echo done",
    );
    let (code, out, err) = run_command(task_cmd(&inv, &["--prompt", "test", "--timeout", "5"]));
    assert_eq!(code, 0, "{err}");
    assert_eq!(out.trim(), dir.join("status.json").to_str().unwrap());
    let status = || run_binary_with(&inv, &["task", "status", dir.to_str().unwrap()]);
    assert_eq!(status().1.trim(), "running");
    let (code, _, _) = run_command(task_cmd(&inv, &["--prompt", "duplicate"]));
    assert_eq!(code, 70);
    fs::write(inv.cwd.parent().unwrap().join("release"), "").unwrap();
    for _ in 0..100 {
        if mysbx::task::status(&dir).unwrap() != "running" {
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
    assert_eq!(status().1.trim(), "completed");
    assert!(fs::read_to_string(dir.join("log.txt"))
        .unwrap()
        .contains("done"));
}

#[test]
fn detached_task_fails_synchronously_on_spawn_error() {
    let (inv, dir) = fixture_task("task-no-bwrap", "exit 0");
    let mut cmd = task_cmd(&inv, &["--prompt", "test"]);
    cmd.env("MYSBX_BWRAP", "/this/path/is/missing");
    let (code, _, err) = run_command(cmd);
    assert_eq!(code, 70, "{err}");
    assert_eq!(mysbx::task::status(&dir).unwrap(), "infrastructure-error");
}

#[test]
fn task_runs_the_literal_agent_message_in_the_workdir() {
    // Emulate only the backend's environment, cwd and exec, not mount isolation.
    let (inv, dir) = fixture_task(
        "task-exec",
        r#"
        set -eu
        while [ "$1" != -- ]; do
            case "$1" in
                --chdir) cd "$2"; shift 2;;
                --setenv) export "$2=$3"; shift 3;;
                *) shift;;
            esac
        done
        shift
        exec "$@"
    "#,
    );
    let base = inv.cwd.parent().unwrap();
    let agent = doctor_stub(
        base,
        "agent",
        r#"
        set -eu
        test "$#" = 3
        test "$1" = --offline
        test "$2" = -p
        test "$MYSBX_TASK_PROMPT_FILE" = "$PWD/prompt.md"
        test -z "${MYSBX_TASK_DIR:-}"
        if read -r line; then exit 9; fi
        printf '%s' "$3" > answer
    "#,
    );
    fs::write(
        base.join("agents.toml"),
        format!(
            "[pi]\ncommand = '{}'\nargs = ['--offline']\nprompt-args = ['-p']\n",
            agent.display()
        ),
    )
    .unwrap();
    let prompt = "--flag 'two words'\n$(exit 7) *";
    let (code, _, err) = run_command(task_cmd(&inv, &["--wait", "--prompt", prompt]));
    assert_eq!(code, 0, "{err}");
    let message = fs::read_to_string(dir.join("answer")).unwrap();
    assert!(message.ends_with(prompt));
    assert_eq!(message, fs::read_to_string(dir.join("prompt.md")).unwrap());
    assert!(fs::read_to_string(dir.join("status.json"))
        .unwrap()
        .contains("\"exitCode\":0"));
}

fn cmd_with_dir(inv: &Invocation, args: &[&str]) -> Command {
    let base = inv.cwd.parent().unwrap();
    let mut cmd = spawn_with_args(inv, &{
        let mut v = vec!["task"];
        v.extend_from_slice(args);
        v
    });
    cmd.env("MYSBX_BWRAP", base.join("bwrap"))
        .env("MYSBX_AGENT_NAMES", "pi other")
        .env("MYSBX_AGENTS_FILE", base.join("agents.toml"))
        .env("MYSBX_SSH_KEYGEN", fake_ssh_keygen(base));
    cmd
}

#[test]
fn task_creates_a_missing_output_directory_on_demand() {
    let (inv, dir) = fixture_task("task-create-dir", "echo made");
    let target = dir.parent().unwrap().join("created/deeper/out");
    let (code, _, err) = run_command(cmd_with_dir(
        &inv,
        &[
            "--wait",
            "--prompt",
            "test",
            "--dir",
            target.to_str().unwrap(),
        ],
    ));
    assert_eq!(code, 0, "{err}");
    assert!(target.is_dir());
    assert_eq!(mysbx::task::status(&target).unwrap(), "completed");
}

#[test]
fn a_task_refusal_does_not_create_the_output_directory() {
    let (inv, dir) = fixture_task("task-create-refusal", "exit 0");
    let target = dir.parent().unwrap().join("refused/out");
    // The ro input is missing: the refusal fires before creation.
    let (code, _, err) = run_command(cmd_with_dir(
        &inv,
        &[
            "--wait",
            "--prompt",
            "test",
            "--dir",
            target.to_str().unwrap(),
            "--ro",
            "../missing-input",
        ],
    ));
    assert_eq!(code, 70, "{err}");
    assert!(!dir.parent().unwrap().join("refused").exists());
    // A dry run names the target but creates nothing.
    let (code, _, err) = run_command(cmd_with_dir(
        &inv,
        &[
            "--wait",
            "--dry-run",
            "--prompt",
            "test",
            "--dir",
            target.to_str().unwrap(),
        ],
    ));
    assert_eq!(code, 70, "{err}");
    assert!(!dir.parent().unwrap().join("refused").exists());
    // An existing file at the path is still refused.
    fs::write(dir.parent().unwrap().join("occupied"), "").unwrap();
    let occupied = dir.parent().unwrap().join("occupied");
    let (code, _, _) = run_command(cmd_with_dir(
        &inv,
        &[
            "--wait",
            "--prompt",
            "test",
            "--dir",
            occupied.to_str().unwrap(),
        ],
    ));
    assert_eq!(code, 70);
    assert!(occupied.is_file());
}

#[test]
fn task_cli_works_without_a_repository_and_does_not_bind_cwd() {
    let (inv, dir) = fixture_task("task-no-repo", "exit 0");
    let base = inv.cwd.parent().unwrap();
    let elsewhere = base.join("elsewhere");
    fs::create_dir(&elsewhere).unwrap();
    let input = base.join("inputs");
    let mut dry = spawn_with_args(
        &inv,
        &[
            "task",
            "--wait",
            "--dry-run",
            "--prompt",
            "test",
            "--dir",
            dir.to_str().unwrap(),
            "--ro",
            input.to_str().unwrap(),
        ],
    );
    dry.current_dir(&elsewhere)
        .env("MYSBX_BWRAP", base.join("bwrap"))
        .env("MYSBX_AGENT_NAMES", "pi other")
        .env("MYSBX_AGENTS_FILE", base.join("agents.toml"))
        .env("MYSBX_SSH_KEYGEN", fake_ssh_keygen(base));
    let (code, out, err) = run_command(dry);
    assert_eq!(code, 0, "{err}");
    assert!(
        out.contains(&format!("--bind\n{0}\n{0}\n", dir.display())),
        "{out}"
    );
    assert!(!out.contains(&format!("--bind\n{0}\n{0}\n", elsewhere.display())));
    assert!(!out.contains(&format!("--bind\n{0}\n{0}\n", inv.cwd.display())));
    assert!(!out.contains("__worktrees"));
    let mut inside = spawn_with_args(
        &inv,
        &[
            "task",
            "--wait",
            "--dry-run",
            "--prompt",
            "test",
            "--dir",
            dir.to_str().unwrap(),
            "--ro",
            input.to_str().unwrap(),
        ],
    );
    inside
        .env("MYSBX_BWRAP", base.join("bwrap"))
        .env("MYSBX_AGENT_NAMES", "pi other")
        .env("MYSBX_AGENTS_FILE", base.join("agents.toml"))
        .env("MYSBX_SSH_KEYGEN", fake_ssh_keygen(base));
    let (code, inside_out, err) = run_command(inside);
    assert_eq!(code, 0, "{err}");
    assert_eq!(inside_out, out);
    assert!(!inside_out.contains(&format!("--bind\n{0}\n{0}\n", inv.cwd.display())));
    let mut run = spawn_with_args(
        &inv,
        &[
            "task",
            "--wait",
            "--prompt",
            "test",
            "--dir",
            dir.to_str().unwrap(),
            "--ro",
            input.to_str().unwrap(),
        ],
    );
    run.current_dir(&elsewhere)
        .env("MYSBX_BWRAP", base.join("bwrap"))
        .env("MYSBX_AGENT_NAMES", "pi other")
        .env("MYSBX_AGENTS_FILE", base.join("agents.toml"))
        .env("MYSBX_SSH_KEYGEN", fake_ssh_keygen(base));
    let (code, _, err) = run_command(run);
    assert_eq!(code, 0, "{err}");
    assert_eq!(mysbx::task::status(&dir).unwrap(), "completed");
}

#[test]
fn task_records_cancellation() {
    check_cancellation("task-cancel", mysbx::sig::TERM);
}

#[test]
fn waited_task_cleans_up_on_hangup() {
    check_cancellation("task-hangup", mysbx::sig::HUP);
}

fn check_cancellation(name: &str, signal: i32) {
    let Some(sleep) = sandbox_sleep() else { return };
    let (inv, dir) = fixture_task(name, &format!("exec {} 10", sleep.display()));
    let mut child = task_cmd(&inv, &["--wait", "--prompt", "test"])
        .env("XDG_RUNTIME_DIR", &inv.home)
        .spawn()
        .unwrap();
    wait_until_running(&dir);
    let root = inv.home.join("mysbx-once").join(child.id().to_string());
    assert!(root.is_dir());
    unsafe { libc_kill(child.id(), signal) };
    assert_eq!(child.wait().unwrap().code(), Some(128 + signal));
    assert_eq!(mysbx::task::status(&dir).unwrap(), "cancelled");
    assert!(!root.exists());
}

#[test]
fn hangup_during_task_setup_does_not_launch_the_backend() {
    let (inv, dir) = fixture_task("task-setup-hup", ": > ../launched");
    let base = inv.cwd.parent().unwrap();
    let mut cmd = task_cmd(&inv, &["--wait", "--verbose", "--prompt", "test"]);
    let keygen = doctor_stub(
        base,
        "hangup-keygen",
        r#"kill -HUP "$PPID"; exec ../fake-keygen/ssh-keygen "$@""#,
    );
    // The terminal is gone, not just the signal delivered. Force write
    // errors even when the test runner still has a working terminal.
    let full = fs::OpenOptions::new()
        .write(true)
        .open("/dev/full")
        .unwrap();
    cmd.env("MYSBX_SSH_KEYGEN", keygen)
        .env("XDG_RUNTIME_DIR", base)
        .stdout(full.try_clone().unwrap())
        .stderr(full);
    assert_eq!(cmd.status().unwrap().code(), Some(129));
    assert_eq!(mysbx::task::status(&dir).unwrap(), "cancelled");
    assert!(!base.join("launched").exists());
    assert_eq!(fs::read_dir(base.join("mysbx-once")).unwrap().count(), 0);
}

#[test]
fn task_refusal_with_unwritable_stderr_still_cleans_up() {
    let (inv, dir) = fixture_task("task-no-egress", "exit 0");
    fs::write(
        inv.xdg.join("mysbx/config.toml"),
        "default-agent = \"pi\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let status = task_cmd(&inv, &["--wait", "--prompt", "test"])
        .env("XDG_RUNTIME_DIR", &inv.home)
        .stderr(fs::File::open("/dev/null").unwrap())
        .status()
        .unwrap();
    assert_eq!(status.code(), Some(70));
    assert_eq!(
        fs::read_dir(inv.home.join("mysbx-once")).unwrap().count(),
        0
    );
    assert!(!dir.join("status.json").exists());
}

#[test]
fn waited_task_survives_a_closed_diagnostic_pipe() {
    let (inv, dir) = fixture_task("task-closed-pipe", "exit 0");
    let (reader, writer) = std::io::pipe().unwrap();
    drop(reader);
    let status = task_cmd(&inv, &["--wait", "--prompt", "test"])
        .stdout(writer)
        .status()
        .unwrap();
    assert_eq!(status.code(), Some(0));
    assert_eq!(mysbx::task::status(&dir).unwrap(), "completed");
}

#[test]
fn closing_the_terminal_records_cancellation_and_removes_task_state() {
    let Some(sleep) = sandbox_sleep() else { return };
    let Some((master, _slave)) = open_test_pty() else {
        return;
    };
    // Only the parent may keep the master open across exec (CLOEXEC).
    let tty = master.try_clone().unwrap();
    drop(master);
    let (inv, dir) = fixture_task("task-close-tty", &format!("exec {} 10", sleep.display()));
    let mut cmd = task_cmd(&inv, &["--wait", "--prompt", "test"]);
    cmd.env("XDG_RUNTIME_DIR", &inv.home);
    unsafe { set_session_with_pty(&mut cmd, tty.as_raw_fd()) };
    let mut child = cmd.spawn().unwrap();
    wait_until_running(&dir);
    let root = inv.home.join("mysbx-once").join(child.id().to_string());
    assert!(root.is_dir());
    drop(tty);
    assert_eq!(child.wait().unwrap().code(), Some(129));
    assert_eq!(mysbx::task::status(&dir).unwrap(), "cancelled");
    assert!(!root.exists());
}

fn wait_until_running(dir: &Path) {
    for _ in 0..200 {
        if mysbx::task::status(dir).as_deref().ok() == Some("running") {
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    assert_eq!(mysbx::task::status(dir).unwrap(), "running");
}

#[test]
fn waited_task_times_out() {
    let Some(sleep) = sandbox_sleep() else { return };
    let (inv, dir) = fixture_task("task-timeout", &format!("exec {} 10", sleep.display()));
    let (code, _, err) = run_command(task_cmd(
        &inv,
        &["--wait", "--prompt", "test", "--timeout", "1"],
    ));
    assert_eq!(code, 124, "{err}");
    assert_eq!(mysbx::task::status(&dir).unwrap(), "timed-out");
}

#[test]
fn task_argv_and_dry_run() {
    let (inv, dir) = fixture_task("task-argv", "exit 1");
    let (code, out, err) = run_command(task_cmd(
        &inv,
        &["--wait", "--dry-run", "--pi", "--prompt", "--hi $(false)"],
    ));
    assert_eq!(code, 0, "{err}");
    let input = inv.cwd.parent().unwrap().join("inputs");
    assert!(
        out.contains(&format!("--ro-bind\n{0}\n{0}\n", input.display())),
        "{out}"
    );
    assert!(
        out.contains(&format!("--bind\n{0}\n{0}\n", dir.display())),
        "{out}"
    );
    assert!(
        out.contains(&format!(
            "MYSBX_TASK_PROMPT_FILE\n{0}/prompt.md\n--chdir\n{0}\n--\npi\n--offline\n-p\nComplete",
            dir.display()
        )),
        "{out}"
    );
    assert!(out.contains("--die-with-parent\n"), "{out}");
    assert!(out.ends_with("--hi $(false)\n"));
    assert_eq!(fs::read_dir(dir).unwrap().count(), 0);
}

#[test]
fn task_refusals_leave_no_files() {
    let (inv, dir) = fixture_task("task-refusals", "exit 0");
    for (flag, value, expected) in [
        ("--rw", "../inputs", 2),
        ("--ro", "~/work here", 70),
        ("--agent", "other", 70),
        ("--prompt-file", "text", 2),
        ("--backend", "krun", 70),
    ] {
        let (code, _, err) =
            run_command(task_cmd(&inv, &["--wait", "--prompt", "test", flag, value]));
        assert_eq!(code, expected, "{flag}: {err}");
    }
    assert_eq!(fs::read_dir(dir).unwrap().count(), 0);
    let tmp = "/tmp/mysbx-task-protected-test";
    let _ = fs::create_dir_all(tmp);
    let mut protected = spawn_with_args(
        &inv,
        &[
            "task",
            "--wait",
            "--dry-run",
            "--prompt",
            "test",
            "--dir",
            tmp,
        ],
    );
    protected.env("MYSBX_BWRAP", inv.cwd.parent().unwrap().join("bwrap"));
    let (code, _, err) = run_command(protected);
    assert_eq!(code, 70, "{err}");
    assert!(err.contains("protected sandbox path"), "{err}");
    let _ = fs::remove_dir(tmp);
}

#[test]
fn waited_task_records_failure_and_logs_both_streams() {
    let (inv, dir) = fixture_task("task-wait", "echo out; echo err >&2; exit 9");
    fs::write(inv.cwd.join("prompt"), "line 1\nline 2").unwrap();
    let (code, _, err) = run_command(task_cmd(&inv, &["--wait", "--prompt-file", "prompt"]));
    assert_eq!(code, 1, "{err}");
    assert_eq!(mysbx::task::status(&dir).unwrap(), "failed");
    assert_eq!(
        fs::read_to_string(dir.join("log.txt")).unwrap(),
        "out\nerr\n"
    );
    assert!(fs::read_to_string(dir.join("prompt.md"))
        .unwrap()
        .ends_with("line 1\nline 2"));
    assert!(!dir
        .parent()
        .unwrap()
        .parent()
        .unwrap()
        .join("repo.mysbx")
        .exists());
}

fn fixture_toml(name: &str, script: &str) -> (Invocation, PathBuf, PathBuf) {
    let (inv, dir) = fixture_task(name, script);
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let bundle = base.join("bundle");
    fs::create_dir_all(bundle.join("inputs")).unwrap();
    fs::create_dir(&bundle.join("output")).unwrap();
    fs::write(bundle.join("instructions.md"), "Complete the task.").unwrap();
    let toml = bundle.join("task.toml");
    fs::write(
        &toml,
        r#"agent = "pi"
dir = "output"
ro = ["inputs"]
prompt-file = "instructions.md"
"#,
    )
    .unwrap();
    (inv, dir, toml)
}
fn toml_cmd(inv: &Invocation, toml: &Path) -> Command {
    let base = inv.cwd.parent().unwrap();
    let mut cmd = spawn_with_args(inv, &["task", "--toml", toml.to_str().unwrap()]);
    cmd.env("MYSBX_BWRAP", base.join("bwrap"))
        .env("MYSBX_AGENT_NAMES", "pi other")
        .env("MYSBX_AGENTS_FILE", base.join("agents.toml"))
        .env("MYSBX_SSH_KEYGEN", fake_ssh_keygen(base));
    cmd
}

#[test]
fn toml_task_runs_from_a_relocated_bundle_without_a_repository() {
    let (inv, _dir, toml) = fixture_toml("toml-relocate", "exit 0");
    let base = inv.cwd.parent().unwrap();
    let moved = base.join("moved-bundle");
    let elsewhere = base.join("toml-elsewhere");
    fs::create_dir(&elsewhere).unwrap();
    fs::rename(base.join("bundle"), &moved).unwrap();
    let mut cmd = toml_cmd(&inv, &moved.join("task.toml"));
    cmd.current_dir(&elsewhere);
    let (code, out, err) = run_command(cmd);
    assert_eq!(code, 0, "{err}");
    assert_eq!(
        out.trim(),
        moved.join("output/status.json").to_str().unwrap()
    );
    for _ in 0..100 {
        if mysbx::task::status(&moved.join("output")).unwrap() != "running" {
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
    assert_eq!(
        mysbx::task::status(&moved.join("output")).unwrap(),
        "completed"
    );
    assert!(!base.join("bundle").exists());
}

#[test]
fn toml_task_rejects_any_cli_parameters() {
    let (inv, _dir, toml) = fixture_toml("toml-exclusive", "exit 0");
    let path = toml.to_str().unwrap();
    for args in [
        vec!["task", "--toml", path, "--wait"],
        vec!["task", "--wait", "--toml", path],
        vec!["task", "--toml", path, "--agent", "other"],
        vec!["--verbose", "task", "--toml", path],
        vec!["task", "--toml", path, "--dry-run"],
    ] {
        let mut cmd = spawn_with_args(&inv, &args);
        let base = inv.cwd.parent().unwrap();
        cmd.env("MYSBX_BWRAP", base.join("bwrap"));
        let (code, _, _) = run_command(cmd);
        assert_eq!(code, 2, "{args:?}");
    }
}

#[test]
fn toml_dry_run_prints_resolved_argv_without_creating_files() {
    let (inv, _dir, toml) = fixture_toml("toml-dry", "exit 0");
    let out = fs::read_to_string(&toml)
        .unwrap()
        .replace("dir = \"output\"", "dir = \"output\"\ndry-run = true");
    fs::write(&toml, out).unwrap();
    let (code, out, err) = run_command(toml_cmd(&inv, &toml));
    assert_eq!(code, 0, "{err}");
    let bundle = toml.parent().unwrap();
    assert!(out.contains(&format!(
        "--ro-bind\n{0}\n{0}\n",
        bundle.join("inputs").display()
    )));
    assert!(out.contains(&format!(
        "--bind\n{0}\n{0}\n",
        bundle.join("output").display()
    )));
    assert!(out.contains("Complete the task."));
    assert!(!out.contains(&format!("--bind\n{0}\n{0}\n", inv.cwd.display())));
    assert!(!out.contains("__worktrees"));
    assert_eq!(fs::read_dir(bundle.join("output")).unwrap().count(), 0);
}

#[test]
fn toml_dry_run_does_not_depend_on_the_invocation_directory() {
    let (inv, _dir, toml) = fixture_toml("toml-cwd", "exit 0");
    let content = fs::read_to_string(&toml)
        .unwrap()
        .replace("dir = \"output\"", "dir = \"output\"\ndry-run = true");
    fs::write(&toml, content).unwrap();
    let base = inv.cwd.parent().unwrap();
    let one = base.join("cwd-one");
    let two = base.join("cwd-two");
    fs::create_dir(&one).unwrap();
    fs::create_dir(&two).unwrap();
    let mut cmd_one = toml_cmd(&inv, &toml);
    cmd_one.current_dir(&one);
    let mut cmd_two = toml_cmd(&inv, &toml);
    cmd_two.current_dir(&two);
    let (code_one, out_one, err_one) = run_command(cmd_one);
    let (code_two, out_two, err_two) = run_command(cmd_two);
    assert_eq!(code_one, 0, "{err_one}");
    assert_eq!(code_two, 0, "{err_two}");
    assert_eq!(out_one, out_two);
    assert!(!out_one.contains(one.to_str().unwrap()));
    assert!(!out_one.contains(two.to_str().unwrap()));
}

#[test]
fn toml_task_creates_a_missing_output_directory_on_demand() {
    let (inv, _dir, toml) = fixture_toml("toml-create-dir", "exit 0");
    let bundle = toml.parent().unwrap();
    fs::remove_dir_all(bundle.join("output")).unwrap();
    fs::write(
        &toml,
        r#"agent = "pi"
dir = "created/nested/output"
ro = ["inputs"]
prompt = "x"
"#,
    )
    .unwrap();
    let output = bundle.join("created/nested/output");
    let (code, out, err) = run_command(toml_cmd(&inv, &toml));
    assert_eq!(code, 0, "{err}");
    assert_eq!(out.trim(), output.join("status.json").to_str().unwrap());
    for _ in 0..100 {
        if mysbx::task::status(&output).unwrap() != "running" {
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
    assert_eq!(mysbx::task::status(&output).unwrap(), "completed");
}

#[test]
fn toml_task_creates_the_output_directory_only_after_validation() {
    let (inv, _dir, toml) = fixture_toml("toml-create-refusal", "exit 0");
    let bundle = toml.parent().unwrap();
    fs::remove_dir_all(bundle.join("output")).unwrap();
    fs::write(
        &toml,
        r#"agent = "pi"
dir = "not-created/output"
ro = ["missing-input"]
prompt = "x"
"#,
    )
    .unwrap();
    let (code, _, err) = run_command(toml_cmd(&inv, &toml));
    assert_eq!(code, 70, "{err}");
    assert!(!bundle.join("not-created").exists());
}

#[test]
fn toml_supervisor_refuses_a_digest_mismatch() {
    let (inv, _dir, toml) = fixture_toml("toml-digest", "exit 0");
    let output = toml.parent().unwrap().join("output");
    let (caller, supervisor) = std::os::unix::net::UnixStream::pair().unwrap();
    let mut cmd = toml_cmd(&inv, &toml);
    cmd.env("MYSBX_TASK_DIR", output.to_str().unwrap())
        .env("MYSBX_TASK_DIGEST", "stale")
        .stdin(std::os::fd::OwnedFd::from(supervisor))
        .stderr(std::process::Stdio::piped());
    let out = cmd.output().unwrap();
    drop(caller);
    assert_eq!(out.status.code(), Some(70));
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(
        err.contains("task description changed during startup"),
        "{err}"
    );
}

#[test]
fn toml_rejects_invalid_schema_with_usage_exit() {
    let (inv, _dir, toml) = fixture_toml("toml-schema", "exit 0");
    let output = toml.parent().unwrap().join("output");
    for content in [
        "dir = \"output\"\nprompt = \"x\"\nwrong = 1\n",
        "dir = \"../escape\"\nprompt = \"x\"\n",
        "dir = \"\"\nprompt = \"x\"\n",
    ] {
        fs::write(&toml, content).unwrap();
        let (code, _, err) = run_command(toml_cmd(&inv, &toml));
        assert_eq!(code, 2, "{content}: {err}");
        assert_eq!(fs::read_dir(&output).unwrap().count(), 0);
    }
}

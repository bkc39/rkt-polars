use super::*;
use std::os::unix::fs::OpenOptionsExt;

const PIPED: &[u8] = b"a,b\n1,2\n# c\n3,4\n";

fn read_through_a_fifo(
    csv: &Csv,
    path: &Path,
    text: &'static [u8],
) -> Option<Outcome> {
    let name = cstr(path.to_str().unwrap());
    if unsafe { libc::mkfifo(name.as_ptr(), 0o600) } != 0 {
        eprintln!(
            "skipped: mkfifo failed: {}",
            std::io::Error::last_os_error()
        );
        return None;
    }
    let writer = {
        let path = path.to_path_buf();
        std::thread::spawn(move || std::fs::write(path, text))
    };
    let got = csv.read_outcome(path);
    let unblock = std::fs::OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NONBLOCK)
        .open(path);
    let _ = writer.join();
    drop(unblock);
    Some(got)
}

#[test]
fn a_named_pipe_reads_eagerly_whatever_the_keywords() {
    let dir = tempfile::tempdir().expect("tempdir");
    let file = write(dir.path(), "file.csv", PIPED);
    let mut n_rows = commented_csv("#");
    n_rows.options.has_n_rows = true;
    n_rows.options.n_rows = 1;
    let mut plain_n_rows = Csv::default();
    plain_n_rows.options.has_n_rows = true;
    plain_n_rows.options.n_rows = 2;
    for (i, (label, csv, height)) in [
        ("no keywords", Csv::default(), 3),
        ("a comment prefix", commented_csv("#"), 2),
        ("n-rows", plain_n_rows, 2),
        ("a comment prefix and n-rows", n_rows, 1),
    ]
    .into_iter()
    .enumerate()
    {
        let Some(got) = read_through_a_fifo(
            &csv,
            &dir.path().join(format!("p{}.csv", i)),
            PIPED,
        ) else {
            return;
        };
        let expected = csv.read(&file);
        assert_eq!(expected.height(), height, "{}: the file", label);
        assert!(
            same_outcome(&got, &Ok(expected)),
            "{}: the pipe reads as the file does: {:?}",
            label,
            got.map(|df| df.shape())
        );
    }
}

#[test]
fn a_named_pipe_reads_a_selection() {
    let dir = tempfile::tempdir().expect("tempdir");
    for (i, (columns, expected)) in [
        (Picked::names(&["b"]), Ok(vec!["b"])),
        (Picked::Indices(vec![-1, 0]), Ok(vec!["a", "b"])),
        (Picked::names(&[]), Ok(vec![])),
        (
            Picked::Indices(vec![2]),
            Err("column index 2 is out of range for 2 columns"),
        ),
        (Picked::names(&["z"]), Err("columns not in the file: \"z\"")),
    ]
    .into_iter()
    .enumerate()
    {
        let csv = Csv {
            columns,
            ..Default::default()
        };
        let path = dir.path().join(format!("s{}.csv", i));
        let Some(got) = read_through_a_fifo(&csv, &path, PIPED) else {
            return;
        };
        let names = got.as_ref().map(column_names).map_err(String::as_str);
        assert_eq!(names, expected);
    }
}

/// A pipe is read once, so its other columns are parsed before they are
/// dropped; a file's are not.
#[test]
fn a_named_pipe_parses_the_columns_it_drops() {
    let dir = tempfile::tempdir().expect("tempdir");
    let csv = Csv {
        columns: Picked::Indices(vec![-1]),
        ..Default::default()
    };
    let ragged: &[u8] = b"a,b\n1,2,3\n4,5,6\n";
    let file = write(dir.path(), "ragged.csv", ragged);
    assert_eq!(column_names(&csv.read(&file)), ["b"]);
    let pipe = dir.path().join("pipe.csv");
    let Some(got) = read_through_a_fifo(&csv, &pipe, ragged) else {
        return;
    };
    let reason = got.unwrap_err();
    assert!(reason.contains("found more fields"), "{reason}");
}

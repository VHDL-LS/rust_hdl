use std::hint::black_box;

use criterion::{criterion_group, criterion_main, BenchmarkId, Criterion, Throughput};
use vhdl_syntax::latin_1::Latin1String;

fn latin1_convert(c: &mut Criterion) {
    let mut group = c.benchmark_group("Latin1 conversion");

    // Short identifiers and longer report text exercise both the borrowed ASCII
    // and allocating non-ASCII paths of to_str().
    for (name, text) in [
        ("ascii_identifier", "temperature_sensor".to_owned()),
        ("latin1_identifier", "température_sensor".to_owned()),
        ("ascii_text", "Temperature: 25 C; limit: 30 C. ".repeat(16)),
        ("latin1_text", "Température: 25°C; limit: 30°C. ".repeat(16)),
    ] {
        let latin1 = Latin1String::from_utf8(&text).unwrap();

        group.throughput(Throughput::Bytes(text.len() as u64));
        group.bench_function(BenchmarkId::new("from_utf8", name), |b| {
            b.iter(|| Latin1String::from_utf8(black_box(text.as_str())).unwrap())
        });

        group.throughput(Throughput::Bytes(latin1.len() as u64));
        group.bench_function(BenchmarkId::new("to_str", name), |b| {
            b.iter(|| black_box(&latin1).to_str())
        });
    }
    group.finish();
}

criterion_group!(benches, latin1_convert);
criterion_main!(benches);

# コンパイル性能の測定

リポジトリのルートから、Linux で GNU `time` と `timeout` を使って実行します。

```sh
cargo build --release -p origlang-cli --example measure_compile
bash package/origlang-testsuite/perf/run.sh \
    ./target/release/examples/measure_compile /tmp/origlang-perf 30s 67108864
```

`compile/positive/perf` の既存入力を個別プロセスでコンパイルします。既定値は入力ごとに 30 秒、コンパイラのスレッドに要求するスタックサイズは 64 MiB です。

`results.tsv` に成否、終了コード、要求したスタックサイズ、ピーク RSS、処理段階ごとの時間を記録します。字句解析の時間にはトークン列の構築を含みます。ブロック内の IR 最適化は lowering の時間に含まれます。時間の単位はミリ秒、RSS の単位は KiB です。最後まで測定できなかった段階は `NA` になります。入力ごとの標準エラーも同じ出力先に保存されます。

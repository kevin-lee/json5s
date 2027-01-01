# Benchmarks

This module measures how fast json5s reads and writes strings and numbers, how fast it skips 512 order documents and reads them with a lookup for each key, and how fast the frozen prototype reads and writes them. The library has no fast decoder for whole documents yet. Most of it runs on the Java Virtual Machine (JVM). A small part runs on Node.js (see "Run the benchmark for Node.js"). The module is not published.

## Run them

```sh
modules/bench/run.sh
```

The script builds the benchmarks and stops sbt. Then it measures every candidate in five rounds. In each round, each document form of each candidate gets a new JVM, and the round starts with the next candidate. At the end it prints a table with the best and the median value in nanoseconds, and the bytes that it allocates. For `ReadString` and `WriteString`, the values are for one string. For `ReadInt`, `ReadLong`, `ReadDouble`, `WriteInt`, `WriteLong` and `WriteDouble`, they are for one number. For the other operations, they are for one document.

- The best value is the best iteration of all rounds.
- The median is the median of the best iterations of the rounds. When it is far above the best value, something disturbed the run.

The numbers are only valid when nothing else uses the machine. Close other programs, and do not run sbt or tests at the same time.

| Option | Meaning |
|---|---|
| `--rounds <number>` | The number of rounds. The default is 5. |
| `--java-home <folder>` | The Java version to measure. You can repeat it. The default is the version that runs the script. |
| `--candidate <name>` | Measure only this candidate. You can repeat it. The default is all candidates. |
| `--operation <name>` | Measure only this operation: `Read`, `ReadByName`, `ReadByNameJson5`, `ReadDouble`, `ReadInt`, `ReadJson5`, `ReadLong`, `ReadString`, `Skip`, `SkipJson5`, `Write`, `WriteDouble`, `WriteInt`, `WriteLong` or `WriteString`. You can repeat it. The default is all operations. |

The environment variable `SCALA_VERSION` selects the Scala version, `2.13` or `3`. The default is `3`.

```sh
modules/bench/run.sh --rounds 2 --candidate baseline --candidate baseline-flag \
  --java-home "$HOME/.sdkman/candidates/java/21.0.13.1+2-tem"
```

This command compares the string reader with the prototype:

```sh
modules/bench/run.sh --operation ReadString --candidate json5s --candidate baseline
```

This one compares the number reader with it:

```sh
modules/bench/run.sh --operation ReadInt --operation ReadLong --operation ReadDouble \
  --candidate json5s --candidate baseline
```

This one compares the number writer with it. Both candidates write the same bytes into an array that is large enough, and nothing checks its size:

```sh
modules/bench/run.sh --operation WriteInt --operation WriteLong --operation WriteDouble \
  --candidate json5s --candidate baseline
```

This one compares the string writer with it. Both candidates check the space once for each string, and they write the same bytes:

```sh
modules/bench/run.sh --operation WriteString --candidate json5s --candidate baseline
```

This one compares both with the JVM flag:

```sh
modules/bench/run.sh --operation WriteString --candidate json5s-flag --candidate baseline-flag
```

This one compares white space, objects, arrays, keys and skipping with it:

```sh
modules/bench/run.sh --operation Skip --operation SkipJson5 --operation ReadByName --operation ReadByNameJson5 \
  --candidate json5s --candidate baseline
```

`Skip` skips the whole document as one value. `ReadByName` reads an order with the general methods only: it looks up each key by its name, and the decoder (`OrderByName`) is the same for both candidates. The operations with `Json5` in their name use the rules of JSON5. They also read compact and pretty-printed JSON, so the table shows what these rules cost.

Four candidates are always there. `json5s` is the library, and `baseline` is the frozen prototype. `json5s-flag` and `baseline-flag` are the same code with the JVM flag `--add-opens=java.base/java.lang=ALL-UNNAMED`. In the library, the flag changes only how strings are written.

To look at one benchmark with all options of the Java Microbenchmark Harness (JMH), use sbt. This command measures one JSON5 feature:

```sh
sbt "benchJVM/Jmh/run -p kind=json5-comments BaselineReadJson5Bench"
```

`DocumentForm` has the names of all document forms, `StringForm` has the names of all kinds of strings, and `NumberForm` has the names of all kinds of numbers.

## Run the benchmark for Node.js

```sh
modules/bench/run-js.sh
```

The script links the benchmark with full optimization and measures the library and the frozen prototype for Scala.js in five rounds. Each measurement is a new process. The prototype returns strings and has no writer object, so the encoder and the decoder are not the same code for both. Node.js 22 or later must be on the path.

| Operation | What it measures, for one order |
|---|---|
| `ReadString`, `ReadBytes` | Read a string, or bytes that become a string first |
| `WriteString` | Write, and do not look at the text. The engine has not joined the pieces yet. |
| `WriteStringAndUseIt` | Write, and look at one character. Now the engine joins the pieces. |
| `WriteBytes` | Write, and make bytes |

The first argument is the number of rounds, and the others select operations:

```sh
modules/bench/run-js.sh 2 ReadString ReadBytes
```

## Do not change these parts

New numbers compare with old numbers only when these parts stay the same:

- `json5s.bench.baseline`, the frozen prototype for the JVM, and the one for Scala.js in `js/`. The lint rules skip this package. Do not fix or speed up this code.
- The documents. `DocumentFormSpec` compares their bytes with the documents of the design.
- The strings of `StringForm`. `ReadStringBenchSpec` compares a hash of them.
- The numbers of `NumberForm`. `ReadNumberBenchSpec` compares a hash of them.
- The settings of `OrderBench`: the number and the length of the iterations, and the JVM options.

## Add your own candidates

Git ignores the folder `modules/bench/local/`. Put other libraries there when you want to compare with them. Do not commit their names or their adapters. All files are optional:

| File | Content |
|---|---|
| `libraries.txt` | One library per line, for example `org.example %% library % 1.2.3`. Use `%` in place of `%%` for a Java library. |
| `candidates.txt` | One candidate per line: its name, a class prefix and more JVM options, with spaces between them. |
| `src/` | The Scala and Java sources of the adapters. |

A line that starts with `#` is a comment. The lint rules, the compiler warnings and the format check skip the folder.

An adapter is one class for each benchmark. This one reads strict JSON:

```scala
package local

import json5s.bench.OrderReadBench
import json5s.bench.baseline.Order

class ExampleReadBench extends OrderReadBench {
  override protected def readOrder(bytes: Array[Byte]): Order = ??? // call the library here
}
```

The name of a class is the class prefix and one of 15 endings. A candidate can leave out the benchmarks that its library does not support.

| Ending | Class to extend | Method to write |
|---|---|---|
| `ReadBench` | `OrderReadBench` | `readOrder` |
| `ReadByNameBench` | `OrderReadByNameBench` | `readOrder` |
| `ReadByNameJson5Bench` | `OrderReadByNameJson5Bench` | `readOrder` |
| `ReadDoubleBench` | `ReadDoubleBench` | `load` and `readDouble` |
| `ReadIntBench` | `ReadIntBench` | `load` and `readInt` |
| `ReadJson5Bench` | `OrderReadJson5Bench` | `readOrder` |
| `ReadLongBench` | `ReadLongBench` | `load` and `readLong` |
| `ReadStringBench` | `ReadStringBench` | `load` and `readString` |
| `SkipBench` | `OrderSkipBench` | `skipOrder` |
| `SkipJson5Bench` | `OrderSkipJson5Bench` | `skipOrder` |
| `WriteBench` | `OrderWriteBench` | `writeOrder` |
| `WriteDoubleBench` | `WriteDoubleBench` | `writeDouble` |
| `WriteIntBench` | `WriteIntBench` | `writeInt` |
| `WriteLongBench` | `WriteLongBench` | `writeLong` |
| `WriteStringBench` | `WriteStringBench` | `start`, `writeString` and `result` |

This line in `candidates.txt` adds the class above:

```
example local.Example
```

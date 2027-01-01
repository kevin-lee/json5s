package json5s

import json5s.internal.Rules

/** Reads and writes JSON5 1.0.0. It has the methods of [[Json]] and uses the same codecs.
  *
  * Each JSON document is a JSON5 document too. The text that it writes has quoted keys, as in JSON. Only `NaN`, `Infinity`
  * and `-Infinity` are not JSON.
  */
object Json5 extends JsonMethods(Rules.json5, ReadOptions.json5)

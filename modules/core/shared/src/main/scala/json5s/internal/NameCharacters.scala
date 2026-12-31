package json5s.internal

import java.util.Base64

/** The characters that a JSON5 key without quotes can have. It is an `IdentifierName` of ECMAScript 5.1.
  *
  * The table is the one of Unicode 16, from Java 25. The library has its own table, because the platforms do not agree:
  * Scala Native 0.5.14 knows about 500 letters less than Java 17. So a document gives the same result everywhere.
  *
  * ECMAScript 5.1 looks at 16-bit units. So a character above U+FFFF, which has two of them, is never a part of a name.
  */
private[json5s] object NameCharacters {

  /** A letter, `$` or `_`. */
  def isStart(character: Char): Boolean = has(starts, character)

  /** A character after the first one. It can also be a digit, a combining mark, a connector such as U+203F, or a joiner
    * (U+200C and U+200D).
    */
  def isPart(character: Char): Boolean = has(parts, character)

  /** One bit for each character. */
  private lazy val starts: Array[Long] = decode(Start)
  private lazy val parts: Array[Long]  = decode(Part)

  private def has(bits: Array[Long], character: Char): Boolean = (bits(character >> 6) >>> (character & 63) & 1L) != 0L

  /** @param lowest the lowest kind that sets the bit */
  private def decode(lowest: Int): Array[Long] = {
    val runs      = Base64.getMimeDecoder.decode(Text)
    val bits      = new Array[Long](1024)
    var character = 0
    var p         = 0
    while (p < runs.length) {
      var run   = 0
      var shift = 0
      while (runs(p) < 0) {
        run |= (runs(p) & 0x7f) << shift
        shift += 7
        p += 1
      }
      run |= runs(p) << shift
      p += 1
      val end   = character + (run >>> 2)
      while (character < end) {
        if ((run & 3) >= lowest) bits(character >> 6) |= 1L << (character & 63)
        character += 1
      }
    }
    bits
  }

  final private val Part  = 1
  final private val Start = 2

  /** The kinds of all characters up to U+FFFF, as Base64. Each run of characters of one kind is the number `length * 4 +
    * kind`, with 7 bits per byte and the lowest bits first. The kind is 0 for a character that no name has, 1 for one
    * that a name has only after its first character, and 2 for one that can also be the first. `NameCharacterTableSpec`
    * makes this text from the tables of Java.
    */
  final private val Text = """
kAEGLCkcahAGBGq8AQYoBhAGFF4EfgSqDhAyOBYcBgQGRMEDFgQKCBIEBhgGBA4EBgRSBM4CBK4EBBUImgUEmgEIBhimASC1AQQF
BAkECQQFIG4QEnQtFK4BfRAKBY4DBAYdCBkKCQQRCikOCAZABgV6bQjmAi0GOCmGASUKEAYIBQhaEQYlBg0GFUhmDRAuFGIEGiAl
qgFhBIUB2gENBkkGHSoJCCkEQg0EIggKCFoEHgQGDBIIBQYdCAkIDQYgBRAKBA4JCCkKKAYEBQgNBBoQCghaBB4ECgQKBAoIBQQV
EAkIDQwFHBIEBhwxDgUsDQQmBA4EWgQeBAoEFggFBiEEDQQNCAY8CgkIKSQGGQQNBCIICghaBB4ECgQWCAUGHQgJCA0cDRAKBA4J
CCkEBkAFBgQaDA4EEgwKBAYECgwKDA4MMhAVDA0EEQgGGAU4KUAVIgQOBF4EQggFBh0EDQQRHAkEDggGCAoJCClABg0EIgQOBF4E
KgQWCAUGHQQNBBEcCRgKBAoJCCkECgUwESYEDgSmAQkGHQQNBBEGFA4FHA4JCCkoGgQNBEoMYgQmBAYIHgwFEBkEBQQhGCkICTTC
AQUKHRQeIQQpnAEKBAYEFgRiBAYEKgUKJQYIFgQGBB0EKQgSgAEGXAkYKSwFBAUEBRAJIgSSARBRBAkWLQSRASQF5AGuAVEGKRga
ERINBg0KHQ4RNjEGPQiaAQQGFAYIrgEEtgoEEggeBAYEEgimAQQSCIYBBBIIHgQGBBIIPgTmAQQSCI4CCA2AAUJA2gIIGgyyEwhG
BGoUrgIMLhxKESRODSxKCTA2BA4ECTDSAYEBDAYQBgUIKYQBDQQtGOYCHBYJigEFBhSaAih+BDEQMSgpeggWLLIBEGoYKZgBXhUQ
1gEpBHUILRgpNAYgOQRBxAEVvgFFIgwpRCUwDXo1CimyATkwkgFRICkMDimSAQguFK4BCA5ADQRVEgUaBQoNBhSCBoEC2ggIGgia
AQgaCCIEBgQGBAYEfgjWAQQeBAYMDgQeDBIIGhA2FA4EHjwJxAEJTAVwBjQGQDbMATUQBQwxRAYQBggqBAYMFhgGBAYEBgQSBC4I
EhQWEAZEpgHcU5YHGBINCjCaAQQGFAYI4gEcBjwFXiQeBB4EHgQeBB4EHgQeBB4EgQG8AQbUDg5kJhkEFggWENoCCAkIDgTqAgQS
FK4BBPoCRIIBwAFCgBCCzgGAAra0BYwCugEItggMQikKUL4BBRApBH4JwgIJlAEmCJ4DCI4CCAoEBgQiVEIFDgUSBV4VEAVM0gEw
CcoBSSgpGEkaDAYECi1yIQheNTB2DBG+ATk4BikYFgUqKRYEpgE5JA4FIgkIKRheDAYNygEFBg0KCRYJBgUGYA4ILhUIDgkoGgga
CBokHgQeBK4BBDoYzgMhBAkIKRiS3QIwXhDGAZCIAroLCKoDmAEeMBYUBgUqBDYEFgQGBAoECgSyA4QBrgtIggII2gGgATIQQUBB
DAlgDYABFgSeBEwpHGoQBQRqLOYCDBoIGggaCA6MAQ==
"""

}

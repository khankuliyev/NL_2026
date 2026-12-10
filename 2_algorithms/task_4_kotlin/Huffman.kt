import java.io.File
import java.util.PriorityQueue

// Порядковый номер разрешает равенство частот одинаковым образом при каждом запуске.
data class Node(val frequency: Int, val order: Int, val symbol: Int? = null,
                val left: Node? = null, val right: Node? = null)

fun buildTree(frequencies: Map<Int, Int>): Node? {
    val queue = PriorityQueue(compareBy<Node> { it.frequency }.thenBy { it.order })
    var order = 0
    for ((symbol, frequency) in frequencies.toSortedMap())
        queue.add(Node(frequency, order++, symbol))
    while (queue.size > 1) {
        val left = queue.remove()
        val right = queue.remove()
        queue.add(Node(left.frequency + right.frequency, order++, left = left, right = right))
    }
    return queue.poll()
}

fun makeCodes(root: Node?): Map<Int, String> {
    val codes = mutableMapOf<Int, String>()
    fun visit(node: Node, prefix: String) {
        if (node.symbol != null) codes[node.symbol] = prefix.ifEmpty { "0" }
        else {
            visit(node.left!!, prefix + "0")
            visit(node.right!!, prefix + "1")
        }
    }
    if (root != null) visit(root, "")
    return codes
}

fun encode(symbols: IntArray, codes: Map<Int, String>): Pair<ByteArray, Int> {
    val bits = symbols.fold(0) { sum, symbol -> sum + codes.getValue(symbol).length }
    val bytes = ByteArray((bits + 7) / 8)
    var index = 0
    for (symbol in symbols) for (bit in codes.getValue(symbol)) {
        if (bit == '1') bytes[index / 8] =
            (bytes[index / 8].toInt() or (1 shl (7 - index % 8))).toByte()
        index++
    }
    return bytes to bits
}

fun decode(bytes: ByteArray, bits: Int, root: Node?): String {
    if (root == null) return ""
    val result = StringBuilder()
    if (root.symbol != null) {
        repeat(bits) { result.appendCodePoint(root.symbol) }
        return result.toString()
    }
    var node = root
    for (i in 0 until bits) {
        val bit = (bytes[i / 8].toInt() ushr (7 - i % 8)) and 1
        node = if (bit == 0) node!!.left else node!!.right
        if (node!!.symbol != null) {
            result.appendCodePoint(node.symbol!!)
            node = root
        }
    }
    return result.toString()
}

fun label(symbol: Int): String = when (symbol) {
    10 -> "\\n"; 13 -> "\\r"; 9 -> "\\t"; 32 -> "пробел"
    else -> String(Character.toChars(symbol))
}

fun main(args: Array<String>) {
    if (args.size != 1) {
        System.err.println("Использование: java -jar huffman.jar <файл.txt>")
        return
    }
    val text = try { File(args[0]).readText(Charsets.UTF_8) } catch (e: Exception) {
        System.err.println("Ошибка чтения файла: ${e.message}")
        return
    }
    val symbols = text.codePoints().toArray()
    val frequencies = symbols.toList().groupingBy { it }.eachCount()
    val root = buildTree(frequencies)
    val codes = makeCodes(root)
    val (bytes, bits) = encode(symbols, codes)
    println("Символ | Частота | Код")
    for ((symbol, frequency) in frequencies.toSortedMap())
        println("${label(symbol)} | $frequency | ${codes.getValue(symbol)}")
    val originalBits = text.toByteArray(Charsets.UTF_8).size.toLong() * 8
    println("Исходный текст UTF-8: $originalBits бит")
    println("Закодированный текст: $bits бит (в памяти ${bytes.size} байт)")
    if (originalBits > 0) println("Размер относительно исходного: ${"%.2f".format(100.0 * bits / originalBits)}%")
    println("Декодирование: ${if (decode(bytes, bits, root) == text) "совпадает" else "ОШИБКА"}")
    println("Размер дерева и служебных данных не учитывается.")
}

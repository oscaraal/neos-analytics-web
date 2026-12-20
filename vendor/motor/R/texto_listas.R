# Listas de fábrica del análisis de texto: las del Cuaderno 2 de MKE5034
# (Anaya, 2026), escritas para reseñas de una tienda departamental. Decisión
# de Óscar (tarjeta, 2026-12-20): vienen de fábrica y el usuario las puede
# editar o sustituir con las opciones positivas, negativas y vacias.
#
# Las palabras ya están normalizadas (minúsculas, sin acentos), como los
# textos después de normalizar_texto().

LISTAS_TEXTO <- list(
  vacias = c(
    "a", "al", "algo", "como", "con", "de", "del", "el", "ella", "en", "era", "es", "esta", "este",
    "esto", "fue", "ha", "hay", "la", "las", "le", "les", "lo", "los", "mas", "me", "mi", "muy",
    "no", "o", "para", "pero", "por", "que", "se", "si", "sin", "su", "sus", "te", "un", "una",
    "uno", "y", "ya", "yo", "mis", "nos", "son", "tan", "tiene", "todo", "todos", "e", "ni", "the",
    "pedi", "compre", "compro", "hice", "pedido", "desde", "pagina", "compu", "app", "tienda",
    "regalo", "dejo", "opinion", "despues", "usarlo", "usarla", "tiempo"
  ),
  positivas = c(
    "encanto", "encanta", "encantan", "excelente", "recomiendo", "recomendable", "buena", "bueno",
    "buen", "bonito", "bonita", "bonitos", "comodo", "comoda", "comodos", "perfecto", "perfecta",
    "feliz", "gracias", "mejor", "increible", "calidad", "rapido", "rapida", "contenta", "contento",
    "super", "padre", "bien", "vale", "valio", "sorprendio", "practico", "practica", "hermoso",
    "hermosa", "funciona", "cumple"
  ),
  negativas = c(
    "mala", "malo", "mal", "pesima", "pesimo", "rota", "roto", "rompio", "tarde", "tardo",
    "tardaron", "nunca", "decepcion", "decepcionada", "decepcionado", "corriente", "caro", "cara",
    "caros", "devolver", "devolucion", "reseco", "pegajosa", "aplastada", "lastima", "fragil",
    "defectuoso", "defectuosa", "chica", "chico", "grande", "amplio", "despinto", "distinto",
    "raspon", "reporte", "queja", "horrible", "terrible", "incompleto", "falta", "faltaba", "error",
    "equivocado", "demoro", "retraso"
  )
)

# Letras con diacrítico (latín 1 y latín extendido A y B) y su letra base en
# minúscula: lo mismo que pasar a minúsculas, descomponer (NFD) y quitar las
# marcas, como hace el cuaderno del curso en Python. Escritas con \u para que
# el archivo se lea igual en cualquier sesión de R.
LETRAS_CON_ACENTO <- "\u00c0\u00c1\u00c2\u00c3\u00c4\u00c5\u00c7\u00c8\u00c9\u00ca\u00cb\u00cc\u00cd\u00ce\u00cf\u00d1\u00d2\u00d3\u00d4\u00d5\u00d6\u00d9\u00da\u00db\u00dc\u00dd\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f9\u00fa\u00fb\u00fc\u00fd\u00ff\u0100\u0101\u0102\u0103\u0104\u0105\u0106\u0107\u0108\u0109\u010a\u010b\u010c\u010d\u010e\u010f\u0112\u0113\u0114\u0115\u0116\u0117\u0118\u0119\u011a\u011b\u011c\u011d\u011e\u011f\u0120\u0121\u0122\u0123\u0124\u0125\u0128\u0129\u012a\u012b\u012c\u012d\u012e\u012f\u0130\u0134\u0135\u0136\u0137\u0139\u013a\u013b\u013c\u013d\u013e\u0143\u0144\u0145\u0146\u0147\u0148\u014c\u014d\u014e\u014f\u0150\u0151\u0154\u0155\u0156\u0157\u0158\u0159\u015a\u015b\u015c\u015d\u015e\u015f\u0160\u0161\u0162\u0163\u0164\u0165\u0168\u0169\u016a\u016b\u016c\u016d\u016e\u016f\u0170\u0171\u0172\u0173\u0174\u0175\u0176\u0177\u0178\u0179\u017a\u017b\u017c\u017d\u017e\u01a0\u01a1\u01af\u01b0\u01cd\u01ce\u01cf\u01d0\u01d1\u01d2\u01d3\u01d4\u01d5\u01d6\u01d7\u01d8\u01d9\u01da\u01db\u01dc\u01de\u01df\u01e0\u01e1\u01e6\u01e7\u01e8\u01e9\u01ea\u01eb\u01ec\u01ed\u01f0\u01f4\u01f5\u01f8\u01f9\u01fa\u01fb\u0200\u0201\u0202\u0203\u0204\u0205\u0206\u0207\u0208\u0209\u020a\u020b\u020c\u020d\u020e\u020f\u0210\u0211\u0212\u0213\u0214\u0215\u0216\u0217\u0218\u0219\u021a\u021b\u021e\u021f\u0226\u0227\u0228\u0229\u022a\u022b\u022c\u022d\u022e\u022f\u0230\u0231\u0232\u0233"
LETRAS_BASE <- "aaaaaaceeeeiiiinooooouuuuyaaaaaaceeeeiiiinooooouuuuyyaaaaaaccccccccddeeeeeeeeeegggggggghhiiiiiiiiijjkkllllllnnnnnnoooooorrrrrrssssssssttttuuuuuuuuuuuuwwyyyzzzzzzoouuaaiioouuuuuuuuuuaaaaggkkoooojggnnaaaaaaeeeeiiiioooorrrruuuusstthhaaeeooooooooyy"

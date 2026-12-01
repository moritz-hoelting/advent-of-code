import Day01

def testInput : Array String := #[
    "57",
    "57",
    "55",
    "57",
    "76",
    "78",
    "57",
    "45",
    "43",
    "78",
    "43",
    "76",
    "43",
    "78",
    "57",
    "45",
    "57",
    "76",
    "43",
    "43",
    "76"
  ]

#guard part1 testInput == 76 * 57 * 43

#guard part2 testInput == 45 * 78 * 55
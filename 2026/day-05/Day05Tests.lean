import Day05

/- part 1 -/

#guard part1 "[9] [*9] [/2] [1->9] [oct] [bksp]" == 4268

#guard pressButtons (parseButtons "[9] [oct] [bksp]") == 1

#guard pressButtons (parseButtons "[9] [/2] [/2]") == 2

#guard pressButtons (parseButtons "[9] [/2]") == 4

#guard pressButtons (parseButtons "[9] [oct] [/2]") == 5

#guard pressButtons (parseButtons "[9] [*9] [bksp]") == 8

#guard pressButtons (parseButtons "[9]") == 9

#guard pressButtons (parseButtons "[9] [oct]") == 11

#guard pressButtons (parseButtons "[9] [oct] [oct]") == 13

#guard pressButtons (parseButtons "[9] [/2] [*9]") == 36

#guard pressButtons (parseButtons "[9] [*9] [/2]") == 40

#guard pressButtons (parseButtons "[9] [9] [/2]") == 49

#guard pressButtons (parseButtons "[9] [*9]") == 81

#guard pressButtons (parseButtons "[9] [*9] [1->9]") == 89

#guard pressButtons (parseButtons "[9] [9]") == 99

#guard pressButtons (parseButtons "[9] [oct] [9]") == 119

#guard pressButtons (parseButtons "[9] [*9] [oct]") == 121

#guard pressButtons (parseButtons "[9] [9] [oct]") == 143

#guard pressButtons (parseButtons "[9] [*9] [*9]") == 729

#guard pressButtons (parseButtons "[9] [*9] [9]") == 819

#guard pressButtons (parseButtons "[9] [9] [*9]") == 891

#guard pressButtons (parseButtons "[9] [9] [9]") == 999

/- part 2 -/
#guard part2 "[9] [*9] [/2] [1->9] [oct] [bksp]" == 35332647
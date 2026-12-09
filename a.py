array = []

file = open("input.txt", "r")
for line in file:
  line = line.replace("\n", "")
  row = []
  for char in line:
    row.append(char)
  array.append(row)

rows = len(array)
columns = len(array[0])

number_squares = 0
for r in range(0, rows):
  for c in range(0, columns):
    d = 1
    while r + d < rows and c + d < columns:
      for x in range(0, d):
        if array[r][c + x] == "#" and array[r + x][c + d] == "#" and array[r + d][c + d - x] == "#" and array[r + d - x][c] == "#":
          number_squares += 1
      d += 1

print (number_squares)

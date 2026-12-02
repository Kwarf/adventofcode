let
  input =
    let
      s = builtins.readFile ./input.txt;
      chars = builtins.genList (i: builtins.substring i 1 s) (builtins.stringLength s);
      isColor = c: colorIndex ? ${c};
    in
    builtins.filter isColor chars;
  sortedInput = builtins.concatMap (color: builtins.filter (c: c == color) input) ["r" "v" "b" "g" "y" "o"];

  colors = ["r" "o" "y" "g" "b" "v"];
  colorCount = builtins.length colors;
  colorIndex = builtins.listToAttrs (builtins.genList (i: { name = builtins.elemAt colors i; value = i; }) colorCount);

  mod = a: b: a - (a / b) * b;
  distance = from: to:
    let
      steps = mod (to - from + colorCount) colorCount;
    in
    if steps == 0 then colorCount else steps;

  move = state: color:
    let
      target = colorIndex.${color};
    in
    { position = target; travelled = state.travelled + distance state.position target; };

  totalDistance = input:
    let
      start = { position = colorIndex.r; travelled = 0; };
    in
    (builtins.foldl' move start input).travelled;
in
''
  The answer to the first part is: ${toString (totalDistance input)}
  The answer to the second part is: ${toString (totalDistance sortedInput)}
''

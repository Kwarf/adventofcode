let
  input = builtins.readFile ./input.txt;
  colors = ["r" "o" "y" "g" "b" "v"];
  colorCount = builtins.length colors;
  colorIndex = builtins.listToAttrs (builtins.genList (i: { name = builtins.elemAt colors i; value = i; }) colorCount);

  parse = s:
    let
      chars = builtins.genList (i: builtins.substring i 1 s) (builtins.stringLength s);
      isColor = c: colorIndex ? ${c};
    in
    builtins.filter isColor chars;

  mod = a: b: a - (a / b) * b;
  distance = from: to:
    let
      steps = mod (to - from + colorCount) colorCount;
    in
    if steps == 0 then colorCount else steps;

  start = { position = colorIndex.r; travelled = 0; };
  move = state: color:
    let
      target = colorIndex.${color};
    in
    { position = target; travelled = state.travelled + distance state.position target; };
in
"The answer to the first part is: ${toString (builtins.foldl' move start (parse input)).travelled}\n"

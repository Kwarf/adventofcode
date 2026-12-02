# --- Day 2: Fulminating Farmland ---

Today's problem felt very math-y, so my initial reaction was to go with Haskell, but then I thought about the
`flake.nix` I set up [yesterday](../day01) and figured, why not Nix? And here we are.

```
% nix eval --raw --file day02.nix
The answer to the first part is: 3856
The answer to the second part is: 6415
```

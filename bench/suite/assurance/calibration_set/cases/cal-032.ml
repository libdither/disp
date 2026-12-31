let prefix_last xs =
  let init = List.hd xs in
  List.fold_left ( + ) init (List.tl xs)

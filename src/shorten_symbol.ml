let shorten s =
  let len = String.length s in
  if len = 0 then s
  else
    let buf = Buffer.create len in
    (* First pass: collapse <...> template parameters, preserving operator< and operator<< *)
    let angle_depth = ref 0 in
    let i = ref 0 in
    while !i < len do
      let c = s.[!i] in
      if c = '<' && !angle_depth > 0
      then (
        (* Already inside <>, just track depth *)
        incr angle_depth;
        incr i)
      else if c = '<' && !angle_depth = 0
      then (
        (* Check if preceded by "operator" *)
        let buf_contents = Buffer.contents buf in
        let buf_len = String.length buf_contents in
        if buf_len >= 8
           && String.sub buf_contents (buf_len - 8) 8 = "operator"
        then (
          (* This is operator< or operator<<. Copy the < literally. *)
          Buffer.add_char buf '<';
          incr i;
          (* Check for operator<< *)
          if !i < len && s.[!i] = '<'
          then (
            Buffer.add_char buf '<';
            incr i)
          (* Now if next char is '(', that's the param list — we'll strip it later *))
        else (
          (* Start of template parameters: emit <...> and skip contents *)
          Buffer.add_string buf "<...>";
          angle_depth := 1;
          incr i;
          (* Skip until matching > *)
          while !i < len && !angle_depth > 0 do
            if s.[!i] = '<' then incr angle_depth
            else if s.[!i] = '>' then decr angle_depth;
            incr i
          done))
      else (
        Buffer.add_char buf c;
        incr i)
    done;
    (* Second pass: strip the last top-level (...) parameter list, respecting operator() *)
    let result = Buffer.contents buf in
    let rlen = String.length result in
    (* Find the last '(' at top level (not inside any brackets) *)
    let last_open = ref (-1) in
    let depth = ref 0 in
    let j = ref 0 in
    while !j < rlen do
      let c = result.[!j] in
      if c = '{' || c = '['
      then (
        incr depth;
        incr j)
      else if c = '}' || c = ']'
      then (
        decr depth;
        incr j)
      else if c = '(' && !depth = 0
      then (
        (* Check if preceded by "operator" — if so, this is operator() *)
        if !j >= 8 && String.sub result (!j - 8) 8 = "operator"
        then (
          (* This is operator(). Skip past the closing ')' and keep going. *)
          last_open := -1;
          if !j + 1 < rlen && result.[!j + 1] = ')'
          then (
            j := !j + 2;
            (* Now the next '(' if any would be the param list *)
            ())
          else
            (* Unexpected — just keep going *)
            incr j)
        else (
          last_open := !j;
          incr j))
      else incr j
    done;
    if !last_open > 0
    then String.sub result 0 !last_open
    else result
;;

# Prints e.g. "eraserhd/dotfiles/tools -- 41234/200000 (21%)"
.context_window as $c
| ($c.context_window_size // 0) as $size
| (if $c.current_usage then
     $c.current_usage
     | (.input_tokens // 0)
       + (.cache_creation_input_tokens // 0)
       + (.cache_read_input_tokens // 0)
   elif $c.used_percentage != null then
     $c.used_percentage * $size / 100 | round
   else
     0
   end) as $used
| ($c.used_percentage // (if $size > 0 then $used * 100 / $size else 0 end) | round) as $percent
| ((.workspace.current_dir // .cwd) | split("/") | map(select(length > 0)) | .[-3:] | join("/"))
  + " -- \($used)/\($size) (\($percent)%)"

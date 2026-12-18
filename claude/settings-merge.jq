# Merges the repo's settings ($ours, from --slurpfile) into the live ones (.). Arrays gain the
# entries they lack instead of being replaced, so a hook another installer
# added beside ours survives; scalars take the repo's value.
def merge($live; $ours):
  if ($live | type) == "object" and ($ours | type) == "object" then
    reduce ($ours | keys_unsorted[]) as $key ($live; .[$key] = merge($live[$key]; $ours[$key]))
  elif ($live | type) == "array" and ($ours | type) == "array" then
    reduce $ours[] as $entry ($live; if any(.[]; . == $entry) then . else . + [$entry] end)
  else
    $ours
  end;

merge(.; $ours[0])

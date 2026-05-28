function each --description 'Execute a command serially line-by-line and abort immediately on error'
  set -l cmd $argv[1]
  set -l cmd_args $argv[2..-1]

  while read -l line
    echo "Processing '$line'..." >&2

    $cmd $cmd_args $line

    if test $status -ne 0
      echo "Error: Command failed at input '$line'. Aborting!" >&2
      return $status
    end
  end
end

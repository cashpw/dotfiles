# Identify the current device

function is_macos {
  [[ "$(uname -s)" == "Darwin" ]]
}

function is_work_machine {
  [[ -f "$HOME/is-cloudtop" || -f "$HOME/is-work-laptop" ]] ||
  [[ -d "/usr/local/google/home/cashweaver" ]]
}

function is_work_laptop {
  if is_macos; then
    is_work_machine && sysctl -n hw.model 2>/dev/null | grep -qi "MacBook"
  else
    is_work_machine && inxi --machine | grep -Eq "Type.*Laptop"
  fi
}

function is_work_desktop {
  if is_macos; then
    is_work_machine && ! sysctl -n hw.model 2>/dev/null | grep -qi "MacBook"
  else
    is_work_machine && inxi --machine | grep -Eq "Type.*Desktop"
  fi
}

function is_work_cloudtop {
  ! is_macos && is_work_machine && inxi --machine | grep -Eq "Type.*Kvm"
}

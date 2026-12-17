## R CMD check results

0 errors | 0 warnings | 2 notes

* "Version contains large components (0.0.0.9000)"

  This is the development version. A release uses a three-part version.

* "Found the following possibly unsafe calls: unlockBinding(name, env)"

  `dft_trace()` replaces the functions of a package or environment with
  traced wrappers, and `dft_untrace()` puts the originals back. Both change
  bindings only when the user calls them, only in the target the user names,
  and they lock each binding again after the change.

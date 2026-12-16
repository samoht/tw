A recursive scan does not follow a symlinked directory, so it neither imports
candidates from outside the tree nor loops on a cycle:

  $ mkdir -p site external-source
  $ echo '<div class="p-3"></div>' > site/page.html
  $ echo '<div class="p-15"></div>' > external-source/external.html
  $ ln -s "$PWD/external-source" site/linked
  $ ln -s "$PWD/site" site/cycle
  $ tw --minify site | grep -c '\.p-3{'
  1
  $ tw --minify site | grep -c '\.p-15{'
  0
  [1]

One unreadable subtree does not abort readable siblings:

  $ mkdir -p site/locked
  $ echo '<div class="p-16"></div>' > site/locked/private.html
  $ chmod 000 site/locked
  $ tw --quiet --minify site 2>/dev/null | grep -c '\.p-3{'
  1
  $ chmod 755 site/locked

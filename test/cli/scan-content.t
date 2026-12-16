Classes are scanned from content files, not only component sources: a docs
site keeps most of its markup in .md/.mdx, and .ts/.js hold class strings
just as .tsx does.

  $ mkdir -p site
  $ cat > site/page.mdx <<EOF
  > # Title
  > <div className="mdx-only:flex p-7" />
  > EOF
  $ cat > site/helper.ts <<EOF
  > export const cls = "m-9";
  > EOF
  $ cat > site/app.tsx <<EOF
  > export const A = () => <div className="p-3" />;
  > EOF

  $ tw --minify site | grep -c '\.p-7{'
  1
  $ tw --minify site | grep -c '\.m-9{'
  1

The formats that already worked keep working:

  $ tw --minify site | grep -c '\.p-3{'
  1

Recursive scans ignore generated/dependency/metadata trees and dotfiles
instead of importing stale candidates:

  $ mkdir -p site/_build site/node_modules site/.hidden
  $ echo '<div class="p-11"></div>' > site/_build/stale.html
  $ echo '<div class="p-12"></div>' > site/node_modules/dependency.html
  $ echo '<div class="p-13"></div>' > site/.hidden/private.html
  $ echo '<div class="p-14"></div>' > site/.dotfile.html
  $ tw --minify site | grep -oE '\.p-(11|12|13|14)\{' | wc -l | tr -d ' '
  0

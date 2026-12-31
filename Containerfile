# TMPDIR=/mnt/ramdisk podman build -t localhost/ende-dev:bookworm-slim .
FROM docker.io/library/debian:bookworm-slim

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      build-essential make git curl ripgrep \
      python3 python3-pip python3-venv ca-certificates \
      autoconf automake pkg-config texinfo \
      libgccjit-12-dev libtree-sitter-dev libncurses-dev \
      libgtk-3-dev libwebkit2gtk-4.1-dev libcairo2-dev \
      libharfbuzz-dev libm17n-dev libotf-dev libxft-dev \
      libgif-dev libjpeg-dev liblcms2-dev libpng-dev librsvg2-dev \
      libtiff-dev libxpm-dev zlib1g-dev \
      libacl1-dev libasound2-dev libdbus-1-dev libgmp-dev libgnutls28-dev \
      libgpm-dev libseccomp-dev libsqlite3-dev libzstd-dev nettle-dev libsystemd-dev libxml2-dev \
 && rm -rf /var/lib/apt/lists/* \
 && export EMACS_REVISION=95cd3d5e8c6d902244cb20bc77b380cd78bb8258 \
 && git init /tmp/emacs \
 && cd /tmp/emacs \
 && git fetch --depth=1 https://github.com/emacs-mirror/emacs.git "$EMACS_REVISION" \
 && git checkout --detach "$EMACS_REVISION" \
 && ./autogen.sh \
 && ./configure --prefix=/usr --with-cairo --with-xwidgets --with-x-toolkit=gtk3 \
      --with-tree-sitter --with-native-compilation \
 && make -j1 \
 && make -j1 install \
 && cd / \
 && rm -rf /tmp/emacs \
 && emacs --batch -Q \
      --eval '(let ((expected (list "31.1.90" (getenv "EMACS_REVISION"))) \
                    (actual (list emacs-version emacs-repository-version))) \
                (unless (equal expected actual) \
                  (error "Expected Emacs %S, got %S" expected actual)))' \
      --eval '(let ((built (split-string system-configuration-features))) \
                (dolist (name (split-string "CAIRO GTK3 X11 XWIDGETS TREE_SITTER NATIVE_COMP GNUTLS LIBXML2 SQLITE3 RSVG")) \
                  (unless (member name built) (error "Missing Emacs feature: %s" name))))'

WORKDIR /workspace
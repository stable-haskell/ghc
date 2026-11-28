# Homebrew Cask for jvm-ghc 0.1.0 (generated; do not hand-edit).
cask "jvm-ghc" do
  version "0.1.0"
  # Notarized Developer ID installer packages; codesign identity is bound
  # in PackageInfo.xml/Distribution XML (TeamIdentifier ABCD1234EF).
  on_arm do
    url "https://github.com/zw3rk/jvm-ghc/releases/download/v0.1.0/jvm-ghc-0.1.0-macos-arm64.pkg"
    sha256 "12b980c5345fd7c7e9b2a311acb9cabe2cacaf4620fe366bad7ce1ee1e25dbe9"
  end

  on_intel do
    url "https://github.com/zw3rk/jvm-ghc/releases/download/v0.1.0/jvm-ghc-0.1.0-macos-x86_64.pkg"
    sha256 "6a94545bf716ed709a55cefde127acb162fd10fd9d1001b430fd0b7081d177fc"
  end

  pkg "jvm-ghc-0.1.0-macos-\#{Hardware::CPU.arch}.pkg"
  uninstall pkgutil: [
    "com.zw3rk.jvm-ghc.arm64",
    "com.zw3rk.jvm-ghc.x86_64",
  ]
end

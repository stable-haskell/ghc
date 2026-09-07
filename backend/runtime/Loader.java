// SPDX-License-Identifier: Apache-2.0
package ghcjvm.runtime;

/** Minimal loader: define one class from bytes. Nothing more. */
public final class Loader extends ClassLoader {
  public Loader() {
    super(Loader.class.getClassLoader());
  }

  public Class<?> define(String binaryName, byte[] bytes) {
    return defineClass(binaryName, bytes, 0, bytes.length);
  }
}

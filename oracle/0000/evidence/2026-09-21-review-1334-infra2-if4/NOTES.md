# IF-4 — procgroup must not silently truncate captures

- `CaptureTruncatedError` on success and timeout paths when a stream exceeds
  `MAX_CAPTURE_BYTES`.
- Docstring retracts the false memory-bound claim (`communicate` still buffers).
- Tests prove oversize stdout raises and two oversize runs cannot yield clipped
  equal strings for a differential false pass.

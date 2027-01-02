## 0.1.0.1 - 2027-01-02

* `InitializeResponse` encodes `instructions` at the top level of the result,
  where the spec puts it, and omits it when empty. It was nested in
  `serverInfo`, where clients do not look for it. Decoding still accepts both.

## 0.1.0.0 - 2026-12-18

* Initial release.

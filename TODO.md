TODO
----

### Design sketch for `FortIO::Namelist.edit`

A namelist editing feature that keeps the layout of the file, enabled by
`require "fortio-namelist/edit"`. It is built on the Textura library.

#### What the API would look like

```ruby
require "fortio-namelist/edit"

FortIO::Namelist.edit("config.nml") do |nml|
  nml.group(:nampar) do |g|
    g[:dt] = 12         # replace the value of an existing variable
    g[:newvar] = 100     # add a new variable
  end
end
# comments, indentation and blank lines stay as they are; only values change
```

#### Internal layers

| edit API layer | Textura layer | Role |
|---|---|---|
| `nml` | `Document` | the whole file, atomic write |
| block of `nml.group(:name)` | `Slice` (cut out by the line range from `scan`) | keeps the layout of the group |
| `g[:var] = val` | a Form-like class of its own | replaces only the value part through named captures |

#### Processing flow

1. **scan** — find the line range and the variables of each group
2. **Textura::Document** — open the file
3. **Slice** — cut out the target group with the `lines` from `scan`
4. **Form-like class** — replace the value of an existing variable through named captures; insert a line for a new variable in the style of the lines around it
5. **parse** — parse the whole edited text to validate the syntax (a broken namelist is never written back)
6. **atomic write** — write the file safely with Textura's atomic write

#### Design points

- `textura` is an optional dependency. Without `require "fortio-namelist/edit"`, the library works as before and does not need textura
- A new variable is formatted to match the indentation, alignment and separators of the lines around it. The format options of fortio-namelist's dump can be reused
- The result is validated with `FortIO::Namelist.parse` before it is written back. No broken file is produced, without the user having to think about it
- This brings the equivalent of f90nml's `patch()` on top of a general text editing framework (Textura)

#### Prerequisites

- Textura is published and stable
- `FortIO::Namelist.scan` is implemented (done)

### Known issues (as of 1.5.0)

Found in the review before the 1.5.0 release and left unfixed.
All of them are behaviour that has been there since 1.4.0 or earlier;
none was introduced in 1.5.0.
The results below were confirmed with 1.5.0 on Ruby 3.4.5.

#### Reading

- **An `&` right after the `/` that ends a group is taken as the start of a group**

      &a
        x = 1
      / & tail
      &b
        y = 2
      /

  This raises `RuntimeError`. Since 1.5.0 an `&` or a `$` in a line
  outside of groups is ignored, but one that follows the end of a group
  on the same line is not covered.

- **A variable named `t` or `f` cannot be read with a subscript**

      t(1) = 1        ! error (scanned as the logical value true)
      f(2) = 1, 2     ! error

  Without a subscript, `t = 1` can be read.

- **NOTE.md and the tests disagree on arrays of unquoted strings**

      v1 = a, b, c

  NOTE.md says this can be read as an array of unquoted strings, but it
  actually raises `RuntimeError`, and "array of identifier" in
  `spec/array_spec.rb` expects the error too.
  `v1 = a, 0_b, _c` can be read. The reason is that a word after a comma
  is taken as the name of the next variable. Taking it as a variable name
  only when `=` or `(` follows would make the input readable, but that
  does not agree with the test above.
  Decide which one is the specification, then fix either NOTE.md or the test.

#### Writing

- **An array that ends with nil loses one element in a round trip**

  `{v: [1, nil, nil]}` is written as `v = 1, , ` and read back as
  `[1, nil]`.

- **An empty array is written in a form that cannot be read back**

  `{v: []}` is written as `v = `, which raises an error when read.
  Possible fixes are to skip the variable, or to raise an error in dump.

- **`Float::INFINITY` and `Float::NAN` are written as `Infinity` and `NaN`**

  They are read back as the strings `"Infinity"` and `"NaN"`.
  Neither is a valid notation in Fortran.

- **A `Rational` is written as `1/3`**

  It is read back as `1` (the `/` is read as the end of the group).
  It should be converted to a floating point number, or raise an error.

- **`uppercase: true` does not apply to the exponent letter of a complex number**

  A real becomes `1.0D+20`, but a complex number stays `(1.0d+20,2.0d-20)`.

- **`alignment: 'stream'` can produce a line that starts with a comma**

  Pointed out in the review. No input that reproduces it has been
  identified yet.

#### Environment

- **Whether racc can be resolved as a dependency on Ruby 2.4 is not confirmed**

  The gemspec has `required_ruby_version >= 2.4.0` and `racc ~> 1.5`.
  Only Ruby 2.7.2, 3.2.11, 3.4.5 and 4.0.7 have been checked.
  If it does not work, raise `required_ruby_version`.

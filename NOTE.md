
NOTE
----

### Prefix of a group name

Both '&' and '$' can be used. The same holds for the prefix of the 'end'
that closes a group, but the prefixes of the start and the end are not
checked against each other.

### Arrays of strings

    v1 = "a", "b", 'c'  ! array of quoted strings
    v2 = a, b, c,       ! array of unquoted strings (note the trailing comma)
    v3 = a, 0_b, _c     ! array of unquoted strings

A list of unquoted strings needs a trailing comma. Without it, a word that
could be a variable name is taken as the start of the next definition when
it follows a comma. `v3` can be read without one only because `0_b` and `_c`
cannot be variable names.

    v4 = a, b, c        ! error

Quoted and unquoted strings cannot be mixed.

    v5 = "a", b, "c"    ! error
    v6 = "a", 0_b, c    ! error

### Logical literals

    v1 = .true.         ! true
    v2 = .t             ! true
    v3 = .t_1           ! true
    v4 = t              ! true
    
    v4 = .false.        ! false
    v5 = .f             ! false
    v5 = .f_1           ! false
    v6 = f              ! false

Upper case works as well, of course.

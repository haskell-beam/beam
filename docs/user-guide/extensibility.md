The `beam-core` library and respective backends strive to expose the full power
of each underlying database. If a particular feature is missing, please feel
free to file a bug report on the GitHub issue tracker.

However, in the meantime, beam offers a few options to inject raw SQL into your
queries. Of course, beam cannot predict types of expressions and queries that
were not created with its combinators, so *caveat emptor*.

## Custom expressions

If you'd like to write an expression that beam currently does not support, you
can use the `customExpr_` function. Your backend's syntax must implement the
`IsSqlCustomExpressionSyntax` type class. `customExpr_` takes a function of
arity *n* and *n* arguments, which must all be `QGenExpr`s with the same thread
parameter. The expressions may be from different contexts (i.e., you can pass an
aggregate and scalar into the same `customExpr_`).

The function supplied must return a string-like expression that it can build
using provided `IsString` and `Monoid` instances. The type of the expression is
opaque to the user. The function's arguments will have the same type as the
return type. Thus, they can be embedded into the returned expression using
`mappend`. The arguments will be properly parenthesized and can be inserted
whole into the final expression. You will likely need to explicitly supply a
result type using the `as_` function.

For example, below, we use `customExpr_` to access the `regr_intercept` and
`regr_slope` functions in postgres.

!beam-query
```haskell
!example chinook only:Postgres
aggregate_ (\t -> ( as_ @Double @QAggregateContext $ customExpr_ (\bytes ms -> "regr_intercept(" <> bytes <> ", " <> ms <> ")") (trackBytes t) (trackMilliseconds t)
                  , as_ @Double @QAggregateContext $ customExpr_ (\bytes ms -> "regr_slope(" <> bytes <> ", " <> ms <> ")") (trackBytes t) (trackMilliseconds t) )) $
all_ (track chinookDb)
```

### Calling your own database functions

The same approach works for functions you defined in the database yourself.
For example, given the following PostgreSQL function

```sql
CREATE FUNCTION my_fancy_function(arg1 integer, arg2 character varying)
RETURNS character varying
LANGUAGE plpgsql
AS $$
BEGIN
    RETURN 'Success';
END
$$;
```

we can give it a typed Haskell counterpart. Note that the string passed to
`customExpr_` is only the function call. Beam generates the surrounding
`SELECT` (and everything else), so the string should not contain `SELECT` or a
trailing `;`.

```haskell
myFancyFunction_ :: QGenExpr ctxt Postgres s Int32
                 -> QGenExpr ctxt Postgres s Text
                 -> QGenExpr ctxt Postgres s Text
myFancyFunction_ = customExpr_ (\arg1 arg2 -> "my_fancy_function(" <> arg1 <> ", " <> arg2 <> ")")
```

`myFancyFunction_` can now be used like any other beam expression, either on
literal values

```haskell
runSelectReturningOne $ select $
  pure (myFancyFunction_ (val_ 1) (val_ "something"))
```

or on columns of a table

```haskell
runSelectReturningList $ select $ do
  t <- all_ (track chinookDb)
  pure (myFancyFunction_ (trackMilliseconds t) (trackName t))
```

!!! note "Note"
    Custom queries (i.e., embedding arbitrary expressions into `Q`) is currently
    being planned, but not implemented.

<!-- ## Custom queries -->

<!-- Sometimes you would like to drop down to raw SQL to write a query that will -->
<!-- return an entire result. Beam supports this through the `customQuery_` function. -->
<!-- Like `customExpr_`, this takes a function of *n* arity and *n* arguments, which -->
<!-- may be either `QGenExpr`s or `Q`s from the same thread, select syntax, etc. The -->
<!-- function supplied to `customQuery_` must return a `ByteString` and its arguments -->
<!-- are `ByteString`s corresponding to the given `Q` or `QGenExpr` parameter. -->


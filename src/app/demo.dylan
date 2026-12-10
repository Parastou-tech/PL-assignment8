Module: asgn8-app

// ===== Live demo (Person 2) =====
// Run just the demo:
//   _build/bin/asgn8-app --run demo-programs --report none
// Prints each program in DRMG4 syntax, then what our interpreter returns.
// It is also a real test: every result is checked with assert-equal.

// --- Small helpers so demo programs read like DRMG4 code ---
define function num (x :: <real>) => (e :: <ExprC>)
  make(<NumC>, n: x)
end function;

define function str (x :: <string>) => (e :: <ExprC>)
  make(<StrC>, s: x)
end function;

define function ident (x :: <string>) => (e :: <ExprC>)
  make(<IdC>, s: as(<symbol>, x))
end function;

define function app (f :: <ExprC>, #rest arg-exprs) => (e :: <ExprC>)
  make(<AppC>, fun: f, args: as(<list>, arg-exprs))
end function;

define function lam (param-names :: <list>, lam-body :: <ExprC>) => (e :: <ExprC>)
  make(<LamC>, params: map(curry(as, <symbol>), param-names), body: lam-body)
end function;

define function if3 (t :: <ExprC>, th :: <ExprC>, el :: <ExprC>) => (e :: <ExprC>)
  make(<IfC>, test: t, then: th, else: el)
end function;

// --- to-drmg: turn an ExprC back into DRMG4 source text ---
// Another generic function with one method per class: same dispatch idea as interp.
define function join-words (words :: <sequence>) => (s :: <string>)
  reduce(method (acc, w) concatenate(acc, " ", w) end, "", words)
end function;

define generic to-drmg (e :: <ExprC>) => (s :: <string>);

define method to-drmg (e :: <NumC>) => (s :: <string>)
  format-to-string("%=", e.n)
end method;

define method to-drmg (e :: <StrC>) => (s :: <string>)
  format-to-string("%=", e.s)
end method;

define method to-drmg (e :: <IdC>) => (s :: <string>)
  as(<string>, e.s)
end method;

define method to-drmg (e :: <IfC>) => (s :: <string>)
  concatenate("{if ", to-drmg(e.test), " ", to-drmg(e.if-then), " ",
              to-drmg(e.if-else), "}")
end method;

define method to-drmg (e :: <LamC>) => (s :: <string>)
  concatenate("{%", join-words(map(curry(as, <string>), e.params)),
              " -> ", to-drmg(e.body), "}")
end method;

define method to-drmg (e :: <AppC>) => (s :: <string>)
  concatenate("{", to-drmg(e.fun), join-words(map(to-drmg, e.args)), "}")
end method;

// --- run one program: result string, or "error: ..." if it signals ---
define function run-program (e :: <ExprC>) => (s :: <string>)
  block ()
    top-interp(e)
  exception (c :: <error>)
    concatenate("ERROR: ", condition-to-string(c))
  end block
end function;

define function show (title :: <string>, e :: <ExprC>) => (result :: <string>)
  let result = run-program(e);
  test-output("\n  %s\n    %s\n    => %s\n", title, to-drmg(e), result);
  result
end function;

define test demo-programs ()
  test-output("\n===== DRMG4 in Dylan: live demo =====\n");

  test-output("\n--- Numbers, strings, primitives ---\n");
  assert-equal("5", show("addition", app(ident("+"), num(2), num(3))));
  assert-equal("18", show("nested arithmetic",
    app(ident("*"), app(ident("+"), num(1), num(2)),
                    app(ident("-"), num(10), num(4)))));
  assert-equal("\"hello\"", show("substring",
    app(ident("substring"), str("hello world"), num(0), num(5))));
  assert-equal("5", show("strlen", app(ident("strlen"), str("dylan"))));

  test-output("\n--- if ---\n");
  assert-equal("\"yes\"", show("if picks a branch",
    if3(app(ident("<="), num(3), num(4)), str("yes"), str("no"))));

  test-output("\n--- Functions and closures ---\n");
  assert-equal("#<procedure>", show("a lambda is a value",
    lam(#("x"), ident("x"))));
  assert-equal("49", show("calling a lambda",
    app(lam(#("x"), app(ident("*"), ident("x"), ident("x"))), num(7))));
  assert-equal("121", show("local (desugared to a lambda call)",
    app(lam(#("z", "y"), app(ident("+"), ident("z"), ident("y"))),
        app(ident("+"), num(9), num(14)), num(98))));
  assert-equal("7", show("closures remember x (currying)",
    app(app(lam(#("x"), lam(#("y"), app(ident("+"), ident("x"), ident("y")))),
            num(3)),
        num(4))));
  assert-equal("1", show("static scoping: f sees y = 1, not y = 100",
    app(lam(#("y"),
            app(lam(#("f"),
                    app(lam(#("y"), app(ident("f"), num(0))), num(100))),
                lam(#("x"), app(ident("+"), ident("x"), ident("y"))))),
        num(1))));
  assert-equal("120", show("recursion with no built-in recursion: factorial 5",
    app(lam(#("fact"), app(ident("fact"), ident("fact"), num(5))),
        lam(#("self", "k"),
            if3(app(ident("<="), ident("k"), num(0)),
                num(1),
                app(ident("*"), ident("k"),
                    app(ident("self"), ident("self"),
                        app(ident("-"), ident("k"), num(1)))))))));

  test-output("\n--- Caught Errors ---\n");
  for (bad in list(pair("if test is not a boolean", if3(num(1), num(2), num(3))),
                   pair("calling a number", app(num(1), num(2))),
                   pair("wrong number of arguments", app(lam(#("x"), ident("x")))),
                   pair("unbound identifier", app(ident("+"), ident("y"), num(1))),
                   pair("division by zero", app(ident("/"), num(1), num(0))),
                   pair("user error", app(ident("error"), str("stop")))))
    let result = show(bad.head, bad.tail);
    assert-true(copy-sequence(result, end: 6) = "ERROR:");
  end for;
  test-output("\n");
end test;

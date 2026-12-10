Module: asgn8-app

// Data definitions for ExprC
define abstract class <ExprC> (<object>)
end class <ExprC>;

define class <NumC> (<ExprC>)
  constant slot n :: <real>, init-keyword: n:;
end class <NumC>;

define class <IdC> (<ExprC>)
  constant slot s :: <symbol>, init-keyword: s:;
end class <IdC>;

define class <StrC> (<ExprC>)
  constant slot s :: <string>, init-keyword: s:;
end class <StrC>;

define class <IfC> (<ExprC>)
    constant slot test :: <ExprC>, init-keyword: test:;
    constant slot if-then :: <ExprC>, init-keyword: then:;
    constant slot if-else :: <ExprC>, init-keyword: else:;
end class <IfC>;

define class <LamC> (<ExprC>)
    constant slot params :: <list>, init-keyword: params:;
    constant slot body :: <ExprC>, init-keyword: body:;
end class <LamC>;

define class <AppC> (<ExprC>)
    constant slot fun :: <ExprC>, init-keyword: fun:;
    constant slot args :: <list>, init-keyword: args:;
end class <AppC>;

// Data definitions for Value
define abstract class <Value> (<object>)
end class <Value>;

define class <NumV> (<Value>)
  constant slot n :: <real>, init-keyword: n:;
end class <NumV>;

define class <BoolV> (<Value>)
  constant slot b :: <boolean>, init-keyword: b:;
end class <BoolV>;

define class <StrV> (<Value>)
  constant slot s :: <string>, init-keyword: s:;
end class <StrV>;

define class <CloV> (<Value>)
  constant slot params :: <list>, init-keyword: params:;
  constant slot body :: <ExprC>, init-keyword: body:;
  constant slot env :: <Env>, init-keyword: env:;
end class <CloV>;

define class <PrimV> (<Value>)
  constant slot name :: <symbol>, init-keyword: name:;
end class <PrimV>;

define class <Binding> (<object>)
  constant slot name :: <symbol>, init-keyword: name:;
  constant slot val :: <Value>, init-keyword: val:;
end class <Binding>;

define class <Env> (<object>)
  constant slot bindings :: <list>, init-keyword: bindings:;
end class <Env>;

// top-env is top-level environment with bindings for all primitives
define constant top-env :: <Env> =
    make(<Env>, bindings: list(
            make(<Binding>, name: #"true", val: make(<BoolV>, b: #t)),
            make(<Binding>, name: #"false", val: make(<BoolV>, b: #f)),
            make(<Binding>, name: #"+", val: make(<PrimV>, name: #"+")),
            make(<Binding>, name: #"-", val: make(<PrimV>, name: #"-")),
            make(<Binding>, name: #"*", val: make(<PrimV>, name: #"*")),
            make(<Binding>, name: #"/", val: make(<PrimV>, name: #"/")),
            make(<Binding>, name: #"<=", val: make(<PrimV>, name: #"<=")),
            make(<Binding>, name: #"substring", val: make(<PrimV>, name: #"substring")),
            make(<Binding>, name: #"strlen", val: make(<PrimV>, name: #"strlen")),
            make(<Binding>, name: #"equal?", val: make(<PrimV>, name: #"equal?")),
            make(<Binding>, name: #"error", val: make(<PrimV>, name: #"error"))
        ));

// serialize returns printed string for each value
define method serialize(v :: <NumV>) => (str :: <string>)
    format-to-string("%=", v.n)
end method serialize;

define method serialize(v :: <BoolV>) => (str :: <string>)
    if (v.b) "true" else "false" end
end method serialize;

define method serialize(v :: <StrV>) => (str :: <string>)
    format-to-string("%=", v.s)
end method serialize;
  
define method serialize(v :: <CloV>) => (str :: <string>)
    "#<procedure>"
end method serialize;

define method serialize(v :: <PrimV>) => (str :: <string>)
    "#<primop>"
end method serialize;

// bind-params binds each parameter to corresponding argument in env, error if number args don't match
define function bind-params(params :: <list>, args :: <list>, env :: <Env>) => (new-env :: <Env>)
    if (empty? (params) & empty? (args))
        env
    elseif (empty? (params) | empty? (args))
        error("Function called with wrong number of arguments: %= %=", params, args)
    else
        bind-params(
            params.tail, 
            args.tail,
            make(<Env>, bindings: add(env.bindings, make(<Binding>, name: params.head, val: args.head)))
        )
    end if
end function bind-params;

// lookup returns value bound to name in env, error if not found or name is unbound
define function lookup(id :: <symbol>, env :: <Env>) => (val :: <Value>)
    block(return)
        for(binds in env.bindings)
            if (binds.name == id) return (binds.val)
            end if;
        end for;
        error("Unbound identifier: %=", id)
    end block
end function lookup;

define function expect-two-values (who :: <symbol>, args :: <list>)
 => (left :: <Value>, right :: <Value>)
    if (size(args) ~= 2)
        error("DRMG: %= expects exactly two arguments", who);
    end if;
    values(first(args), second(args))
end function;

define function expect-one-value (who :: <symbol>, args :: <list>)
 => (value :: <Value>)
    if (size(args) ~= 1)
        error("DRMG: %= expects exactly one argument", who);
    end if;
    first(args)
end function;

define function expect-two-numbers (who :: <symbol>, args :: <list>)
 => (left-number :: <real>, right-number :: <real>)
    let (left, right) = expect-two-values(who, args);
    if (instance?(left, <NumV>) & instance?(right, <NumV>))
        values(left.n, right.n)
    else
        error("DRMG: %= expects two numbers", who)
    end if
end function;

define function divide-numbers (left :: <real>, right :: <real>)
 => (result :: <real>)
    if (right = 0)
        error("DRMG: division by zero");
    end if;
    if (instance?(left, <integer>) & instance?(right, <integer>))
        let (quotient, remainder) = truncate/(left, right);
        if (remainder = 0)
            quotient
        else
            as(<double-float>, left) / as(<double-float>, right)
        end if
    else
        left / right
    end if
end function;

// apply-prim
define function apply-prim (s :: <symbol>, args :: <list>) => (v :: <Value>)
    select (s)
        #"+" =>
            let (left, right) = expect-two-numbers(s, args);
            make(<NumV>, n: left + right);
        #"-" =>
            let (left, right) = expect-two-numbers(s, args);
            make(<NumV>, n: left - right);
        #"*" =>
            let (left, right) = expect-two-numbers(s, args);
            make(<NumV>, n: left * right);
        #"/" =>
            let (left, right) = expect-two-numbers(s, args);
            make(<NumV>, n: divide-numbers(left, right));
        #"<=" =>
            let (left, right) = expect-two-numbers(s, args);
            make(<BoolV>, b: left <= right);
        #"equal?" =>
            let (left, right) = expect-two-values(s, args);
            let same? =
                if (instance?(left, <NumV>) & instance?(right, <NumV>))
                    left.n = right.n
                elseif (instance?(left, <BoolV>) & instance?(right, <BoolV>))
                    left.b = right.b
                elseif (instance?(left, <StrV>) & instance?(right, <StrV>))
                    left.s = right.s
                else
                    #f
                end if;
            make(<BoolV>, b: same?);
        #"error" =>
            error("DRMG: user-error: %s", serialize(expect-one-value(s, args)));
        #"strlen" =>
            if (size(args) ~= 1)
                error("strlen expects exactly one argument, got %=", args);
            end if;
            let value = first(args);
            if (instance?(value, <StrV>))
                make(<NumV>, n: size(value.s))
            else
                error("strlen expects a string, got %=", value)
            end if;
        #"substring" =>
            if (size(args) ~= 3)
                error("substring expects exactly three arguments, got %=", args)
            end if;
            let string-value = first(args);
            let start = second(args);
            let stop = third(args);
            if (~instance?(string-value, <StrV>))
                error("substring expects a string first, got %=", args)
            end if;
            if (~(instance?(start, <NumV>) & instance?(stop, <NumV>)))
                error("substring expects numeric indexes, got %=", args)
            end if;
            if (~(instance?(start.n, <integer>) & start.n >= 0 
                & instance?(stop.n, <integer>) & stop.n >= 0))
                error("substring indexes must be natural, got %=", args)
            end if;
            if (start.n > size(string-value.s) | stop.n > size(string-value.s) | start.n > stop.n)
                error("substring indexes are out of range, got %=", args)
            end if;
            make(<StrV>,
                s: copy-sequence(string-value.s, start: start.n, end: stop.n));
        otherwise =>
            error("DRMG: unknown primitive: %=", s);
    end select
end function;



// top-interp function
define function top-interp(e :: <ExprC>) => (s :: <string>)
  serialize(interp(e, top-env))
end function;

// Tests
define test test-serialize()
    assert-equal("true", serialize(make(<BoolV>, b: #t)));
    assert-equal("false", serialize(make(<BoolV>, b: #f)));
    assert-equal("5", serialize(make(<NumV>, n: 5)));
    assert-equal("\"hello\"", serialize(make(<StrV>, s: "hello")));    assert-equal("#<procedure>", serialize(make(<CloV>, params: list(), body: make(<NumC>, n: 0), env: top-env)));
    assert-equal("#<primop>", serialize(make(<PrimV>, name: #"+")));
end test;

define test test-bind-params()
    let res = bind-params(list(#"x", #"y"), list(make(<NumV>, n: 1), make(<NumV>, n: 2)), test-env-empty);
    assert-equal(list(#"y", #"x"), map(name, res.bindings));
    assert-equal(list(2, 1), map(method(b) b.val.n end, res.bindings));
end test;

define constant test-env-empty :: <Env> = make(<Env>, bindings: #());
define test test-lookup()
    let env = make(<Env>, bindings: list(
                                        make(<Binding>, name: #"y", val: make(<NumV>, n: 2)),
                                        make(<Binding>, name: #"x", val: make(<NumV>, n: 1))));
    assert-equal(1, lookup(#"x", env).n);
    assert-equal(2, lookup(#"y", env).n);
    assert-signals(<error>, lookup(#"z", test-env-empty));
end test;



define test top-interp-tests()
  // {+ 2 3}
  assert-equal("5",
  top-interp(make(<AppC>,
                  fun: make(<IdC>, s: #"+"),
                  args: list(make(<NumC>, n: 2), make(<NumC>, n: 3)))));

  // {local [z = {+ 9 14}] [y = 98] in {+ z y}}
  assert-equal("121", 
    top-interp(make(<AppC>,
                    fun: make(<LamC>,
                              params: list(#"z", #"y"),
                              body: make(<AppC>, 
                                fun: make(<IdC>, s: #"+"),
                                args: list(make(<IdC>, s: #"z"), make(<IdC>, s: #"y")))
                                ),
                    args: list(make(<AppC>,
                                    fun: make(<IdC>, s: #"+"),
                                    args: list(make(<NumC>, n: 9), make(<NumC>, n: 14))), 
                                make(<NumC>, n: 98)))));

  // {local [y = 1] in {local [f = {% x -> {+ x y}}] in {local [y = 100] in {f 0}}}}
  assert-equal("1",
    top-interp(make(<AppC>,
                    fun: make(<LamC>,
                              params: list(#"y"),
                              body: make(<AppC>,
                                          fun: make(<LamC>,
                                                    params: list(#"f"),
                                                    body: make(<AppC>,
                                                                fun: make(<LamC>, 
                                                                          params: list(#"y"),
                                                                          body: make(<AppC>,
                                                                                      fun: make(<IdC>, s: #"f"),
                                                                                      args: list(make(<NumC>, n: 0)))),
                                                                args: list(make(<NumC>, n: 100)))),
                                          args: list(make(<LamC>,
                                                          params: list(#"x"),
                                                          body: make(<AppC>,
                                                                            fun: make(<IdC>, s: #"+"),
                                                                            args: list(make(<IdC>, s: #"x"),
                                                                                      make(<IdC>, s: #"y"))))))),
                    args: list(make(<NumC>, n: 1)))));

  // {if {equal? "a" "a"} "yes" "no"}
  assert-equal("\"yes\"",
    top-interp(make(<IfC>,
                    test: make(<AppC>,
                                fun: make(<IdC>, s: #"equal?"),
                                args: list(make(<StrC>, s: "a"), make(<StrC>, s: "a"))),
                    then: make(<StrC>, s: "yes"),
                    else: make(<StrC>, s: "no"))));

  // {% x -> x}
  assert-equal("#<procedure>",
    top-interp(make(<LamC>,
                    params: list(#"x"),
                    body: make(<IdC>, s: #"x"))));

  // Test unbound identifier
  assert-signals(<error>,
    top-interp(make(<AppC>,
                    fun: make(<LamC>,
                              params: list(#"a", #"b"),
                              body: make(<IdC>, s: #"b")),
                    args: list(make(<NumC>, n: 1),
                                make(<AppC>,
                                      fun: make(<IdC>, s: #"+"),
                                      args: list(make(<IdC>, s: #"a"), make(<NumC>, n: 1)))))));

end test top-interp-tests;

define test test-primitive-argument-helpers ()
    let one = make(<NumV>, n: 1);
    let two = make(<NumV>, n: 2);
    let (left, right) = expect-two-values(#"+", list(one, two));
    assert-equal(1, left.n);
    assert-equal(2, right.n);
    assert-signals(<error>, expect-two-values(#"<=", list(one)));

    let word = make(<StrV>, s: "a");
    assert-equal("a", expect-one-value(#"strlen", list(word)).s);
    assert-signals(<error>, expect-one-value(#"strlen", list(word, word)));
end test;

define test test-numeric-primitives ()
    let two = make(<NumV>, n: 2);
    let nine = make(<NumV>, n: 9);
    let args = list(nine, two);
    assert-equal(11, apply-prim(#"+", args).n);
    assert-equal(7, apply-prim(#"-", args).n);
    assert-equal(18, apply-prim(#"*", args).n);
    assert-equal(4.5d0, apply-prim(#"/", args).n);
    assert-instance?(<integer>, apply-prim(#"/", list(two, two)).n);
    assert-equal(1, apply-prim(#"/", list(two, two)).n);
    assert-equal(#t, apply-prim(#"<=", list(two, two)).b);
    assert-equal(#f, apply-prim(#"<=", args).b);
end test;

define test test-numeric-primitive-errors ()
    let one = make(<NumV>, n: 1);
    let zero = make(<NumV>, n: 0);
    let word = make(<StrV>, s: "bad");
    let mixed = list(one, word);
    assert-signals(<error>, apply-prim(#"+", list(one)));
    assert-signals(<error>, apply-prim(#"+", mixed));
    assert-signals(<error>, apply-prim(#"-", mixed));
    assert-signals(<error>, apply-prim(#"*", mixed));
    assert-signals(<error>, apply-prim(#"<=", mixed));
    assert-signals(<error>, apply-prim(#"/", list(word, one)));
    assert-signals(<error>, apply-prim(#"/", list(one, zero)));
end test;

define test test-primitive-equality ()
    let one = make(<NumV>, n: 1);
    let two = make(<NumV>, n: 2);
    let word = make(<StrV>, s: "1");
    let truth = make(<BoolV>, b: #t);
    let prim = make(<PrimV>, name: #"+");
    let closure = make(<CloV>, params: #(),
                       body: make(<NumC>, n: 1), env: top-env);

    assert-equal(#t, apply-prim(#"equal?", list(one, make(<NumV>, n: 1))).b);
    assert-equal(#f, apply-prim(#"equal?", list(one, two)).b);
    assert-equal(#t, apply-prim(#"equal?", list(word, make(<StrV>, s: "1"))).b);
    assert-equal(#t, apply-prim(#"equal?", list(truth, make(<BoolV>, b: #t))).b);
    assert-equal(#f, apply-prim(#"equal?", list(one, word)).b);
    assert-equal(#f, apply-prim(#"equal?", list(prim, prim)).b);
    assert-equal(#f, apply-prim(#"equal?", list(closure, closure)).b);
end test;

define test test-general-primitive-errors ()
    assert-signals(<error>,
                   apply-prim(#"error", list(make(<StrV>, s: "stop"))));
    assert-signals(<error>, apply-prim(#"error", #()));
    assert-signals(<error>, apply-prim(#"not-a-primitive", #()));
end test;

run-test-application()

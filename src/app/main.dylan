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

run-test-application()

use r_python::environment::environment::Environment;
use r_python::ir::ast::Type;
use r_python::parser::parse;
use r_python::type_checker::check_stmt;

fn check_source(source: &str) -> Result<Environment<Type>, String> {
    let (rest, statements) = parse(source).expect("valid syntax in the test program");
    assert!(rest.is_empty(), "unparsed input: {rest}");
    statements
        .into_iter()
        .try_fold(Environment::new(), |env, stmt| check_stmt(stmt, &env))
}

#[test]
fn checks_closures_returned_from_a_function() -> Result<(), String> {
    let env = check_source(
        r#"
        def make_adder(n: Int) -> fn(Int) -> Int:
            return lambda (x: Int) -> Int: return x + n end;
        end;
        val add5 = make_adder(5);
        val a = add5(10);
        val b = make_adder(20)(10);
        "#,
    )?;

    assert_eq!(env.lookup(&"a".to_string()), Some((false, Type::TInteger)));
    assert_eq!(env.lookup(&"b".to_string()), Some((false, Type::TInteger)));
    Ok(())
}

#[test]
fn checks_immutable_captures_and_mutable_locals() -> Result<(), String> {
    check_source(
        r#"
        val offset = 5;
        var x = 100;
        val f = lambda (x: Int) -> Int:
            var total = x;
            total = total + offset;
            return total;
        end;
        val result = f(10);
        "#,
    )?;
    Ok(())
}

#[test]
fn checks_function_typed_parameters_as_values() -> Result<(), String> {
    check_source(
        r#"
        def keep(f: fn(Int) -> Int) -> fn(Int) -> Int:
            return lambda (x: Int) -> Int: return f(x) end;
        end;
        val result = keep(lambda (n: Int) -> Int: return n + 1 end)(5);
        "#,
    )?;
    Ok(())
}

#[test]
fn rejects_invalid_closure_bodies_and_calls() {
    for (source, expected) in [
        (
            "val f = lambda () -> Int: return missing end;",
            "'missing' is not defined",
        ),
        (
            r#"val f = lambda () -> Int: return "text" end;"#,
            "Actual return type cannot be different",
        ),
        (
            "var n = 1; val f = lambda () -> Int: if True: val x = 0 end; return n end;",
            "cannot capture mutable variable 'n'",
        ),
        (
            "var n = 1; val f = lambda () -> Int: n = 2; return 0 end;",
            "cannot capture mutable variable 'n'",
        ),
        (
            "val outer = lambda () -> fn() -> Int: var n = 1; return lambda () -> Int: return n end end;",
            "cannot capture mutable variable 'n'",
        ),
        (
            "(lambda (n: Int) -> Int: return n end)();",
            "expected 1 arguments, found 0",
        ),
        (
            r#"val f = lambda (n: Int) -> Int: return n end; f("text");"#,
            "argument 1: expected Int, found String",
        ),
        ("val n = 1; n();", "cannot call a value of type Int"),
    ] {
        let error = check_source(source).err().expect("expected a type error");
        assert!(error.contains(expected), "{source}\n{error}");
    }
}

#[test]
fn rejects_functions_that_can_finish_without_a_value() {
    for source in [
        "val f = lambda () -> Int: if False: return 1 end end;",
        "val f = lambda (flag: Boolean) -> Int: if flag: return 1 end end;",
        "val f = lambda () -> Int: while True: break; return 1 end end;",
        "val f = lambda () -> Int: for x in [1]: continue; return 1 end end;",
        "val f = lambda (items: List[Int]) -> Int: for x in items: return x end end;",
        "def f() -> Int: val x = 1 end;",
    ] {
        let error = check_source(source).err().expect("expected a type error");
        assert!(
            error.contains("can reach the end without returning Int"),
            "{source}\n{error}"
        );
    }
}

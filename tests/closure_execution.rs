use r_python::environment::environment::Environment;
use r_python::interpreter::statement_execute::{execute_block, Computation};
use r_python::parser::parse;
use r_python::type_checker::check_stmt;

fn run_source(source: &str, type_check: bool) -> Result<(), String> {
    let (rest, statements) = parse(source).expect("valid syntax in the test program");
    assert!(rest.is_empty(), "unparsed input: {rest}");
    if type_check {
        let mut types = Environment::new();
        for stmt in &statements {
            types = check_stmt(stmt.clone(), &types)?;
        }
    }
    match execute_block(statements, &Environment::new())? {
        Computation::Continue(_) => Ok(()),
        Computation::PropagateError(error, _) => Err(format!("Propagated error: {error:?}")),
        _ => Err("unexpected control flow at the end of the program".to_string()),
    }
}

#[test]
fn returned_closures_keep_separate_captures() -> Result<(), String> {
    run_source(
        r#"
        def make_adder(n: Int) -> fn(Int) -> Int:
            return lambda (x: Int) -> Int: return x + n end;
        end;

        val add5 = make_adder(5);
        val add20 = make_adder(20);
        asserttrue(add5(10) == 15, "add5 should remember 5");
        asserttrue(add20(10) == 30, "add20 should remember 20");
        asserttrue(make_adder(5)(10) == 15, "chained call");
        asserttrue((lambda (x: Int) -> Int: return x + 1 end)(5) == 6, "immediate call");
        "#,
        true,
    )
}

#[test]
fn callback_uses_the_definition_environment_and_caller_arguments() -> Result<(), String> {
    run_source(
        r#"
        def make_adder(n: Int) -> fn(Int) -> Int:
            return lambda (x: Int) -> Int: return x + n end;
        end;

        def apply(f: fn(Int) -> Int, n: Int) -> Int:
            def call(x: Int) -> Int: return f(x) end;
            return call(n);
        end;

        asserttrue(apply(make_adder(5), 100) == 105, "5 from the capture, 100 from the caller");
        "#,
        true,
    )
}

#[test]
fn local_function_shadows_a_callback_only_in_its_block() -> Result<(), String> {
    run_source(
        r#"
        def shadowing(f: fn(Int) -> Int) -> String:
            def f(x: Int) -> String: return "local" end;
            return f(1);
        end;

        def apply(f: fn(Int) -> Int) -> Int:
            if True:
                def f(x: Int) -> String: return "branch" end;
                asserttrue(len(f(1)) == 6, "the branch sees its own f");
            end;
            return f(1);
        end;

        def same_name() -> Int:
            def same_name() -> String: return "inner" end;
            asserttrue(len(same_name()) == 5, "the inner name is callable");
            return 7;
        end;

        val increment = lambda (x: Int) -> Int: return x + 1 end;
        asserttrue(len(shadowing(increment)) == 5, "the function body sees its own f");
        asserttrue(apply(increment) == 2, "the callback is visible after the branch");
        asserttrue(same_name() == 7, "the outer return type belongs to the outer definition");
        "#,
        true,
    )
}

#[test]
fn function_bodies_support_complete_branches_loops_and_implicit_unit() -> Result<(), String> {
    run_source(
        r#"
        val choose = lambda (flag: Boolean) -> Int:
            if flag: return 1 else: return 2 end;
        end;
        val loop_return = lambda () -> Int: while True: return 3 end end;
        val for_return = lambda () -> Int: for n in [4]: return n end end;
        val count = lambda () -> Int:
            var n = 0;
            while n < 2: n = n + 1 end;
            return n;
        end;
        val side_effect = lambda () -> Unit: asserttrue(True, "message") end;
        asserttrue(choose(True) == 1, "then branch");
        asserttrue(choose(False) == 2, "else branch");
        asserttrue(loop_return() == 3, "return from the loop");
        asserttrue(for_return() == 4, "return from the nonempty list");
        asserttrue(count() == 2, "loop updates its enclosing variable");
        side_effect();
        "#,
        true,
    )
}

#[test]
fn nested_lambdas_can_capture_values_from_different_calls() -> Result<(), String> {
    run_source(
        r#"
        def make(a: Int) -> fn(Int) -> fn(Int) -> Int:
            return lambda (b: Int) -> fn(Int) -> Int:
                val sum = a + b;
                return lambda (c: Int) -> Int: return sum + c end;
            end;
        end;

        asserttrue(make(2)(3)(4) == 9, "nested capture");
        "#,
        true,
    )
}

#[test]
fn closures_keep_named_functions_visible_at_definition() -> Result<(), String> {
    run_source(
        r#"
        def make() -> fn() -> Int:
            def helper() -> Int: return 5 end;
            return lambda () -> Int: return helper() end;
        end;

        def apply(f: fn() -> Int) -> Int:
            def helper() -> Int: return 100 end;
            return f();
        end;

        asserttrue(apply(make()) == 5, "helper from the definition environment");
        "#,
        true,
    )
}

#[test]
fn closures_allow_unused_outer_variables_and_mutable_locals() -> Result<(), String> {
    run_source(
        r#"
        val offset = 5;
        var unused = 100;
        val add = lambda (x: Int) -> Int:
            var total = x;
            total = total + offset;
            return total;
        end;
        unused = 200;
        asserttrue(add(10) == 15, "immutable capture and local assignment");
        asserttrue(add(20) == 25, "each call creates fresh locals");
        "#,
        true,
    )
}

#[test]
fn closures_can_keep_a_loop_binding_after_the_iteration() -> Result<(), String> {
    run_source(
        r#"
        var first = lambda () -> Int: return 0 end;
        var last = lambda () -> Int: return 0 end;
        for n in [1, 2]:
            if n == 1: first = lambda () -> Int: return n end end;
            last = lambda () -> Int: return n end;
        end;
        asserttrue(first() == 1, "first iteration");
        asserttrue(last() == 2, "last iteration");
        "#,
        true,
    )
}

#[test]
fn unchecked_calls_also_reject_mutable_captures() {
    for source in [
        "var n = 1; val f = lambda () -> Int: return n end; f();",
        "var n = 1; val f = lambda () -> Int: n = 2; return 0 end; f();",
        "var n = 1; val f = lambda () -> Int: for n in [2]: break end; return n end; f();",
    ] {
        let error = run_source(source, false).unwrap_err();
        assert!(
            error.contains("cannot capture mutable variable 'n'"),
            "{error}"
        );
    }
}

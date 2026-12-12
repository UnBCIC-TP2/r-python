use std::collections::HashSet;

use crate::environment::environment::{Callable, Environment};
use crate::ir::ast::{
    Expression, FuncSignature, Function, Name, Statement, Type, ValueConstructor,
};
use crate::type_checker::expression_type_checker::{check_capture, check_expr};

type ErrorMessage = String;

pub fn check_stmt(
    stmt: Statement,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    match stmt {
        Statement::VarDeclaration(var, expr) => check_var_declaration_stmt(var, expr, env),
        Statement::ValDeclaration(var, expr) => check_val_declaration_stmt(var, expr, env),
        Statement::Sequence(stmt1, stmt2) => check_squence_stmt(stmt1, stmt2, env),
        Statement::Assignment(name, exp) => check_assignment_stmt(name, exp, env),
        Statement::IfThenElse(cond, stmt_then, stmt_else_opt) => {
            check_if_then_else_stmt(cond, stmt_then, stmt_else_opt, env)
        }
        Statement::IfChain {
            branches,
            else_branch,
        } => check_if_chain_stmt(branches, else_branch, env),
        Statement::While(cond, stmt) => check_while_stmt(cond, stmt, env),
        Statement::For(var, expr, stmt) => check_for_stmt(var, expr, stmt, env),
        Statement::FuncDef(function) => check_func_def_stmt(function, env),
        Statement::TypeDeclaration(name, cons) => check_adt_declarations_stmt(name, cons, env),
        Statement::Block(statements_vector) => check_block_statement(statements_vector, env),
        Statement::Return(exp) => check_return_stmt(exp, env),
        Statement::Break => Ok(env.clone()),
        Statement::Continue => Ok(env.clone()),

        Statement::Assert(expr1, errmsg) => check_assert(expr1, errmsg, env),
        Statement::AssertTrue(expr1, errmsg) => check_assert_true(expr1, errmsg, env),
        Statement::AssertFalse(expr1, errmsg) => check_assert_false(expr1, errmsg, env),
        Statement::AssertEQ(lhs, rhs, errmsg) => check_assert_eq(lhs, rhs, errmsg, env),
        Statement::AssertNEQ(lhs, rhs, errmsg) => check_assert_neq(lhs, rhs, errmsg, env),
        Statement::TestDef(function) => check_test_function_stmt(function, env),

        // Statement de expressão: só garante que a expressão é bem-tipada.
        Statement::ExprStmt(exp) => {
            let _ = check_expr(*exp, env)?;
            Ok(env.clone())
        }

        // Metabuiltins são tratados apenas em tempo de execução; do ponto de vista
        // de tipos, não alteram o ambiente.
        Statement::MetaStmt(_) => Ok(env.clone()),

        // AssertFails carrega apenas uma mensagem literal; não há expressão a checar.
        Statement::AssertFails(_) => Ok(env.clone()),

        // ModTestDef agrupa um statement de teste por módulo; checamos o corpo,
        // mas não expomos nada novo no ambiente global.
        Statement::ModTestDef(_, stmt) => {
            let _ = check_stmt(*stmt, env)?;
            Ok(env.clone())
        }
    }
}

pub fn check_block(
    stmt: Statement,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    match stmt {
        Statement::Block(stmts) => {
            let mut block_env = env.clone();
            block_env.push();

            for s in stmts {
                block_env = check_stmt(s, &block_env)?;
            }
            block_env.pop();
            Ok(block_env)
        }
        _ => Err("Expected a block statement".to_string()),
    }
}

fn check_squence_stmt(
    stmt1: Box<Statement>,
    stmt2: Box<Statement>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let new_env = check_stmt(*stmt1, &env)?;
    check_stmt(*stmt2, &new_env)
}

fn check_block_statement(
    statements_vector: Vec<Statement>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let mut new_env = env.clone();
    new_env.push();
    for statement in &statements_vector {
        new_env = check_stmt(statement.clone(), &new_env)?;
    }
    new_env.pop();
    return Ok(new_env);
}

fn check_assignment_stmt(
    name: Name,
    exp: Box<Expression>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let mut new_env = env.clone();
    let exp_type = check_expr(*exp, &new_env)?;

    let Some((mutable, var_type)) = new_env.lookup(&name) else {
        return Err(format!("[Type Error] variable '{:?}' not declared.", name));
    };
    check_capture(&name, mutable, env)?;
    if !mutable {
        return Err(format!(
            "[Type Error] cannot reassign '{:?}' variable, since it was declared as a constant value.",
            name
        ));
    }
    if var_type == Type::TAny {
        new_env.map_variable(name, true, exp_type);
    } else if var_type != exp_type {
        return Err(format!(
            "[Type Error] expected '{:?}', found '{:?}'.",
            var_type, exp_type
        ));
    }
    Ok(new_env)
}

fn check_var_declaration_stmt(
    name: Name,
    exp: Box<Expression>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let mut new_env = env.clone();
    let var_type = new_env.lookup(&name);
    let exp_type = check_expr(*exp, &new_env)?;

    if var_type.is_none() {
        new_env.map_variable(name.clone(), true, exp_type);
        Ok(new_env)
    } else {
        Err(format!(
            "[Type Error] variable '{:?}' already declared",
            name
        ))
    }
}

fn check_val_declaration_stmt(
    name: Name,
    exp: Box<Expression>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let mut new_env = env.clone();
    let var_type = new_env.lookup(&name);
    let exp_type = check_expr(*exp, &new_env)?;

    if var_type.is_none() {
        new_env.map_variable(name.clone(), false, exp_type);
        Ok(new_env)
    } else {
        Err(format!(
            "[Type Error] variable '{:?}' already declared",
            name
        ))
    }
}

fn check_if_then_else_stmt(
    cond: Box<Expression>,
    stmt_then: Box<Statement>,
    stmt_else_opt: Option<Box<Statement>>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let mut new_env = env.clone();
    let cond_type = check_expr(*cond, &new_env)?;
    if cond_type != Type::TBool {
        return Err(
            "[Type Error] a condition in a 'if' statement must be of type boolean.".to_string(),
        );
    }
    let then_env = check_stmt(*stmt_then, &new_env)?;
    if let Some(stmt_else) = stmt_else_opt {
        let else_env = check_stmt(*stmt_else, &new_env)?;
        new_env = merge_environments(&then_env, &else_env)?;
    } else {
        new_env = merge_environments(&new_env, &then_env)?;
    }
    Ok(new_env)
}

fn check_if_chain_stmt(
    branches: Vec<(Box<Expression>, Box<Statement>)>,
    else_branch: Option<Box<Statement>>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    if branches.is_empty() {
        return Err("[Type Error] if-chain must have at least one branch.".to_string());
    }

    let mut branch_envs: Vec<Environment<Type>> = Vec::new();

    for (cond, stmt) in branches {
        let mut local_env = env.clone();
        let cond_type = check_expr(*cond, &local_env)?;
        if cond_type != Type::TBool {
            return Err(
                "[Type Error] a condition in an 'if/elif' branch must be of type boolean."
                    .to_string(),
            );
        }
        local_env = check_stmt(*stmt, &local_env)?;
        branch_envs.push(local_env);
    }

    if let Some(stmt) = else_branch {
        let else_env = check_stmt(*stmt, env)?;
        branch_envs.push(else_env);
    }

    // Mescla progressivamente todos os ambientes resultantes,
    // começando do ambiente original.
    let mut acc_env = env.clone();
    for branch_env in branch_envs {
        acc_env = merge_environments(&acc_env, &branch_env)?;
    }

    Ok(acc_env)
}

fn check_while_stmt(
    cond: Box<Expression>,
    stmt: Box<Statement>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let mut new_env = env.clone();
    let cond_type = check_expr(*cond, &new_env)?;
    if cond_type != Type::TBool {
        return Err(
            "[Type Error] a condition in a 'while' statement must be of type boolean.".to_string(),
        );
    }
    new_env = check_stmt(*stmt, &new_env)?;
    Ok(new_env)
}

// Função auxiliar para determinar o tipo do elemento iterável
fn get_iterable_element_type(expr_type: &Type) -> Result<Type, ErrorMessage> {
    match expr_type {
        Type::TList(base_type) => Ok((**base_type).clone()),
        Type::TString => Ok(Type::TString), // Caracteres como strings
        Type::TTuple(types) => {
            if types.is_empty() {
                return Err("[Type Error] Cannot iterate over empty tuple type".to_string());
            }

            // Verificar se todos os tipos são iguais (tupla homogênea)
            let first_type = &types[0];
            if types.iter().all(|t| t == first_type) {
                Ok(first_type.clone())
            } else {
                Err("[Type Error] Can only iterate over homogeneous tuples (all elements same type)".to_string())
            }
        }
        _ => Err(format!("[Type Error] Type {:?} is not iterable", expr_type)),
    }
}

fn check_for_stmt(
    var: Name,
    expr: Box<Expression>,
    stmt: Box<Statement>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let mut new_env = env.clone();
    // Avaliar o tipo da expressão iterável
    let expr_type = check_expr(*expr, &new_env)?;

    // Determinar o tipo do elemento
    let element_type = get_iterable_element_type(&expr_type)?;

    if new_env.is_outside_lambda_scope(&var) {
        // The iterator can shadow an outer variable without capturing it.
        new_env.push();
        new_env.map_variable(var, false, element_type);
        let mut loop_env = check_stmt(*stmt, &new_env)?;
        loop_env.pop();
        return Ok(loop_env);
    }

    // Regra híbrida:
    // - Se a variável já existe, não cria novo escopo e só checa o corpo.
    // - Se não existe, mapeia a variável no escopo atual (imutável) e checa o corpo.
    if let Some((_mutable, existing_type)) = new_env.lookup(&var) {
        // Permitir TAny e igualdade de tipos
        if existing_type == element_type
            || element_type == Type::TAny
            || existing_type == Type::TAny
        {
            check_stmt(*stmt, &new_env)
        } else {
            Err(format!(
                "[Type Error] Type mismatch for iterator '{:?}': expected {:?}, found {:?}",
                var, existing_type, element_type
            ))
        }
    } else {
        new_env.map_variable(var.clone(), false, element_type);
        check_stmt(*stmt, &new_env)
    }
}

fn check_func_def_stmt(
    function: Function,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let func_signature = FuncSignature::from_func(&function);
    if env
        .get_current_scope()
        .functions
        .contains_key(&func_signature)
    {
        return Err(format!(
            "Function {:?} is defined multiple times",
            func_signature
        ));
    }

    let mut body_env = Environment::new();
    body_env.set_global_functions(env.get_all_functions());
    check_function_body(&function, body_env)?;

    let mut final_env = env.clone();
    final_env.map_function(function);
    Ok(final_env)
}

pub(super) fn check_function_body(
    function: &Function,
    mut body_env: Environment<Type>,
) -> Result<(), ErrorMessage> {
    let func_signature = FuncSignature::from_func(function);
    let mut seen_names = HashSet::new();
    for arg in &function.params {
        if !seen_names.insert(&arg.argument_name) {
            return Err(format!(
                "Duplicate parameter name '{}' found in function '{:?}'",
                arg.argument_name, func_signature
            ));
        }
        body_env.map_variable(arg.argument_name.clone(), false, arg.argument_type.clone());
        // Nested named functions inherit the function table, including callable parameters.
        if let Type::TFunction(_, params) = &arg.argument_type {
            body_env.map_callable(
                FuncSignature {
                    name: arg.argument_name.clone(),
                    argument_types: params.clone(),
                },
                Callable::Parameter(arg.argument_type.clone()),
            );
        }
    }

    body_env.set_current_func(&func_signature);
    body_env.expected_return_type = Some(function.kind.clone());
    body_env.map_function(function.clone());
    if let Some(body) = &function.body {
        check_stmt((**body).clone(), &body_env)?;
        let exits = statement_exits(body);
        if exits.break_loop {
            return Err(format!(
                "[Type Error] 'break' used outside of a loop in {func_signature}"
            ));
        }
        if exits.continue_loop {
            return Err(format!(
                "[Type Error] 'continue' used outside of a loop in {func_signature}"
            ));
        }
        if exits.next && function.kind != Type::TVoid {
            let name = if function.name.is_empty() {
                "lambda".to_string()
            } else {
                func_signature.to_string()
            };
            return Err(format!(
                "[Type Error] {name} can reach the end without returning {}",
                function.kind
            ));
        }
    }
    Ok(())
}

#[derive(Default)]
struct StatementExits {
    next: bool,
    break_loop: bool,
    continue_loop: bool,
}

impl StatementExits {
    fn next_if(next: bool) -> Self {
        Self {
            next,
            ..Self::default()
        }
    }

    fn either(self, other: Self) -> Self {
        Self {
            next: self.next || other.next,
            break_loop: self.break_loop || other.break_loop,
            continue_loop: self.continue_loop || other.continue_loop,
        }
    }

    fn then(self, statement: &Statement) -> Self {
        if self.next {
            Self {
                next: false,
                ..self
            }
            .either(statement_exits(statement))
        } else {
            self
        }
    }
}

// Tracks how execution can leave a statement and consumes loop controls at their loop.
fn statement_exits(stmt: &Statement) -> StatementExits {
    match stmt {
        Statement::Return(_) => StatementExits::default(),
        Statement::Break => StatementExits {
            break_loop: true,
            ..StatementExits::default()
        },
        Statement::Continue => StatementExits {
            continue_loop: true,
            ..StatementExits::default()
        },
        Statement::Sequence(first, rest) => statement_exits(first).then(rest),
        Statement::Block(stmts) => stmts
            .iter()
            .fold(StatementExits::next_if(true), StatementExits::then),
        Statement::IfThenElse(cond, then, otherwise) => {
            branch_exits([(cond.as_ref(), then.as_ref())], otherwise.as_deref())
        }
        Statement::IfChain {
            branches,
            else_branch,
        } => branch_exits(
            branches
                .iter()
                .map(|(cond, body)| (cond.as_ref(), body.as_ref())),
            else_branch.as_deref(),
        ),
        Statement::While(cond, body) => StatementExits::next_if(
            !matches!(**cond, Expression::CTrue) || statement_exits(body).break_loop,
        ),
        Statement::For(_, iterable, body) => {
            let definitely_nonempty = match iterable.as_ref() {
                Expression::ListValue(items) | Expression::Tuple(items) => !items.is_empty(),
                Expression::CString(text) => !text.is_empty(),
                _ => false,
            };
            let exits = statement_exits(body);
            StatementExits::next_if(
                !definitely_nonempty || exits.next || exits.break_loop || exits.continue_loop,
            )
        }
        _ => StatementExits::next_if(true),
    }
}

fn branch_exits<'a>(
    branches: impl IntoIterator<Item = (&'a Expression, &'a Statement)>,
    otherwise: Option<&Statement>,
) -> StatementExits {
    let mut exits = StatementExits::default();
    for (condition, body) in branches {
        if matches!(condition, Expression::CFalse) {
            continue;
        }
        exits = exits.either(statement_exits(body));
        if matches!(condition, Expression::CTrue) {
            return exits;
        }
    }
    exits.either(otherwise.map_or_else(|| StatementExits::next_if(true), statement_exits))
}

fn check_adt_declarations_stmt(
    name: Name,
    cons: Vec<ValueConstructor>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let mut new_env = env.clone();
    new_env.map_adt(name.clone(), cons);
    Ok(new_env)
}

fn check_return_stmt(
    exp: Box<Expression>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let expected_type = env
        .expected_return_type
        .as_ref()
        .ok_or_else(|| "Type checker: No function to return from".to_string())?;
    let ret_type = check_expr(*exp, env)?;

    if &ret_type != expected_type {
        return Err(format!(
            "Error in function {}:
        Actual return type cannot be different from formal return type \n
        Actual return type: {:?} \n
        Formal return type: {:?}",
            env.current_func, ret_type, expected_type
        ));
    }
    Ok(env.clone())
}
//TODO: Apresentar Asserts
fn check_assert(
    expr1: Box<Expression>,
    expr2: Box<Expression>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let type1 = check_expr(*expr1, env)?;
    let type2 = check_expr(*expr2, env)?;

    if type1 != Type::TBool {
        Err("[Type Error] First Assert expression must be of type Boolean.".to_string())
    } else if type2 != Type::TString {
        Err("[Type Error] Second Assert expression must be of type String.".to_string())
    } else {
        Ok(env.clone())
    }
}

fn check_assert_true(
    expr1: Box<Expression>,
    expr2: Box<Expression>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let expr_type = check_expr(*expr1, env)?;
    let expr_type2 = check_expr(*expr2, env)?;
    if expr_type != Type::TBool {
        Err("[Type Error] AssertTrue expression must be of type Boolean.".to_string())
    } else if expr_type2 != Type::TString {
        Err("[Type Error] Second AssertTrue expression must be of type String.".to_string())
    } else {
        Ok(env.clone())
    }
}

fn check_assert_false(
    expr1: Box<Expression>,
    expr2: Box<Expression>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let expr_type = check_expr(*expr1, env)?;
    let expr_type2 = check_expr(*expr2, env)?;
    if expr_type != Type::TBool {
        Err("[Type Error] AssertFalse expression must be of type Boolean.".to_string())
    } else if expr_type2 != Type::TString {
        Err("[Type Error] Second AssertFalse expression must be of type String.".to_string())
    } else {
        Ok(env.clone())
    }
}

fn check_assert_eq(
    lhs: Box<Expression>,
    rhs: Box<Expression>,
    err: Box<Expression>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let lhs_type = check_expr(*lhs, env)?;
    let rhs_type = check_expr(*rhs, env)?;
    let err_type = check_expr(*err, env)?;
    if lhs_type != rhs_type {
        Err(format!(
            "[Type Error] AssertEQ expressions must have the same type. Found {:?} and {:?}.",
            lhs_type, rhs_type
        ))
    } else if err_type != Type::TString {
        Err("[Type Error] Third AssertEQ expression must be of type String.".to_string())
    } else {
        Ok(env.clone())
    }
}

fn check_assert_neq(
    lhs: Box<Expression>,
    rhs: Box<Expression>,
    err: Box<Expression>,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let lhs_type = check_expr(*lhs, env)?;
    let rhs_type = check_expr(*rhs, env)?;
    let err_type = check_expr(*err, env)?;
    if lhs_type != rhs_type {
        Err(format!(
            "[Type Error] AssertNEQ expressions must have the same type. Found {:?} and {:?}.",
            lhs_type, rhs_type
        ))
    } else if err_type != Type::TString {
        Err("[Type Error] Third AssertNEQ expression must be of type String.".to_string())
    } else {
        Ok(env.clone())
    }
}

//TODO: Apresentar TestDef
fn check_test_function_stmt(
    function: Function,
    env: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    if env.lookup_test(&function.name).is_some() {
        return Err(format!(
            "[Type Error] Test function '{}' already exists.",
            function.name
        ));
    }
    if !function.params.is_empty() {
        return Err("[Type Error] Test functions must not have parameters.".into());
    }
    if function.kind != Type::TVoid {
        return Err("[Type Error] Test functions must return void.".into());
    }
    if let Some(ref body) = function.body {
        check_block((**body).clone(), env)?;
    }

    let mut final_env = env.clone();
    final_env.map_test(function);
    Ok(final_env)
}

fn merge_environments(
    env1: &Environment<Type>,
    env2: &Environment<Type>,
) -> Result<Environment<Type>, ErrorMessage> {
    let mut merged = env1.clone();

    // Get all variables defined in either environment
    for (name, (mutable2, type2)) in env2.get_all_variables() {
        if env2.is_outside_lambda_scope(&name) {
            continue;
        }
        match env1.lookup(&name) {
            Some((mutable1, type1)) => {
                // Variable exists in both branches
                // Check mutability first - if either is constant, result must be constant
                let final_mutable = mutable1 && mutable2;

                // Then check types
                if type1 == Type::TAny {
                    // If type1 is TAny, use type2
                    merged.map_variable(name.clone(), final_mutable, type2.clone());
                } else if type2 == Type::TAny {
                    // If type2 is TAny, keep type1
                    merged.map_variable(name.clone(), final_mutable, type1.clone());
                } else if type1 != type2 {
                    return Err(format!(
                        "[Type Error] Variable '{}' has inconsistent types in different branches: '{:?}' and '{:?}'",
                        name, type1, type2
                    ));
                } else {
                    // Types match, update with combined mutability
                    merged.map_variable(name.clone(), final_mutable, type1.clone());
                }
            }
            None => {
                // Variable only exists in else branch - it's conditionally defined
                merged.map_variable(name.clone(), mutable2, type2.clone());
            }
        }
    }

    //TODO: should we merge ADTs and functions?

    Ok(merged)
}

/*
#[cfg(test)]
mod tests {
    use super::*;
    use crate::environment::environment::Environment;
    use crate::ir::ast::Expression::*;
    use crate::ir::ast::FormalArgument;
    use crate::ir::ast::Function;
    use crate::ir::ast::Statement::*;
    use crate::ir::ast::Type;

    #[test]
    fn check_assignment() {
        let env: Environment<Type> = Environment::new();
        // Declare variable 'a' first
        let env = check_stmt(
            Statement::VarDeclaration("a".to_string(), Box::new(CTrue)),
            &env,
        )
        .unwrap();
        let assignment = Assignment("a".to_string(), Box::new(CTrue));

        match check_stmt(assignment, &env) {
            Ok(_) => assert!(true),
            Err(s) => assert!(false, "{}", s),
        }
    }

    #[test]
    fn check_assignment_error2() {
        let env: Environment<Type> = Environment::new();
        // Declare variable 'a' first
        let env = check_stmt(
            Statement::VarDeclaration("a".to_string(), Box::new(CTrue)),
            &env,
        )
        .unwrap();
        let assignment1 = Assignment("a".to_string(), Box::new(CTrue));
        let assignment2 = Assignment("a".to_string(), Box::new(CInt(1)));
        let program = Sequence(Box::new(assignment1), Box::new(assignment2));

        assert!(
            matches!(check_stmt(program, &env), Err(_)),
            "[Type Error on '__main__()'] 'a' has mismatched types: expected 'TBool', found 'TInteger'."
        );
    }

    #[test]
    fn check_if_then_else_error() {
        let env: Environment<Type> = Environment::new();

        let stmt = IfThenElse(
            Box::new(CInt(1)),
            Box::new(Assignment("a".to_string(), Box::new(CInt(1)))),
            Some(Box::new(Assignment("b".to_string(), Box::new(CReal(2.0))))),
        );

        assert!(
            matches!(check_stmt(stmt, &env), Err(_)),
            "[Type Error on '__main__()'] if expression must be boolean."
        );
    }

    #[test]
    fn check_while_error() {
        let env: Environment<Type> = Environment::new();

        let assignment1 = Assignment("a".to_string(), Box::new(CInt(3)));
        let assignment2 = Assignment("b".to_string(), Box::new(CInt(0)));
        let stmt = While(
            Box::new(CInt(1)),
            Box::new(Assignment(
                "b".to_string(),
                Box::new(Add(Box::new(Var("b".to_string())), Box::new(CInt(1)))),
            )),
        );
        let program = Sequence(
            Box::new(assignment1),
            Box::new(Sequence(Box::new(assignment2), Box::new(stmt))),
        );

        assert!(
            matches!(check_stmt(program, &env), Err(_)),
            "[Type Error on '__main__()'] while expression must be boolean."
        );
    }

    #[test]
    #[ignore = "not yet implemented"]
    fn check_func_def() {
        let env: Environment<Type> = Environment::new();

        let func = FuncDef(Function {
            name: "add".to_string(),
            kind: Type::TInteger,
            params: vec![
                FormalArgument::new("a".to_string(), Type::TInteger),
                FormalArgument::new("b".to_string(), Type::TInteger),
            ],
            body: Some(Box::new(Return(Box::new(Add(
                Box::new(Var("a".to_string())),
                Box::new(Var("b".to_string())),
            ))))),
        });
        match check_stmt(func, &env) {
            Ok(_) => assert!(true),
            Err(s) => assert!(false, "{}", s),
        }
    }

    #[test]
    fn test_if_else_consistent_types() {
        let env = Environment::new();
        // Declare variable 'x' first
        let env = check_stmt(
            Statement::VarDeclaration("x".to_string(), Box::new(Expression::CInt(0))),
            &env,
        )
        .unwrap();
        let stmt = Statement::IfThenElse(
            Box::new(Expression::CTrue),
            Box::new(Statement::Assignment(
                "x".to_string(),
                Box::new(Expression::CInt(1)),
            )),
            Some(Box::new(Statement::Assignment(
                "x".to_string(),
                Box::new(Expression::CInt(2)),
            ))),
        );

        // Should succeed - x is consistently an integer in both branches
        assert!(check_stmt(stmt, &env).is_ok());
    }

    #[test]
    fn test_if_else_inconsistent_types() {
        let env = Environment::new();
        let stmt = Statement::IfThenElse(
            Box::new(Expression::CTrue),
            Box::new(Statement::Assignment(
                "x".to_string(),
                Box::new(Expression::CInt(1)),
            )),
            Some(Box::new(Statement::Assignment(
                "x".to_string(),
                Box::new(Expression::CString("hello".to_string())),
            ))),
        );

        // Should fail - x has different types in different branches
        assert!(check_stmt(stmt, &env).is_err());
    }

    #[test]
    fn test_if_else_partial_definition() {
        let env = Environment::new();
        // Declare variable 'x' first
        let env = check_stmt(
            Statement::VarDeclaration("x".to_string(), Box::new(Expression::CInt(0))),
            &env,
        )
        .unwrap();
        let stmt = Statement::Sequence(
            Box::new(Statement::IfThenElse(
                Box::new(Expression::CTrue),
                Box::new(Statement::Assignment(
                    "x".to_string(),
                    Box::new(Expression::CInt(1)),
                )),
                None,
            )),
            Box::new(Statement::Assignment(
                "x".to_string(),
                Box::new(Expression::CInt(2)),
            )),
        );

        // Should succeed - x is conditionally defined in then branch
        // and later used consistently as an integer
        assert!(check_stmt(stmt, &env).is_ok());
    }

    #[test]
    fn test_variable_assignment() {
        let env = Environment::new();
        // Declare variable 'x' first
        let env = check_stmt(
            Statement::VarDeclaration("x".to_string(), Box::new(Expression::CInt(0))),
            &env,
        )
        .unwrap();
        let stmt = Statement::Assignment("x".to_string(), Box::new(Expression::CInt(42)));

        // Should succeed and add x:integer to environment
        let new_env = check_stmt(stmt, &env).unwrap();
        assert_eq!(
            new_env.lookup(&"x".to_string()),
            Some((true, Type::TInteger))
        );
    }

    #[test]
    fn test_variable_reassignment_same_type() {
        let mut env = Environment::new();
        env.map_variable("x".to_string(), true, Type::TInteger);

        let stmt = Statement::Assignment("x".to_string(), Box::new(Expression::CInt(100)));

        // Should succeed - reassigning same type
        assert!(check_stmt(stmt, &env).is_ok());
    }

    #[test]
    fn test_variable_reassignment_different_type() {
        let mut env = Environment::new();
        env.map_variable("x".to_string(), true, Type::TInteger);

        let stmt = Statement::Assignment(
            "x".to_string(),
            Box::new(Expression::CString("hello".to_string())),
        );

        // Should fail - trying to reassign different type
        assert!(check_stmt(stmt, &env).is_err());
    }

    #[test]
    fn test_function_scoping() {
        let mut env: Environment<i32> = Environment::new();

        let global_func = Function {
            name: "global".to_string(),
            kind: Type::TVoid,
            params: Vec::new(),
            body: None,
        };

        let _local_func = Function {
            name: "local".to_string(),
            kind: Type::TVoid,
            params: Vec::new(),
            body: None,
        };

        // Test function scoping
        env.map_function(global_func.clone());
        assert!(env.lookup_function(&"global".to_string()).is_some());
    }

    #[test]
    fn test_for_valid_integer_list() {
        let mut env = Environment::new();
        env.map_variable("sum".to_string(), true, Type::TInteger);
        let stmt = Statement::For(
            "x".to_string(),
            Box::new(Expression::ListValue(vec![
                Expression::CInt(1),
                Expression::CInt(2),
                Expression::CInt(3),
            ])),
            Box::new(Statement::Assignment(
                "sum".to_string(),
                Box::new(Expression::Add(
                    Box::new(Expression::Var("sum".to_string())),
                    Box::new(Expression::Var("x".to_string())),
                )),
            )),
        );
        assert!(check_stmt(stmt, &env).is_ok());
    }

    #[test]
    fn test_for_mixed_type_list() {
        let env = Environment::new();
        let stmt = Statement::For(
            "x".to_string(),
            Box::new(Expression::ListValue(vec![
                Expression::CInt(1),
                Expression::CString("hello".to_string()),
                Expression::CInt(3),
            ])),
            Box::new(Statement::Assignment(
                "x".to_string(),
                Box::new(Expression::CInt(1)),
            )),
        );
        // Should fail - list contains mixed types (integers and strings)
        assert!(check_stmt(stmt, &env).is_err());
    }

    #[test]
    fn test_for_empty_list() {
        let env = Environment::new();
        // Declare variable 'x' first
        let env = check_stmt(
            Statement::VarDeclaration("x".to_string(), Box::new(Expression::CInt(0))),
            &env,
        )
        .unwrap();
        let stmt = Statement::For(
            "x".to_string(),
            Box::new(Expression::ListValue(vec![])),
            Box::new(Statement::Assignment(
                "x".to_string(),
                Box::new(Expression::CInt(1)),
            )),
        );
        // Should succeed - empty list is valid, though no iterations will occur
        assert!(check_stmt(stmt, &env).is_ok());
    }

    #[test]
    fn test_for_iterator_variable_reassignment() {
        let env = Environment::new();
        let stmt = Statement::For(
            "x".to_string(),
            Box::new(Expression::ListValue(vec![
                Expression::CInt(1),
                Expression::CInt(2),
            ])),
            Box::new(Statement::Assignment(
                "x".to_string(),
                Box::new(Expression::CString("invalid".to_string())),
            )),
        );
        // Should fail - trying to assign string to iterator variable when iterating over integers
        assert!(check_stmt(stmt, &env).is_err());
    }

    #[test]
    fn test_for_nested_loops() {
        let env = Environment::new();
        // Declare variable 'sum' first
        let env = check_stmt(
            Statement::VarDeclaration("sum".to_string(), Box::new(Expression::CInt(0))),
            &env,
        )
        .unwrap();
        let stmt = Statement::For(
            "i".to_string(),
            Box::new(Expression::ListValue(vec![
                Expression::CInt(1),
                Expression::CInt(2),
            ])),
            Box::new(Statement::For(
                "j".to_string(),
                Box::new(Expression::ListValue(vec![
                    Expression::CInt(3),
                    Expression::CInt(4),
                ])),
                Box::new(Statement::Assignment(
                    "sum".to_string(),
                    Box::new(Expression::Add(
                        Box::new(Expression::Var("i".to_string())),
                        Box::new(Expression::Var("j".to_string())),
                    )),
                )),
            )),
        );

        // Should succeed - nested loops with proper variable usage
        assert!(check_stmt(stmt, &env).is_ok());
    }

    #[test]
    fn test_for_variable_scope() {
        let mut env = Environment::new();
        env.map_variable("x".to_string(), true, Type::TString); // x is defined as string in outer scope

        let stmt = Statement::For(
            "x".to_string(), // reusing name x as iterator
            Box::new(Expression::ListValue(vec![
                Expression::CInt(1),
                Expression::CInt(2),
            ])),
            Box::new(Statement::Assignment(
                "y".to_string(),
                Box::new(Expression::Var("x".to_string())),
            )),
        );

        // Should not succeed - for loop creates new scope, x is temporarily an integer
        // TODO: Let discuss this case here next class.
        assert!(check_stmt(stmt, &env).is_err());
    }

    #[test]
    fn test_assert_bool_ok() {
        let env: Environment<Type> = Environment::new();
        let stmt = Statement::Assert(
            Box::new(Expression::CTrue),
            Box::new(Expression::CString("msg".to_string())),
        );
        assert!(check_stmt(stmt, &env).is_ok());
    }

    //TODO: Apresentar TypeChecker de Asserts (Testes)
    mod assert_tests {
        use super::*;

        #[test]
        fn test_assert_bool_error() {
            let env: Environment<Type> = Environment::new();
            let stmt = Statement::Assert(
                Box::new(Expression::CInt(1)),                    // não booleano
                Box::new(Expression::CString("msg".to_string())), // segundo argumento pode ser qualquer um válido
            );
            assert!(check_stmt(stmt, &env).is_err());
        }

        #[test]
        fn test_assert_true_ok() {
            let env = Environment::new();
            let stmt = Statement::AssertTrue(
                Box::new(Expression::CTrue),
                Box::new(Expression::CString("ok".to_string())),
            );
            assert!(check_stmt(stmt, &env).is_ok());
        }

        #[test]
        fn test_assert_false_ok() {
            let env = Environment::new();
            let stmt = Statement::AssertFalse(
                Box::new(Expression::CFalse),
                Box::new(Expression::CString("false".to_string())),
            );
            assert!(check_stmt(stmt, &env).is_ok());
        }

        #[test]
        fn test_assert_eq_same_type() {
            let env = Environment::new();
            let stmt = Statement::AssertEQ(
                Box::new(Expression::CInt(1)),
                Box::new(Expression::CInt(2)),
                Box::new(Expression::CString("eq".to_string())),
            );
            assert!(check_stmt(stmt, &env).is_ok());
        }

        #[test]
        fn test_assert_eq_mismatch_type() {
            let env = Environment::new();
            let stmt = Statement::AssertEQ(
                Box::new(Expression::CInt(1)),
                Box::new(Expression::CString("x".to_string())),
                Box::new(Expression::CString("eq".to_string())),
            );
            assert!(check_stmt(stmt, &env).is_err());
        }

        #[test]
        fn test_assert_neq_same_type() {
            let env = Environment::new();
            let stmt = Statement::AssertNEQ(
                Box::new(Expression::CInt(1)),
                Box::new(Expression::CInt(2)),
                Box::new(Expression::CString("neq".to_string())),
            );
            assert!(check_stmt(stmt, &env).is_ok());
        }

        #[test]
        fn test_assert_neq_mismatch_type() {
            let env = Environment::new();
            let stmt = Statement::AssertNEQ(
                Box::new(Expression::CTrue),
                Box::new(Expression::CString("x".to_string())),
                Box::new(Expression::CString("neq".to_string())),
            );
            assert!(check_stmt(stmt, &env).is_err());
        }

        #[test]
        fn test_assert_error_msg_not_string() {
            let env = Environment::new();
            let stmt = Statement::Assert(
                Box::new(Expression::CTrue),
                Box::new(Expression::CTrue), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_err());
        }

        #[test]
        fn test_assert_true_error_msg_not_string() {
            let env = Environment::new();
            let stmt = Statement::AssertTrue(
                Box::new(Expression::CTrue),
                Box::new(Expression::CTrue), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_err());
        }

        #[test]
        fn test_assert_false_error_msg_not_string() {
            let env = Environment::new();
            let stmt = Statement::AssertFalse(
                Box::new(Expression::CFalse),
                Box::new(Expression::CTrue), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_err());
        }

        #[test]
        fn test_assert_eq_error_msg_not_string() {
            let env = Environment::new();
            let stmt = Statement::AssertEQ(
                Box::new(Expression::CTrue),
                Box::new(Expression::CTrue),
                Box::new(Expression::CTrue), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_err());
        }

        #[test]
        fn test_assert_neq_error_msg_not_string() {
            let env = Environment::new();
            let stmt = Statement::AssertNEQ(
                Box::new(Expression::CTrue),
                Box::new(Expression::CFalse),
                Box::new(Expression::CTrue), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_err());
        }

        #[test]
        fn test_assert_error_msg_string() {
            let env = Environment::new();
            let stmt = Statement::Assert(
                Box::new(Expression::CTrue),
                Box::new(Expression::CString("assert".to_string())), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_ok());
        }

        #[test]
        fn test_assert_true_error_msg_string() {
            let env = Environment::new();
            let stmt = Statement::AssertTrue(
                Box::new(Expression::CTrue),
                Box::new(Expression::CString("asserttrue".to_string())), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_ok());
        }

        #[test]
        fn test_assert_false_error_msg_string() {
            let env = Environment::new();
            let stmt = Statement::AssertFalse(
                Box::new(Expression::CFalse),
                Box::new(Expression::CString("assertfalse".to_string())), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_ok());
        }

        #[test]
        fn test_assert_eq_error_msg_string() {
            let env = Environment::new();
            let stmt = Statement::AssertEQ(
                Box::new(Expression::CTrue),
                Box::new(Expression::CTrue),
                Box::new(Expression::CString("eq".to_string())), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_ok());
        }

        #[test]
        fn test_assert_neq_error_msg_string() {
            let env = Environment::new();
            let stmt = Statement::AssertNEQ(
                Box::new(Expression::CTrue),
                Box::new(Expression::CFalse),
                Box::new(Expression::CString("neq".to_string())), // Error message must be a string
            );
            assert!(check_stmt(stmt, &env).is_ok());
        }
    }

    //TODO: Apresentar TypeChecker de TestDef (Testes)
    mod testdef_tests {
        use super::*;

        #[test]
        fn test_check_valid_test_function() {
            let env: Environment<Type> = Environment::new();
            let stmt = TestDef(Function {
                name: "valid_function".to_string(),
                kind: Type::TVoid,
                params: vec![],
                body: Some(Box::new(Block(vec![
                    Statement::VarDeclaration("a".to_string(), Box::new(Expression::CInt(10))),
                    Statement::VarDeclaration("b".to_string(), Box::new(Expression::CInt(5))),
                    Statement::AssertEQ(
                        Box::new(Expression::Add(
                            Box::new(Expression::Var("a".to_string())),
                            Box::new(Expression::Var("b".to_string())),
                        )),
                        Box::new(Expression::CInt(15)),
                        Box::new(Expression::CString("A soma deveria ser 15".to_string())),
                    ),
                ]))),
            });
            assert!(check_stmt(stmt, &env).is_ok());
        }

        #[test]
        fn test_check_test_function_with_params() {
            let env: Environment<Type> = Environment::new();
            let stmt = TestDef(Function {
                name: "invalid_function".to_string(),
                kind: Type::TVoid,
                params: vec![FormalArgument::new("param".to_string(), Type::TString)], // Must have no parameters
                body: None,
            });

            assert!(check_stmt(stmt.clone(), &env).is_err());

            let error = match check_stmt(stmt, &env) {
                Ok(_) => "Expected an error, but got Ok".to_string(),
                Err(error) => error,
            };

            assert_eq!(
                error,
                "[Type Error] Test functions must not have parameters.".to_string()
            );
        }

        #[test]
        fn test_check_test_function_with_non_void_return() {
            let env: Environment<Type> = Environment::new();
            let stmt = TestDef(Function {
                name: "invalid_function".to_string(),
                kind: Type::TInteger, // Must be TVoid!
                params: vec![],
                body: Some(Box::new(Block(vec![
                    Statement::VarDeclaration("a".to_string(), Box::new(Expression::CInt(10))),
                    Statement::VarDeclaration("b".to_string(), Box::new(Expression::CInt(5))),
                    Statement::AssertEQ(
                        Box::new(Expression::Add(
                            Box::new(Expression::Var("a".to_string())),
                            Box::new(Expression::Var("b".to_string())),
                        )),
                        Box::new(Expression::CInt(15)),
                        Box::new(Expression::CString("A soma deveria ser 15".to_string())),
                    ),
                ]))),
            });

            assert!(check_stmt(stmt.clone(), &env).is_err());

            let error = match check_stmt(stmt, &env) {
                Ok(_) => "Expected an error, but got Ok".to_string(),
                Err(error) => error,
            };

            assert_eq!(
                error,
                "[Type Error] Test functions must return void.".to_string()
            );
        }

        #[test]
        fn test_check_duplicate_test_function() {
            let mut env: Environment<Type> = Environment::new();
            let first_func = TestDef(Function {
                name: "duplicate".to_string(),
                kind: Type::TVoid,
                params: vec![],
                body: Some(Box::new(Block(vec![
                    Statement::VarDeclaration("a".to_string(), Box::new(Expression::CInt(10))),
                    Statement::VarDeclaration("b".to_string(), Box::new(Expression::CInt(5))),
                    Statement::AssertEQ(
                        Box::new(Expression::Add(
                            Box::new(Expression::Var("a".to_string())),
                            Box::new(Expression::Var("b".to_string())),
                        )),
                        Box::new(Expression::CInt(15)),
                        Box::new(Expression::CString("A soma deveria ser 15".to_string())),
                    ),
                ]))),
            });

            env = check_stmt(first_func, &env).unwrap();

            let stmt = TestDef(Function {
                name: "duplicate".to_string(),
                kind: Type::TVoid,
                params: vec![],
                body: Some(Box::new(Block(vec![
                    Statement::VarDeclaration("a".to_string(), Box::new(Expression::CInt(10))),
                    Statement::VarDeclaration("b".to_string(), Box::new(Expression::CInt(5))),
                    Statement::AssertEQ(
                        Box::new(Expression::Add(
                            Box::new(Expression::Var("a".to_string())),
                            Box::new(Expression::Var("b".to_string())),
                        )),
                        Box::new(Expression::CInt(15)),
                        Box::new(Expression::CString("A soma deveria ser 15".to_string())),
                    ),
                ]))),
            });

            assert!(check_stmt(stmt.clone(), &env).is_err());

            let error = match check_stmt(stmt, &env) {
                Ok(_) => "Expected an error, but got Ok".to_string(),
                Err(error) => error,
            };

            assert_eq!(
                error,
                "[Type Error] Test function 'duplicate' already exists.".to_string()
            );
        }
    }
}
*/

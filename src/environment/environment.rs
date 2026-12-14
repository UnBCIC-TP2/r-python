use crate::ir::ast::{FuncSignature, Function, Name, Type, ValueConstructor};
use indexmap::IndexMap;
use std::collections::{HashMap, HashSet, LinkedList};
use std::fmt::Debug;

#[derive(Clone)]
pub struct Scope<A> {
    pub variables: HashMap<Name, (bool, A)>,
    pub functions: HashMap<FuncSignature, Callable<A>>,
    pub adts: HashMap<Name, Vec<ValueConstructor>>,
    pub tests: IndexMap<Name, Function>,
}

#[derive(Clone)]
pub enum Callable<A> {
    Definition(Function),
    Parameter(A),
}

impl<A: Clone> Scope<A> {
    fn new() -> Scope<A> {
        Scope {
            variables: HashMap::new(),
            functions: HashMap::new(),
            adts: HashMap::new(),
            tests: IndexMap::new(),
        }
    }

    fn map_variable(&mut self, var: Name, mutable: bool, value: A) {
        self.variables.insert(var, (mutable, value));
    }

    fn map_test(&mut self, test: Function) {
        self.tests.insert(test.name.clone(), test);
    }

    fn map_adt(&mut self, name: Name, adt: Vec<ValueConstructor>) {
        self.adts.insert(name.clone(), adt);
    }

    fn lookup_var(&self, var: &Name) -> Option<(bool, A)> {
        self.variables
            .get(var)
            .map(|(mutable, value)| (*mutable, value.clone()))
    }

    fn update_var(&mut self, var: &Name, value: A) -> bool {
        if let Some((mutable, slot)) = self.variables.get_mut(var) {
            *slot = value;
            let _ = mutable;
            true
        } else {
            false
        }
    }

    fn remove_var(&mut self, var: &Name) -> bool {
        self.variables.remove(var).is_some()
    }

    fn lookup_var_or_func(&self, name: &Name) -> Option<FuncOrVar<A>> {
        if let Some(value) = self.lookup_var(name) {
            return Some(FuncOrVar::Var(value));
        }
        self.functions.iter().find_map(|(signature, callable)| {
            if &signature.name == name {
                Some(FuncOrVar::Func(callable.clone()))
            } else {
                None
            }
        })
    }

    fn capture_immutables<'a>(&'a self, placeholder: &A, seen: &mut HashSet<&'a Name>) -> Self {
        Self {
            variables: self
                .variables
                .iter()
                .filter(|(name, _)| seen.insert(name))
                .map(|(name, (mutable, value))| {
                    // A mutable name still shadows outer bindings, but its value is not captured.
                    let captured = if *mutable { placeholder } else { value };
                    (name.clone(), (*mutable, captured.clone()))
                })
                .collect(),
            functions: self.functions.clone(),
            adts: self.adts.clone(),
            tests: IndexMap::new(),
        }
    }

    fn lookup_test(&self, name: &Name) -> Option<&Function> {
        self.tests.get(name)
    }

    fn lookup_adt(&self, name: &Name) -> Option<&Vec<ValueConstructor>> {
        self.adts.get(name)
    }
}

#[derive(Clone)]
pub struct Environment<A: Clone + Debug> {
    pub current_func: FuncSignature,
    pub(crate) expected_return_type: Option<Type>,
    pub globals: Scope<A>,
    pub stack: LinkedList<Scope<A>>,
    lambda_outer_depth: Option<usize>,
}

impl<A: Clone + Debug> Environment<A> {
    pub fn new() -> Environment<A> {
        Environment {
            current_func: FuncSignature::new(),
            expected_return_type: None,
            globals: Scope::new(),
            stack: LinkedList::new(),
            lambda_outer_depth: None,
        }
    }

    pub fn get_current_func(&self) -> FuncSignature {
        self.current_func.clone()
    }

    pub fn get_current_scope(&self) -> &Scope<A> {
        self.stack.front().unwrap_or(&self.globals)
    }

    pub fn set_current_func(&mut self, func_signature: &FuncSignature) {
        self.current_func = func_signature.clone();
    }

    pub fn set_global_functions(&mut self, global_functions: HashMap<FuncSignature, Callable<A>>) {
        self.globals.functions = global_functions;
    }

    pub fn map_variable(&mut self, var: Name, mutable: bool, value: A) {
        match self.stack.front_mut() {
            None => self.globals.map_variable(var, mutable, value),
            Some(top) => top.map_variable(var, mutable, value),
        }
    }

    pub fn map_function(&mut self, function: Function) {
        let signature = FuncSignature::from_func(&function);
        self.map_callable(signature, Callable::Definition(function));
    }

    pub(crate) fn map_callable(&mut self, signature: FuncSignature, callable: Callable<A>) {
        let scope = self.stack.front_mut().unwrap_or(&mut self.globals);
        scope.functions.insert(signature, callable);
    }

    pub fn map_test(&mut self, test: Function) {
        match self.stack.front_mut() {
            None => self.globals.map_test(test),
            Some(top) => top.map_test(test),
        }
    }

    pub fn map_adt(&mut self, name: Name, cons: Vec<ValueConstructor>) {
        match self.stack.front_mut() {
            None => self.globals.map_adt(name, cons),
            Some(top) => top.map_adt(name, cons),
        }
    }

    pub fn lookup(&self, var: &Name) -> Option<(bool, A)> {
        for scope in self.stack.iter() {
            if let Some(value) = scope.lookup_var(var) {
                return Some(value);
            }
        }
        self.globals.lookup_var(var)
    }

    /// Update an existing variable in the nearest scope where it's defined.
    /// Returns true if the variable existed and was updated; false otherwise.
    pub fn update_existing_variable(&mut self, var: &Name, value: A) -> bool {
        for scope in self.stack.iter_mut() {
            if scope.update_var(var, value.clone()) {
                return true;
            }
        }
        self.globals.update_var(var, value)
    }

    /// Remove a variable from the nearest scope where it's defined.
    /// Returns true if something was removed; false otherwise.
    pub fn remove_variable(&mut self, var: &Name) -> bool {
        for scope in self.stack.iter_mut() {
            if scope.remove_var(var) {
                return true;
            }
        }
        self.globals.remove_var(var)
    }

    pub fn lookup_function(&self, func_signature: &FuncSignature) -> Option<&Function> {
        match self.lookup_callable(func_signature)? {
            Callable::Definition(function) => Some(function),
            Callable::Parameter(_) => None,
        }
    }

    pub(crate) fn lookup_callable(&self, signature: &FuncSignature) -> Option<&Callable<A>> {
        self.stack
            .iter()
            .chain(std::iter::once(&self.globals))
            .find_map(|scope| scope.functions.get(signature))
    }

    pub fn lookup_var_or_func(&self, name: &Name) -> Option<FuncOrVar<A>> {
        self.stack
            .iter()
            .chain(std::iter::once(&self.globals))
            .find_map(|scope| scope.lookup_var_or_func(name))
    }

    pub fn lookup_test(&self, name: &Name) -> Option<&Function> {
        for scope in self.stack.iter() {
            if let Some(test) = scope.lookup_test(name) {
                return Some(test);
            }
        }
        self.globals.lookup_test(name)
    }

    pub fn get_all_tests(&self) -> Vec<Function> {
        let mut tests = Vec::new();
        for scope in self.stack.iter() {
            for test in scope.tests.values() {
                tests.push(test.clone());
            }
        }
        for test in self.globals.tests.values() {
            tests.push(test.clone());
        }
        tests
    }

    pub fn lookup_adt(&self, name: &Name) -> Option<&Vec<ValueConstructor>> {
        for scope in self.stack.iter() {
            if let Some(cons) = scope.lookup_adt(name) {
                return Some(cons);
            }
        }
        self.globals.lookup_adt(name)
    }

    pub fn scoped_function(&self) -> bool {
        !self.stack.is_empty()
    }

    pub fn push(&mut self) {
        self.stack.push_front(Scope::new());
    }

    pub(crate) fn push_lambda_scope(&mut self) {
        self.lambda_outer_depth = Some(self.stack.len());
        self.push();
    }

    pub(crate) fn capture_immutables(&self, placeholder: &A) -> Self {
        let mut seen = HashSet::new();
        let stack = self
            .stack
            .iter()
            .map(|scope| scope.capture_immutables(placeholder, &mut seen))
            .collect();
        Self {
            current_func: FuncSignature::new(),
            expected_return_type: None,
            globals: self.globals.capture_immutables(placeholder, &mut seen),
            stack,
            lambda_outer_depth: None,
        }
    }

    /// Check whether a lookup within a lambda would have to search its outer scopes.
    pub(crate) fn is_outside_lambda_scope(&self, name: &Name) -> bool {
        self.lambda_outer_depth.is_some_and(|outer_depth| {
            let local_scope_count = self.stack.len() - outer_depth;
            !self
                .stack
                .iter()
                .take(local_scope_count)
                .any(|scope| scope.variables.contains_key(name))
        })
    }

    pub fn pop(&mut self) {
        self.stack.pop_front();
    }

    pub fn get_all_variables(&self) -> Vec<(Name, (bool, A))> {
        let mut vars = Vec::new();

        for scope in self.stack.iter() {
            for (name, value) in &scope.variables {
                if !vars.iter().any(|(n, _)| n == name) {
                    vars.push((name.clone(), value.clone()));
                }
            }
        }

        for (name, value) in &self.globals.variables {
            if !vars.iter().any(|(n, _)| n == name) {
                vars.push((name.clone(), value.clone()));
            }
        }
        vars
    }

    /// The type checker ensures that each function is defined only once.
    pub fn get_all_functions(&self) -> HashMap<FuncSignature, Callable<A>> {
        let mut all_functions = HashMap::new();
        for (func_signature, func) in &self.globals.functions {
            all_functions.insert(func_signature.clone(), func.clone());
        }
        for scope in self.stack.iter().rev() {
            for (func_signature, func) in &scope.functions {
                all_functions.insert(func_signature.clone(), func.clone());
            }
        }
        all_functions
    }
}

pub enum FuncOrVar<A> {
    Func(Callable<A>),
    Var((bool, A)),
}

pub struct TestResult {
    pub name: Name,
    pub result: bool,
    pub error: Option<String>,
}

impl TestResult {
    pub fn new(name: Name, result: bool, error: Option<String>) -> Self {
        TestResult {
            name,
            result,
            error,
        }
    }
}

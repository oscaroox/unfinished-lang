use ast::Program;
use parser::parse;
use std::cell::RefCell;
use std::error::Error;
use std::rc::Rc;

#[derive(Debug, Clone)]
pub struct Module {
    absolute_path: String,
    ast: Program,
    imports: std::collections::HashMap<String, Rc<RefCell<Module>>>,
}

pub struct ModuleLoader {
    cache: std::collections::HashMap<String, Rc<RefCell<Module>>>,
}

impl ModuleLoader {
    pub fn new() -> Self {
        ModuleLoader {
            cache: std::collections::HashMap::new(),
        }
    }

    pub fn load_entry_point(
        &mut self,
        entry_path: &str,
    ) -> Result<Rc<RefCell<Module>>, Box<dyn Error>> {
        let absolute_path = std::fs::canonicalize(entry_path)?
            .to_string_lossy()
            .to_string();

        self.load_module(&absolute_path)
    }

    pub fn load_module(&mut self, path: &str) -> Result<Rc<RefCell<Module>>, Box<dyn Error>> {
        if let Some(cached) = self.cache.get(path) {
            return Ok(cached.clone());
        }

        let content = std::fs::read_to_string(path)?;
        let (ast_tree, _) = parse(&content);

        let module = Rc::new(RefCell::new(Module {
            absolute_path: path.to_string(),
            ast: ast_tree.clone(),
            imports: std::collections::HashMap::new(),
        }));

        self.cache.insert(path.to_string(), module.clone());

        let import_nodes = ast_tree
            .iter()
            .filter_map(|expr| {
                if let ast::Expression::ImportExpr(import) = expr {
                    Some(import)
                } else {
                    None
                }
            })
            .collect::<Vec<_>>();

        for import in import_nodes {
            let import_path = import.specifier.to_string();
            if !self.cache.contains_key(&import_path) {
                if let Ok(imported_module) = self.load_module(&import_path) {
                    module.borrow_mut().imports.insert(
                        import.kind.clone().unwrap_or_else(|| import_path.clone()),
                        imported_module,
                    );
                }
            }
        }

        Ok(module)
    }
}

// add test cases for the loader
#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    #[test]
    fn test_load_module() {
        let mut loader = ModuleLoader::new();
        let module = loader.load_module("tests/test_module.unf").unwrap();
        assert!(!module.borrow().imports.is_empty());
    }

    #[test]
    fn test_load_entry_point() {
        let mut loader = ModuleLoader::new();
        let module = loader.load_entry_point("tests/entry_point.unf").unwrap();
        assert!(!module.borrow().imports.is_empty());
    }

    // test for error handling
    #[test]
    fn test_load_non_existent_module() {
        let mut loader = ModuleLoader::new();
        let result = loader.load_module("tests/non_existent.unf");
        assert!(result.is_err());
        assert_eq!(
            result.unwrap_err().to_string(),
            "No such file or directory (os error 2)"
        );
    }

    #[test]
    fn test_module_caching() {
        let mut loader = ModuleLoader::new();
        let path = "tests/test_module.unf";
        let first = loader.load_module(path).unwrap();
        let second = loader.load_module(path).unwrap();
        assert!(Rc::ptr_eq(&first, &second));
    }

    #[test]
    fn test_import_aliasing() {
        let mut loader = ModuleLoader::new();
        let module = loader.load_module("tests/alias_import.unf").unwrap();
        let imports = &module.borrow().imports;
        assert!(imports.contains_key("my_alias"));
    }

    #[test]
    fn test_empty_imports() {
        let mut loader = ModuleLoader::new();
        let module = loader.load_module("tests/no_imports.unf").unwrap();
        assert!(module.borrow().imports.is_empty());
    }

    #[test]
    fn test_nested_imports() {
        let mut loader = ModuleLoader::new();
        let module = loader.load_module("tests/nested_imports.unf").unwrap();
        let imports = &module.borrow().imports;
        assert!(imports.contains_key("nested"));
        let nested_module = imports.get("nested").unwrap();
        assert!(!nested_module.borrow().imports.is_empty());
    }
}

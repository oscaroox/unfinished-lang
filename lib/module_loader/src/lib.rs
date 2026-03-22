use std::cell::RefCell;
use std::error::Error;
use std::rc::Rc;
mod loader;

pub fn load_modules(entry_path: &str) -> Result<Rc<RefCell<loader::Module>>, Box<dyn Error>> {
    let mut loader = loader::ModuleLoader::new();
    let module = loader.load_entry_point(entry_path)?;

    Ok(module)
}

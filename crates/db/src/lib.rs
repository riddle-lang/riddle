pub mod file;
pub mod parse;

use salsa::Storage;

#[salsa::db]
pub trait Db: salsa::Database {}

#[salsa::db]
impl<T: salsa::Database> Db for T {}

#[salsa::db]
#[derive(Default, Clone)]
pub struct Database {
    storage: Storage<Self>,
}

#[salsa::db]
impl salsa::Database for Database {}

impl Database{
    pub fn with_event(callback: impl Fn(salsa::Event) + Send + Sync + 'static) -> Self {
        Self{
            storage: Storage::new(Some(Box::new(callback))),
        }
    }
}

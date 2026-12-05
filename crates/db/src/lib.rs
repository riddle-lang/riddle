pub mod file;
pub mod parse;

use std::sync::{Arc, Mutex};
use salsa::Storage;

#[salsa::db]
pub trait Db: salsa::Database {}

#[salsa::db]
impl<T: salsa::Database> Db for T {}

#[salsa::db]
#[derive(Default, Clone)]
pub struct RiddleDb {
    storage: Storage<Self>,
    pub logs: Arc<Mutex<Option<Vec<String>>>>
}

#[salsa::db]
impl salsa::Database for RiddleDb {}

impl RiddleDb{
    /// Creates a new instance configured with an event callback.
    pub fn with_event(callback: impl Fn(salsa::Event) + Send + Sync + 'static) -> Self {
        Self{
            storage: Storage::new(Some(Box::new(callback))),
            logs: Arc::new(Mutex::new(None))
        }
    }

    /// Creates a new instance whose storage records Salsa `WillExecute` events.
    pub fn with_tracing() -> Self {
        let logs: Arc<Mutex<Option<Vec<String>>>> = Arc::new(Mutex::new(Some(Vec::new())));
        let logs_ref = logs.clone();
        Self {
            storage: Storage::new(Some(Box::new(move |event| {
                if let salsa::EventKind::WillExecute { database_key } = event.kind
                    && let Some(buf) = &mut *logs_ref.lock().unwrap()
                {
                    buf.push(format!("WillExecute({database_key:?})"));
                }
            }))),
            logs,
        }
    }
}

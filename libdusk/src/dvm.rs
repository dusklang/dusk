use std::collections::HashMap;
use std::sync::mpsc::{self, RecvTimeoutError, TryRecvError};
use std::thread::{self, ThreadId};
use std::sync::{Mutex, LazyLock};
use std::thread_local;
use std::time::Duration;

use crate::driver::DRIVER;
use crate::interpreter::{Interpreter, Result as EvalResult, Value};
use crate::mir::{CompilerTestCase, FunctionRef};
use crate::ty::Type;

pub enum Call {
    Direct(DirectCall),
    CompilerTest(CompilerTestCase),
}

pub struct DirectCall {
    pub func_ref: FunctionRef,
    pub arguments: Vec<Value>,
    pub generic_arguments: Vec<Type>,
}

pub enum Response {
    Direct(EvalResult<Value>),
    CompilerTest { passed: bool },
    CommunicationError,
}

pub enum MessageKind {
    Connect(mpsc::Sender<Response>),
    Call(Call),
}

struct Message {
    kind: MessageKind,
    id: ThreadId,
}

#[derive(Debug)]
pub enum Error {
    CoordinatorAlreadyCreated,
    NoCoordinatorCreated,
    UnableToConnect,
    UnableToSendMessage,
    UnableToRecvResponse,
}

type Result<T> = std::result::Result<T, Error>;

pub struct DvmServerCoordinator {
    receiver: mpsc::Receiver<Message>,
    senders: HashMap<ThreadId, mpsc::Sender<Response>>,
}

pub fn launch_coordinator_thread() {
    let coordinator = DvmServerCoordinator::new().unwrap();
    thread::spawn(|| {
        coordinator.run()
    });
}

pub fn send_message(message: MessageKind) -> Result<Response> {
    SERVER.with(|server| {
        server.send_message(message)
    })
}

impl DvmServerCoordinator {
    fn new() -> Result<DvmServerCoordinator> {
        let mut shared_sender = SHARED_SENDER.lock().unwrap();
        if shared_sender.is_some() {
            return Err(Error::CoordinatorAlreadyCreated);
        }
        let (sender, receiver) = mpsc::channel();
        *shared_sender = Some(sender);

        Ok(DvmServerCoordinator { receiver, senders: Default::default() })
    }

    fn run(mut self) {
        let (call_tx, call_rx) = mpsc::channel::<Call>();
        let (call_response_tx, call_response_rx) = mpsc::channel::<Response>();
        thread::spawn(move || {
            while let Ok(call) = call_rx.recv() {
                let driver = DRIVER.read().unwrap().clone();
                let mut interp = Interpreter::new(&driver);
                let res: Response = match call {
                    Call::Direct(call) => {
                        interp.clear();
                        let result = interp.call_direct(call.func_ref, call.arguments, call.generic_arguments);
                        Response::Direct(result)
                    },
                    Call::CompilerTest(test_case) => {
                        interp.clear();
                        let passed = interp.compiler_test_call_direct(&test_case);
                        Response::CompilerTest { passed }
                    },
                };
                _ = call_response_tx.send(res);
            }
        });
        loop {
            let Ok(message) = self.receiver.recv() else {
                break;
            };

            match message.kind {
                MessageKind::Call(call) => {
                    if call_tx.send(call).is_err() {
                        break;
                    }

                    self.wait_for_response(&call_response_rx, message.id);
                },
                MessageKind::Connect(_) => self.handle_message(message),
            }
        }
    }

    fn wait_for_response(&mut self, call_response_rx: &mpsc::Receiver<Response>, id: ThreadId) {
        loop {
            match call_response_rx.recv_timeout(Duration::from_millis(50)) {
                Ok(response) => {
                    self.senders[&id].send(response).unwrap();
                    return;
                },
                Err(RecvTimeoutError::Disconnected) => {
                    self.senders[&id].send(Response::CommunicationError).unwrap();
                    return;
                },
                Err(RecvTimeoutError::Timeout) => {},
            }

            match self.receiver.try_recv() {
                Ok(message) => {
                    self.handle_message(message);
                },
                Err(TryRecvError::Empty) => continue,
                Err(TryRecvError::Disconnected) => return,
            }
        }
    }

    fn handle_message(&mut self, message: Message) {
        match message.kind {
            MessageKind::Call(_) => unimplemented!("unable to accept another call while the previous one is still in-flight"),
            MessageKind::Connect(new_sender) => {
                self.senders.insert(message.id, new_sender);
            }
        }
    }
}

pub struct DvmServer {
    sender: mpsc::Sender<Message>,
    receiver: mpsc::Receiver<Response>,
    id: ThreadId,
}

impl Default for DvmServer {
    fn default() -> Self {
        DvmServer::new().unwrap()
    }
}


impl DvmServer {
    fn new() -> Result<DvmServer> {
        let sender = SHARED_SENDER.lock().unwrap();
        let Some(sender) = &*sender else {
            return Err(Error::NoCoordinatorCreated);
        };
        let sender = sender.clone();
        let id = thread::current().id();
        let (response_sender, receiver) = mpsc::channel();
        sender.send(Message { kind: MessageKind::Connect(response_sender), id })
            .map_err(|_| Error::UnableToConnect)?;
        Ok(DvmServer { sender, receiver, id })
    }

    fn send_message(&self, message: MessageKind) -> Result<Response> {
        self.sender.send(Message { kind: message, id: self.id }).map_err(|_| Error::UnableToSendMessage)?;
        let response = self.receiver.recv().map_err(|_| Error::UnableToRecvResponse)?;
        Ok(response)
    }
}

thread_local! {
    static SERVER: DvmServer = DvmServer::new().unwrap();
}

static SHARED_SENDER: LazyLock<Mutex<Option<mpsc::Sender<Message>>>> = LazyLock::new(|| Mutex::new(None));

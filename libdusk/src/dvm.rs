use std::sync::mpsc;
use std::thread;
use std::sync::{Mutex, LazyLock};
use std::thread_local;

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
    Call(Call),
}

struct Message {
    kind: MessageKind,
    response_sender: mpsc::Sender<Response>,
}

#[derive(Debug)]
pub enum Error {
    CoordinatorAlreadyCreated,
    NoCoordinatorCreated,
    UnableToSendMessage,
    UnableToRecvResponse,
}

type Result<T> = std::result::Result<T, Error>;

pub struct DvmServerCoordinator {
    receiver: mpsc::Receiver<Message>,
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

        Ok(DvmServerCoordinator { receiver })
    }

    fn run(self) {
        loop {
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
            let response_sender = loop {
                let Ok(message) = self.receiver.recv() else {
                    return;
                };

                match message.kind {
                    MessageKind::Call(call) => {
                        if call_tx.send(call).is_err() {
                            break message.response_sender;
                        }

                        if let Ok(response) = call_response_rx.recv() {
                            _ = message.response_sender.send(response);
                        } else {
                            break message.response_sender;
                        }
                    },
                }
            };
            _ = response_sender.send(Response::CommunicationError);
        }
    }
}

pub struct DvmServer {
    sender: mpsc::Sender<Message>,
    receiver: mpsc::Receiver<Response>,
    response_sender: mpsc::Sender<Response>,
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
        let (response_sender, receiver) = mpsc::channel();
        Ok(DvmServer { sender, receiver, response_sender })
    }

    fn send_message(&self, message: MessageKind) -> Result<Response> {
        self.sender.send(Message { kind: message, response_sender: self.response_sender.clone() }).map_err(|_| Error::UnableToSendMessage)?;
        let response = self.receiver.recv().map_err(|_| Error::UnableToRecvResponse)?;
        Ok(response)
    }
}

thread_local! {
    static SERVER: DvmServer = DvmServer::new().unwrap();
}

static SHARED_SENDER: LazyLock<Mutex<Option<mpsc::Sender<Message>>>> = LazyLock::new(|| Mutex::new(None));

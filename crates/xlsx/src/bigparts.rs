use std::io::Read;
use std::sync::{mpsc, Arc};

#[derive(Clone)]
pub(crate) struct Shared(pub(crate) Arc<Vec<u8>>);

impl AsRef<[u8]> for Shared {
    fn as_ref(&self) -> &[u8] {
        &self.0
    }
}

pub(crate) type Archive = zip::ZipArchive<std::io::Cursor<Shared>>;

const PIECE: usize = 2 << 20;

pub(crate) enum Msg {
    Piece(Vec<u8>),
    End,
    Fail(String),
}

pub(crate) struct Stream {
    rx: mpsc::Receiver<Msg>,

    pub(crate) size: usize,
}

impl Stream {
    pub(crate) fn next(&self) -> Msg {
        self.rx
            .recv()
            .unwrap_or_else(|_| Msg::Fail("the inflating thread stopped".into()))
    }

    #[cfg(test)]
    pub(crate) fn of(pieces: Vec<Vec<u8>>) -> Stream {
        let (tx, rx) = mpsc::channel();
        let size = pieces.iter().map(Vec::len).sum();
        for p in pieces {
            tx.send(Msg::Piece(p)).unwrap();
        }
        tx.send(Msg::End).unwrap();
        Stream { rx, size }
    }

    pub(crate) fn rest(&self, mut got: Vec<u8>) -> Result<Vec<u8>, String> {
        loop {
            match self.next() {
                Msg::Piece(p) => got.extend_from_slice(&p),
                Msg::End => return Ok(got),
                Msg::Fail(e) => return Err(e),
            }
        }
    }
}

enum State {
    Inline,
    Stream(Stream),
    Ready(Vec<u8>),

    Lent,
    Failed(String),
}

struct Entry {
    name: String,

    index: usize,
    part: usize,
    size: usize,

    served: bool,
    state: State,
}

#[derive(Default)]
pub(crate) struct BigParts {
    entries: Vec<Entry>,
}

pub(crate) enum Lent {
    Bytes(usize, Vec<u8>),
    Stream(usize, Stream),
}

fn inflate_all(zip: &mut Archive, index: usize, name: &str) -> Result<Vec<u8>, String> {
    let mut f = zip.by_index(index).map_err(|e| e.to_string())?;
    let mut v = Vec::with_capacity(f.size().min(1 << 28) as usize);
    f.read_to_end(&mut v).map_err(|e| format!("{name}: {e}"))?;
    Ok(v)
}

impl BigParts {
    pub(crate) fn add(&mut self, name: String, index: usize, part: usize, size: u64) {
        self.entries.push(Entry {
            name,
            index,
            part,
            size: size.min(1 << 28) as usize,
            served: false,
            state: State::Inline,
        });
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub(crate) fn start(&mut self, zip: &Shared, first: &[&str]) {
        if self.entries.is_empty() || rayon::current_num_threads() <= 1 {
            return;
        }
        let mut order: Vec<usize> = Vec::new();
        for n in first {
            let n = n.trim_start_matches('/');
            if let Some(i) = self
                .entries
                .iter()
                .position(|e| e.name == n && matches!(e.state, State::Inline))
            {
                if !order.contains(&i) {
                    order.push(i);
                }
            }
        }
        for (i, e) in self.entries.iter().enumerate() {
            if matches!(e.state, State::Inline) && !order.contains(&i) {
                order.push(i);
            }
        }
        let mut jobs = Vec::new();
        for i in order {
            let (tx, rx) = mpsc::channel();
            let e = &mut self.entries[i];
            e.state = State::Stream(Stream { rx, size: e.size });
            jobs.push((e.index, e.name.clone(), tx));
        }
        let zip = zip.clone();
        std::thread::spawn(move || {
            let mut archive = match zip::ZipArchive::new(std::io::Cursor::new(zip)) {
                Ok(a) => a,
                Err(e) => {
                    for (_, _, tx) in jobs {
                        let _ = tx.send(Msg::Fail(e.to_string()));
                    }
                    return;
                }
            };
            for (index, name, tx) in jobs {
                let mut f = match archive.by_index(index) {
                    Ok(f) => f,
                    Err(e) => {
                        let _ = tx.send(Msg::Fail(e.to_string()));
                        continue;
                    }
                };
                let msg = loop {
                    let mut v = Vec::with_capacity(PIECE);
                    match f.by_ref().take(PIECE as u64).read_to_end(&mut v) {
                        Ok(0) => break Msg::End,
                        Ok(_) => {
                            let _ = tx.send(Msg::Piece(v));
                        }
                        Err(e) => break Msg::Fail(format!("{name}: {e}")),
                    }
                };
                let _ = tx.send(msg);
            }
        });
    }

    pub(crate) fn take(&mut self, zip: &mut Archive, name: &str) -> Option<Result<Lent, String>> {
        let i = self
            .entries
            .iter()
            .position(|e| e.name == name && !e.served)?;
        let e = &mut self.entries[i];
        e.served = true;
        Some(match std::mem::replace(&mut e.state, State::Lent) {
            State::Inline => match inflate_all(zip, e.index, &e.name) {
                Ok(v) => Ok(Lent::Bytes(i, v)),
                Err(m) => {
                    e.state = State::Failed(m.clone());
                    Err(m)
                }
            },
            State::Stream(s) => Ok(Lent::Stream(i, s)),
            State::Ready(v) => Ok(Lent::Bytes(i, v)),
            State::Failed(m) => {
                e.state = State::Failed(m.clone());
                Err(m)
            }
            State::Lent => unreachable!("a large part is lent once"),
        })
    }

    pub(crate) fn take_bytes(
        &mut self,
        zip: &mut Archive,
        name: &str,
    ) -> Option<Result<(usize, Vec<u8>), String>> {
        Some(match self.take(zip, name)? {
            Ok(Lent::Bytes(i, v)) => Ok((i, v)),
            Ok(Lent::Stream(i, s)) => {
                let got = Vec::with_capacity(s.size);
                match s.rest(got) {
                    Ok(v) => Ok((i, v)),
                    Err(m) => {
                        self.fail(i, m.clone());
                        Err(m)
                    }
                }
            }
            Err(m) => Err(m),
        })
    }

    pub(crate) fn give_back(&mut self, i: usize, v: Vec<u8>) {
        self.entries[i].state = State::Ready(v);
    }

    pub(crate) fn fail(&mut self, i: usize, m: String) {
        self.entries[i].state = State::Failed(m);
    }

    pub(crate) fn finish(&mut self, zip: &mut Archive) -> Result<Vec<(usize, Vec<u8>)>, String> {
        self.finish_with(zip, false)
    }

    fn finish_with(
        &mut self,
        zip: &mut Archive,
        lent_ok: bool,
    ) -> Result<Vec<(usize, Vec<u8>)>, String> {
        let mut out = Vec::with_capacity(self.entries.len());
        let mut first_err = None;
        for e in &mut self.entries {
            let got = match std::mem::replace(&mut e.state, State::Lent) {
                State::Inline => inflate_all(zip, e.index, &e.name),
                State::Stream(s) => s.rest(Vec::with_capacity(s.size)),
                State::Ready(v) => Ok(v),
                State::Failed(m) => Err(m),
                State::Lent if lent_ok => continue,
                State::Lent => Err(format!("{}: not given back", e.name)),
            };

            e.state = State::Inline;
            match got {
                Ok(v) => out.push((e.part, v)),
                Err(m) => {
                    e.state = State::Failed(m.clone());
                    first_err.get_or_insert(m);
                }
            }
        }
        match first_err {
            Some(m) => Err(m),
            None => Ok(out),
        }
    }

    pub(crate) fn first_error(&mut self, zip: &mut Archive) -> Option<String> {
        self.finish_with(zip, true).err()
    }
}

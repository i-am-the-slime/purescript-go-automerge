//! A C interface to an Automerge document holding one text at the root key "text", for the Go
//! side of the PureScript binding. Offsets are UTF-8 bytes. Every function catches panics and
//! reports failures as `AmOut { failed: true, .. }` with "<kind>\t<message>" as the payload.

use std::collections::{HashMap, HashSet};
use std::panic::{catch_unwind, AssertUnwindSafe};

use automerge::transaction::{CommitOptions, Transactable};
use automerge::{
    ActorId, AutoCommit, ChangeHash, Cursor, CursorPosition, LoadOptions, ObjId, ObjType,
    PatchAction, ReadDoc, ScalarValueRef, TextEncoding, Value, ValueRef, ROOT,
};
use serde::Serialize;

const TEXT_KEY: &str = "text";

pub struct Document {
    doc: AutoCommit,
    /// What each change of the history is, as far as `am_diff` needs it, read once per change:
    /// changes never change, and reading them back out of Automerge walks the whole document.
    history: ChangeIndex,
    /// The text's elements at the version `am_diff` compared to last, mostly the latest, which
    /// every note's comparison goes to.
    latest: Option<(Vec<ChangeHash>, ObjId, Elements)>,
    /// What `am_diff` answered, by the two versions: a version never changes, so neither does
    /// the answer. Notes that start from the same version ask the same.
    diffs: HashMap<(Vec<ChangeHash>, Vec<ChangeHash>), Vec<u8>>,
    /// What `am_changes` answered last, and at which heads: reading the changes back out of
    /// Automerge walks the whole document.
    changes: Option<(Vec<ChangeHash>, Vec<u8>)>,
}

/// The changes read so far: each one's dependencies and the elements it deleted, and the heads
/// the document had when they were read, so only what came since is read next time.
#[derive(Default)]
struct ChangeIndex {
    read_at: Vec<ChangeHash>,
    changes: HashMap<ChangeHash, IndexedChange>,
}

struct IndexedChange {
    dependencies: Vec<ChangeHash>,
    actor: String,
    /// The object and element of each delete operation.
    deletes: Vec<(ObjId, ObjId)>,
}

#[repr(C)]
pub struct AmOut {
    ptr: *mut u8,
    len: usize,
    failed: bool,
}

struct Failure {
    kind: &'static str,
    message: String,
}

fn fail<T>(kind: &'static str, message: impl ToString) -> Result<T, Failure> {
    Err(Failure { kind, message: message.to_string() })
}

fn other(error: impl ToString) -> Failure {
    Failure { kind: "other", message: error.to_string() }
}

/// Hands nothing out as a null pointer: Go must never see Rust's dangling pointer for an empty
/// allocation.
fn out_of(bytes: Vec<u8>, failed: bool) -> AmOut {
    if bytes.is_empty() {
        return AmOut { ptr: std::ptr::null_mut(), len: 0, failed };
    }
    let boxed = bytes.into_boxed_slice();
    let len = boxed.len();
    let ptr = Box::into_raw(boxed) as *mut u8;
    AmOut { ptr, len, failed }
}

fn guarded(body: impl FnOnce() -> Result<Vec<u8>, Failure>) -> AmOut {
    match catch_unwind(AssertUnwindSafe(body)) {
        Ok(Ok(bytes)) => out_of(bytes, false),
        Ok(Err(Failure { kind, message })) => out_of(format!("{kind}\t{message}").into_bytes(), true),
        Err(panic) => {
            let message = panic
                .downcast_ref::<&str>()
                .map(|text| text.to_string())
                .or_else(|| panic.downcast_ref::<String>().cloned())
                .unwrap_or_else(|| "unknown panic".to_string());
            out_of(format!("panic\t{message}").into_bytes(), true)
        }
    }
}

unsafe fn bytes<'a>(ptr: *const u8, len: usize) -> &'a [u8] {
    if len == 0 {
        &[]
    } else {
        std::slice::from_raw_parts(ptr, len)
    }
}

unsafe fn string<'a>(ptr: *const u8, len: usize) -> Result<&'a str, Failure> {
    std::str::from_utf8(bytes(ptr, len)).or_else(|error| fail("utf8", error))
}

unsafe fn heads_from(ptr: *const u8, len: usize) -> Result<Vec<ChangeHash>, Failure> {
    bytes(ptr, len)
        .chunks(32)
        .map(|chunk| ChangeHash::try_from(chunk).or_else(|error| fail("heads", error)))
        .collect()
}

fn heads_bytes(heads: &[ChangeHash]) -> Vec<u8> {
    heads.iter().flat_map(|hash| hash.0).collect()
}

fn text_object(doc: &AutoCommit) -> Result<ObjId, Failure> {
    match doc.get(ROOT, TEXT_KEY).map_err(other)? {
        Some((Value::Object(ObjType::Text), id)) => Ok(id),
        _ => fail("no-text", "the document has no text at the root key \"text\""),
    }
}

fn known_heads(doc: &mut AutoCommit, heads: &[ChangeHash]) -> Result<(), Failure> {
    for hash in heads {
        if doc.get_change_by_hash(hash).is_none() {
            return fail("heads", hash);
        }
    }
    Ok(())
}

/// The document as it was at `heads`, with a new random actor. Automerge's own `fork_at` takes a
/// change twice when two changes depend on it (as after a merge) and then fails on the duplicate
/// sequence number; here every ancestor is taken once.
fn fork_at(doc: &mut AutoCommit, heads: &[ChangeHash]) -> Result<AutoCommit, Failure> {
    let changes = doc.get_changes(&[]);
    let dependencies: HashMap<ChangeHash, Vec<ChangeHash>> =
        changes.iter().map(|change| (change.hash(), change.deps().to_vec())).collect();
    let mut wanted: HashSet<ChangeHash> = HashSet::new();
    let mut waiting: Vec<ChangeHash> = heads.to_vec();
    while let Some(hash) = waiting.pop() {
        if wanted.insert(hash) {
            waiting.extend(dependencies.get(&hash).into_iter().flatten().cloned());
        }
    }
    let mut fork = AutoCommit::new_with_encoding(TextEncoding::Utf8CodeUnit);
    fork.set_actor(ActorId::random());
    let ancestors: Vec<_> = changes.into_iter().filter(|change| wanted.contains(&change.hash())).collect();
    fork.apply_changes(ancestors).or_else(|error| fail("heads", error))?;
    Ok(fork)
}

fn text_at(doc: &AutoCommit, heads: &[ChangeHash]) -> Result<String, Failure> {
    if heads.is_empty() {
        return Ok(String::new());
    }
    match doc.get_at(ROOT, TEXT_KEY, heads).map_err(other)? {
        Some((Value::Object(ObjType::Text), id)) => doc.text_at(id, heads).map_err(other),
        _ => Ok(String::new()),
    }
}

fn check_offset(text: &str, offset: usize) -> Result<(), Failure> {
    if offset > text.len() {
        fail("range", offset)
    } else if !text.is_char_boundary(offset) {
        fail("boundary", offset)
    } else {
        Ok(())
    }
}

#[no_mangle]
pub unsafe extern "C" fn am_free(ptr: *mut u8, len: usize) {
    if !ptr.is_null() {
        drop(Box::from_raw(std::ptr::slice_from_raw_parts_mut(ptr, len)));
    }
}

#[no_mangle]
pub unsafe extern "C" fn am_free_doc(document: *mut Document) {
    if !document.is_null() {
        drop(Box::from_raw(document));
    }
}

fn handing_out(doc: AutoCommit, document: *mut *mut Document) -> Vec<u8> {
    unsafe { *document = Box::into_raw(Box::new(Document { doc, history: ChangeIndex::default(), latest: None, diffs: HashMap::new(), changes: None })) };
    vec![]
}

#[no_mangle]
pub unsafe extern "C" fn am_create(
    actor: *const u8,
    actor_len: usize,
    text: *const u8,
    text_len: usize,
    message: *const u8,
    message_len: usize,
    time: i64,
    document: *mut *mut Document,
) -> AmOut {
    guarded(|| {
        if actor_len == 0 {
            return fail("actor", "an actor needs a name");
        }
        let mut doc = AutoCommit::new_with_encoding(TextEncoding::Utf8CodeUnit);
        doc.set_actor(ActorId::from(bytes(actor, actor_len)));
        let id = doc.put_object(ROOT, TEXT_KEY, ObjType::Text).map_err(other)?;
        doc.splice_text(&id, 0, 0, string(text, text_len)?).map_err(other)?;
        doc.commit_with(commit_options(string(message, message_len)?, time));
        Ok(handing_out(doc, document))
    })
}

/// An empty message is no message.
fn commit_options(message: &str, time: i64) -> CommitOptions {
    let options = CommitOptions::default().with_time(time);
    if message.is_empty() {
        options
    } else {
        options.with_message(message)
    }
}

#[no_mangle]
pub unsafe extern "C" fn am_load(data: *const u8, len: usize, document: *mut *mut Document) -> AmOut {
    guarded(|| {
        let options = LoadOptions::new().text_encoding(TextEncoding::Utf8CodeUnit);
        let doc = AutoCommit::load_with_options(bytes(data, len), options)
            .or_else(|error| fail("load", error))?;
        text_object(&doc)?;
        Ok(handing_out(doc, document))
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_save(document: *mut Document) -> AmOut {
    guarded(|| Ok((*document).doc.save()))
}

#[no_mangle]
pub unsafe extern "C" fn am_text(
    document: *mut Document,
    heads: *const u8,
    heads_len: usize,
    at_heads: bool,
) -> AmOut {
    guarded(|| {
        let doc = &mut (*document).doc;
        if at_heads {
            let heads = heads_from(heads, heads_len)?;
            known_heads(doc, &heads)?;
            Ok(text_at(doc, &heads)?.into_bytes())
        } else {
            let id = text_object(doc)?;
            Ok(doc.text(id).map_err(other)?.into_bytes())
        }
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_set_actor(document: *mut Document, actor: *const u8, len: usize) -> AmOut {
    guarded(|| {
        if len == 0 {
            return fail("actor", "an actor needs a name");
        }
        (*document).doc.set_actor(ActorId::from(bytes(actor, len)));
        Ok(vec![])
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_actor(document: *mut Document) -> AmOut {
    guarded(|| Ok((*document).doc.get_actor().to_bytes().to_vec()))
}

#[no_mangle]
pub unsafe extern "C" fn am_splice(
    document: *mut Document,
    at: usize,
    delete: usize,
    text: *const u8,
    len: usize,
) -> AmOut {
    guarded(|| {
        let doc = &mut (*document).doc;
        let id = text_object(doc)?;
        let current = doc.text(&id).map_err(other)?;
        check_offset(&current, at)?;
        let end = at.checked_add(delete).ok_or_else(|| other("deletion too long"))?;
        check_offset(&current, end)?;
        doc.splice_text(&id, at, delete as isize, string(text, len)?).map_err(other)?;
        Ok(vec![])
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_update_text(document: *mut Document, text: *const u8, len: usize) -> AmOut {
    guarded(|| {
        let doc = &mut (*document).doc;
        let id = text_object(doc)?;
        doc.update_text(&id, string(text, len)?).map_err(other)?;
        Ok(vec![])
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_commit(
    document: *mut Document,
    message: *const u8,
    len: usize,
    time: i64,
) -> AmOut {
    guarded(|| {
        let options = commit_options(string(message, len)?, time);
        Ok((*document).doc.commit_with(options).map(|hash| hash.0.to_vec()).unwrap_or_default())
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_heads(document: *mut Document) -> AmOut {
    guarded(|| Ok(heads_bytes(&(*document).doc.get_heads())))
}

#[derive(Serialize)]
struct ChangeOut {
    hash: String,
    actor: String,
    seq: u64,
    message: Option<String>,
    time: i64,
    deps: Vec<String>,
}

#[no_mangle]
pub unsafe extern "C" fn am_changes(document: *mut Document) -> AmOut {
    guarded(|| {
        let Document { doc, changes: answered, history, .. } = &mut *document;
        let heads = doc.get_heads();
        if let Some((at, answer)) = answered {
            if *at == heads {
                return Ok(answer.clone());
            }
        }
        let all = doc.get_changes(&[]);
        // Read once, the changes go into the index `am_diff` works from too.
        if history.read_at != heads {
            history.read(&all, heads.clone());
        }
        let changes: Vec<ChangeOut> = all
            .into_iter()
            .map(|change| ChangeOut {
                hash: change.hash().to_string(),
                actor: change.actor_id().to_hex_string(),
                seq: change.seq(),
                message: change.message().cloned(),
                time: change.timestamp(),
                deps: change.deps().iter().map(|hash| hash.to_string()).collect(),
            })
            .collect();
        let answer = serde_json::to_vec(&changes).map_err(other)?;
        *answered = Some((heads, answer.clone()));
        Ok(answer)
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_fork(
    document: *mut Document,
    heads: *const u8,
    heads_len: usize,
    at_heads: bool,
    forked: *mut *mut Document,
) -> AmOut {
    guarded(|| {
        let doc = &mut (*document).doc;
        let fork = if at_heads {
            let heads = heads_from(heads, heads_len)?;
            known_heads(doc, &heads)?;
            fork_at(doc, &heads)?
        } else {
            doc.fork()
        };
        Ok(handing_out(fork, forked))
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_merge(document: *mut Document, other_document: *mut Document) -> AmOut {
    guarded(|| {
        if std::ptr::eq(document, other_document) {
            return Ok(vec![]);
        }
        (*document).doc.merge(&mut (*other_document).doc).map_err(other)?;
        Ok(vec![])
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_cursor(document: *mut Document, at: usize) -> AmOut {
    guarded(|| {
        let doc = &mut (*document).doc;
        let id = text_object(doc)?;
        let current = doc.text(&id).map_err(other)?;
        check_offset(&current, at)?;
        let position = if at == current.len() { CursorPosition::End } else { CursorPosition::Index(at) };
        Ok(doc.get_cursor(&id, position, None).map_err(other)?.to_string().into_bytes())
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_resolve(document: *mut Document, cursor: *const u8, len: usize) -> AmOut {
    guarded(|| {
        let doc = &mut (*document).doc;
        let id = text_object(doc)?;
        let cursor = Cursor::try_from(string(cursor, len)?).or_else(|error| fail("cursor", error))?;
        let offset = doc.get_cursor_position(&id, &cursor, None).or_else(|error| fail("cursor", error))?;
        Ok(offset.to_string().into_bytes())
    })
}

/// One run of an edit: inserted or deleted text, at an offset in the text as it is after the
/// edits before it, with the actors that made it.
#[derive(Serialize)]
struct EditOut {
    inserted: bool,
    at: usize,
    text: String,
    actors: Vec<String>,
}

/// What a version's patches did to the text, as (offset in the text before them, deleted text,
/// inserted text), assuming the patches go left to right, as Automerge makes them.
struct Splice {
    before: usize,
    after: usize,
    deleted: String,
    inserted: String,
}

/// An insertion right before a deletion, or a deletion right before an insertion, is one splice
/// that replaces text.
fn splices(doc: &mut AutoCommit, text_before: String, before: &[ChangeHash], after: &[ChangeHash]) -> Result<Vec<Splice>, Failure> {
    let id = match doc.get_at(ROOT, TEXT_KEY, after).map_err(other)? {
        Some((Value::Object(ObjType::Text), id)) => id,
        _ => return Ok(vec![]),
    };
    let mut current = text_before;
    let mut shift: isize = 0;
    let mut result: Vec<Splice> = vec![];
    for patch in doc.diff(before, after) {
        if patch.obj != id {
            continue;
        }
        match patch.action {
            PatchAction::SpliceText { index, value, .. } => {
                let inserted = value.make_string();
                current.insert_str(index, &inserted);
                shift += inserted.len() as isize;
                match result.last_mut() {
                    Some(last) if last.inserted.is_empty() && last.after == index => last.inserted = inserted,
                    _ => result.push(Splice {
                        before: (index as isize - shift + inserted.len() as isize) as usize,
                        after: index,
                        deleted: String::new(),
                        inserted,
                    }),
                }
            }
            PatchAction::DeleteSeq { index, length } => {
                let deleted: String = current.drain(index..index + length).collect();
                shift -= length as isize;
                match result.last_mut() {
                    Some(last) if last.deleted.is_empty() && last.after + last.inserted.len() == index => {
                        last.deleted = deleted
                    }
                    _ => result.push(Splice {
                        before: (index as isize - shift - length as isize) as usize,
                        after: index,
                        deleted,
                        inserted: String::new(),
                    }),
                }
            }
            _ => {}
        }
    }
    Ok(result)
}

/// The text's elements as they were at some heads, in order, each with the byte offset it starts
/// at. Read once, so looking up the element at an offset doesn't walk the text again each time.
struct Elements {
    starts: Vec<usize>,
    ids: Vec<ObjId>,
    length: usize,
    text: String,
}

impl Elements {
    fn at(doc: &AutoCommit, id: &ObjId, heads: &[ChangeHash]) -> Elements {
        let mut elements = Elements { starts: vec![], ids: vec![], length: 0, text: String::new() };
        for item in doc.list_range_at(id, .., heads) {
            elements.starts.push(elements.length);
            elements.ids.push(item.id());
            elements.length += width(&item.value);
            if let ValueRef::Scalar(ScalarValueRef::Str(piece)) = &item.value {
                elements.text.push_str(piece);
            }
        }
        elements
    }

    /// The element covering a byte offset, if the offset is inside the text.
    fn covering(&self, offset: usize) -> Option<&ObjId> {
        if offset >= self.length {
            return None;
        }
        let index = self.starts.partition_point(|start| *start <= offset) - 1;
        self.ids.get(index)
    }
}

/// How many UTF-8 bytes an element of a text takes up.
fn width(value: &ValueRef) -> usize {
    match value {
        ValueRef::Scalar(ScalarValueRef::Str(text)) => text.len(),
        _ => 1,
    }
}

/// The actor that made an element.
fn element_actor(element: &ObjId) -> Option<String> {
    match element {
        ObjId::Id(_, actor, _) => Some(actor.to_hex_string()),
        ObjId::Root => None,
    }
}

/// Which actors deleted each element, by element, over the changes between two versions. A
/// change's delete operations name the element they delete, so each change is read once, when
/// the index first meets it; working it out from a diff per change walked the whole document
/// once for every change since `before`.
fn deleters(history: &ChangeIndex, id: &ObjId, before: &[ChangeHash], after: &[ChangeHash]) -> HashMap<ObjId, Vec<String>> {
    let mut by_element: HashMap<ObjId, Vec<String>> = HashMap::new();
    for change in history.between(before, after) {
        for (_, element) in change.deletes.iter().filter(|(object, _)| object == id) {
            let actors = by_element.entry(element.clone()).or_default();
            if !actors.contains(&change.actor) {
                actors.push(change.actor.clone());
                actors.sort();
            }
        }
    }
    by_element
}

impl ChangeIndex {
    /// Reads the changes the document got since the index last looked.
    fn catch_up(&mut self, doc: &mut AutoCommit) {
        let heads = doc.get_heads();
        if heads == self.read_at {
            return;
        }
        let since = doc.get_changes(&self.read_at);
        self.read(&since, heads);
    }

    /// Takes in changes read out of the document at `heads`, those it doesn't know yet.
    fn read(&mut self, changes: &[automerge::Change], heads: Vec<ChangeHash>) {
        use automerge::legacy::{ElementId, Key, ObjectId, OpType};
        let object = |id: &ObjectId| match id {
            ObjectId::Id(op) => ObjId::Id(op.0, op.1.clone(), 0),
            ObjectId::Root => ObjId::Root,
        };
        for change in changes {
            if self.changes.contains_key(&change.hash()) {
                continue;
            }
            let expanded = change.decode();
            let deletes = expanded
                .operations
                .iter()
                .filter(|op| matches!(op.action, OpType::Delete))
                .filter_map(|op| match &op.key {
                    Key::Seq(ElementId::Id(element)) => Some((object(&op.obj), ObjId::Id(element.0, element.1.clone(), 0))),
                    _ => None,
                })
                .collect();
            self.changes.insert(
                change.hash(),
                IndexedChange { dependencies: change.deps().to_vec(), actor: expanded.actor_id.to_hex_string(), deletes },
            );
        }
        self.read_at = heads;
    }

    fn knows(&self, heads: &[ChangeHash]) -> Result<(), Failure> {
        match heads.iter().find(|hash| !self.changes.contains_key(hash)) {
            Some(unknown) => fail("heads", unknown),
            None => Ok(()),
        }
    }

    /// The changes `after` is made of that `before` isn't: two walks over the change graph,
    /// without building the document at either version.
    fn between(&self, before: &[ChangeHash], after: &[ChangeHash]) -> Vec<&IndexedChange> {
        let known = self.ancestors(before, &HashSet::new());
        self.ancestors(after, &known).iter().filter_map(|hash| self.changes.get(hash)).collect()
    }

    /// `heads` and every change they depend on, short of those in `stop`.
    fn ancestors(&self, heads: &[ChangeHash], stop: &HashSet<ChangeHash>) -> HashSet<ChangeHash> {
        let mut found: HashSet<ChangeHash> = HashSet::new();
        let mut waiting: Vec<ChangeHash> = heads.to_vec();
        while let Some(hash) = waiting.pop() {
            if !stop.contains(&hash) && found.insert(hash) {
                waiting.extend(self.changes.get(&hash).into_iter().flat_map(|change| change.dependencies.iter().cloned()));
            }
        }
        found
    }
}

/// Splits text into runs of characters that share the same actors.
fn runs(text: &str, actors_at: impl Fn(usize) -> Vec<String>) -> Vec<(usize, String, Vec<String>)> {
    let mut result: Vec<(usize, String, Vec<String>)> = vec![];
    for (offset, character) in text.char_indices() {
        let actors = actors_at(offset);
        match result.last_mut() {
            Some((_, run, run_actors)) if *run_actors == actors => run.push(character),
            _ => result.push((offset, character.to_string(), actors)),
        }
    }
    result
}

#[no_mangle]
pub unsafe extern "C" fn am_diff(
    document: *mut Document,
    before: *const u8,
    before_len: usize,
    after: *const u8,
    after_len: usize,
) -> AmOut {
    guarded(|| {
        let Document { doc, history, latest, diffs, .. } = &mut *document;
        let before = heads_from(before, before_len)?;
        let after = heads_from(after, after_len)?;
        if let Some(answered) = diffs.get(&(before.clone(), after.clone())) {
            return Ok(answered.clone());
        }
        history.catch_up(doc);
        history.knows(&before)?;
        history.knows(&after)?;
        let id = match doc.get_at(ROOT, TEXT_KEY, &after).map_err(other)? {
            Some((Value::Object(ObjType::Text), id)) => id,
            _ => return serde_json::to_vec(&Vec::<EditOut>::new()).map_err(other),
        };
        // The text before and its elements in one walk, when it is the same text object then.
        let before_elements = Elements::at(doc, &id, &before);
        let same_text = before.is_empty() || matches!(doc.get_at(ROOT, TEXT_KEY, &before).map_err(other)?, Some((_, ref then)) if *then == id);
        let text_before = if same_text { before_elements.text.clone() } else { text_at(doc, &before)? };
        let edits = splices(doc, text_before, &before, &after)?;
        let deleted_by = if edits.iter().any(|edit| !edit.deleted.is_empty()) {
            deleters(history, &id, &before, &after)
        } else {
            HashMap::new()
        };
        if !matches!(latest, Some((heads, object, _)) if *heads == after && *object == id) {
            *latest = Some((after.clone(), id.clone(), Elements::at(doc, &id, &after)));
        }
        let after_elements = &latest.as_ref().expect("just read").2;
        let mut result = vec![];
        for edit in edits {
            for (_, text, actors) in runs(&edit.deleted, |offset| {
                before_elements
                    .covering(edit.before + offset)
                    .and_then(|element| deleted_by.get(element).cloned())
                    .unwrap_or_default()
            }) {
                result.push(EditOut { inserted: false, at: edit.after, text, actors });
            }
            for (offset, text, actors) in runs(&edit.inserted, |offset| {
                after_elements.covering(edit.after + offset).and_then(element_actor).into_iter().collect()
            }) {
                result.push(EditOut { inserted: true, at: edit.after + offset, text, actors });
            }
        }
        let answer = serde_json::to_vec(&result).map_err(other)?;
        if diffs.len() >= 256 {
            diffs.clear();
        }
        diffs.insert((before, after), answer.clone());
        Ok(answer)
    })
}

/// What this side knows of one peer it syncs the document with: Automerge's sync state.
pub struct Peer {
    state: automerge::sync::State,
}

#[no_mangle]
pub unsafe extern "C" fn am_new_peer(peer: *mut *mut Peer) -> AmOut {
    guarded(|| {
        *peer = Box::into_raw(Box::new(Peer { state: automerge::sync::State::new() }));
        Ok(vec![])
    })
}

#[no_mangle]
pub unsafe extern "C" fn am_free_peer(peer: *mut Peer) {
    if !peer.is_null() {
        drop(Box::from_raw(peer));
    }
}

/// The next sync message for the peer; nothing (no bytes) when the peer has everything, or
/// hasn't answered the last one yet.
#[no_mangle]
pub unsafe extern "C" fn am_sync_message(document: *mut Document, peer: *mut Peer) -> AmOut {
    use automerge::sync::SyncDoc;
    guarded(|| {
        let doc = &mut (*document).doc;
        Ok(doc.sync().generate_sync_message(&mut (*peer).state).map(|message| message.encode()).unwrap_or_default())
    })
}

/// Takes in a sync message from the peer: what it has, and the changes it sends.
#[no_mangle]
pub unsafe extern "C" fn am_receive_sync_message(document: *mut Document, peer: *mut Peer, data: *const u8, len: usize) -> AmOut {
    use automerge::sync::SyncDoc;
    guarded(|| {
        let message = automerge::sync::Message::decode(bytes(data, len)).or_else(|error| fail("sync", error))?;
        let doc = &mut (*document).doc;
        doc.sync().receive_sync_message(&mut (*peer).state, message).map_err(other)?;
        text_object(doc)?;
        Ok(vec![])
    })
}

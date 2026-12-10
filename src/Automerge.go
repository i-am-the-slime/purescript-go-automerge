package ffi

/*
#cgo LDFLAGS: -lautomerge_ffi
#cgo darwin LDFLAGS: -framework CoreFoundation -framework Security
#cgo linux LDFLAGS: -lm -ldl -lpthread
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

typedef struct Document Document;
typedef struct { unsigned char *ptr; size_t len; bool failed; } AmOut;

void am_free(unsigned char *ptr, size_t len);
void am_free_doc(Document *document);
AmOut am_create(const unsigned char *actor, size_t actor_len, const unsigned char *text, size_t text_len, const unsigned char *message, size_t message_len, int64_t time, Document **document);
AmOut am_load(const unsigned char *data, size_t len, Document **document);
AmOut am_save(Document *document);
AmOut am_text(Document *document, const unsigned char *heads, size_t heads_len, bool at_heads);
AmOut am_set_actor(Document *document, const unsigned char *actor, size_t len);
AmOut am_actor(Document *document);
AmOut am_splice(Document *document, size_t at, size_t del, const unsigned char *text, size_t len);
AmOut am_update_text(Document *document, const unsigned char *text, size_t len);
AmOut am_commit(Document *document, const unsigned char *message, size_t len, int64_t time);
AmOut am_heads(Document *document);
AmOut am_changes(Document *document);
AmOut am_fork(Document *document, const unsigned char *heads, size_t heads_len, bool at_heads, Document **forked);
AmOut am_merge(Document *document, Document *other);
AmOut am_cursor(Document *document, size_t at);
AmOut am_resolve(Document *document, const unsigned char *cursor, size_t len);
AmOut am_diff(Document *document, const unsigned char *before, size_t before_len, const unsigned char *after, size_t after_len);
typedef struct Peer Peer;
AmOut am_new_peer(Peer **peer);
void am_free_peer(Peer *peer);
AmOut am_sync_message(Document *document, Peer *peer);
AmOut am_receive_sync_message(Document *document, Peer *peer, const unsigned char *data, size_t len);
*/
import "C"

import (
	"encoding/hex"
	"encoding/json"
	"fmt"
	"runtime"
	"strconv"
	"strings"
	"sync"
	"time"
	"unicode"
	"unicode/utf8"
	"unsafe"
)

// Document is an Automerge document behind a lock, so that goroutines can share it.
type Document = *lockedDocument

type lockedDocument struct {
	lock   sync.Mutex
	handle *C.Document
}

type failure struct{ kind, message string }

func CreateImpl[R any](failed func(string) func(string) R, created func(Document) R, actor string, message string, text string) R {
	return guarded(failed, func() R {
		var handle *C.Document
		out := C.am_create(bytesOf(actor), C.size_t(len(actor)), bytesOf(text), C.size_t(len(text)), bytesOf(message), C.size_t(len(message)), C.int64_t(time.Now().UnixMilli()), &handle)
		if _, problem := payload(out); problem != nil {
			return failed(problem.kind)(problem.message)
		}
		return created(adopt(handle))
	})
}

func LoadImpl[R any](failed func(string) func(string) R, loaded func(Document) R, data []byte) R {
	return guarded(failed, func() R {
		var handle *C.Document
		if _, problem := payload(C.am_load(bytesOf(data), C.size_t(len(data)), &handle)); problem != nil {
			return failed(problem.kind)(problem.message)
		}
		return loaded(adopt(handle))
	})
}

func SaveImpl[R any](failed func(string) func(string) R, saved func([]byte) R, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		data, problem := payload(C.am_save(handle))
		return saved(data), problem
	})
}

func TextImpl[R any](failed func(string) func(string) R, read func(string) R, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		text, problem := payload(C.am_text(handle, nil, 0, false))
		return read(string(text)), problem
	})
}

func TextAtImpl[R any](failed func(string) func(string) R, read func(string) R, heads []string, document Document) R {
	return withHeads(failed, document, heads, func(handle *C.Document, raw []byte) (R, *failure) {
		text, problem := payload(C.am_text(handle, bytesOf(raw), C.size_t(len(raw)), true))
		return read(string(text)), problem
	})
}

func SetActorImpl[R any](failed func(string) func(string) R, done R, actor string, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		_, problem := payload(C.am_set_actor(handle, bytesOf(actor), C.size_t(len(actor))))
		return done, problem
	})
}

func ActorImpl[R any, A any](failed func(string) func(string) R, found func(A) R, named func(string) A, unnamed func(string) A, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		actor, problem := payload(C.am_actor(handle))
		return found(actorOf(named, unnamed, hex.EncodeToString(actor))), problem
	})
}

func SpliceImpl[R any](failed func(string) func(string) R, done R, at int, del int, text string, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		if at < 0 || del < 0 {
			return done, &failure{"range", strconv.Itoa(min(at, del))}
		}
		_, problem := payload(C.am_splice(handle, C.size_t(at), C.size_t(del), bytesOf(text), C.size_t(len(text))))
		return done, problem
	})
}

func UpdateTextImpl[R any](failed func(string) func(string) R, done R, text string, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		_, problem := payload(C.am_update_text(handle, bytesOf(text), C.size_t(len(text))))
		return done, problem
	})
}

func CommitImpl[R any](failed func(string) func(string) R, nothing R, committed func(string) R, message string, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		hash, problem := payload(C.am_commit(handle, bytesOf(message), C.size_t(len(message)), C.int64_t(time.Now().UnixMilli())))
		if len(hash) == 0 {
			return nothing, problem
		}
		return committed(hex.EncodeToString(hash)), problem
	})
}

// ChangeTextImpl replaces the text as one change by the actor, all under the document's lock, so
// that writers on other goroutines can't slip in between setting the actor and committing.
func ChangeTextImpl[R any](failed func(string) func(string) R, nothing R, committed func(string) R, actor string, message string, text string, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		if _, problem := payload(C.am_set_actor(handle, bytesOf(actor), C.size_t(len(actor)))); problem != nil {
			return nothing, problem
		}
		if _, problem := payload(C.am_update_text(handle, bytesOf(text), C.size_t(len(text)))); problem != nil {
			return nothing, problem
		}
		hash, problem := payload(C.am_commit(handle, bytesOf(message), C.size_t(len(message)), C.int64_t(time.Now().UnixMilli())))
		if len(hash) == 0 {
			return nothing, problem
		}
		return committed(hex.EncodeToString(hash)), problem
	})
}

func HeadsImpl[R any](failed func(string) func(string) R, found func([]string) R, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		raw, problem := payload(C.am_heads(handle))
		return found(hashesOf(raw)), problem
	})
}

type changeJSON struct {
	Hash    string   `json:"hash"`
	Actor   string   `json:"actor"`
	Seq     float64  `json:"seq"`
	Message *string  `json:"message"`
	Time    float64  `json:"time"`
	Deps    []string `json:"deps"`
}

func ChangesImpl[R any, Ch any, A any](
	failed func(string) func(string) R,
	found func([]Ch) R,
	change func(string) func(A) func(int) func(string) func(float64) func([]string) Ch,
	named func(string) A,
	unnamed func(string) A,
	document Document,
) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		raw, problem := payload(C.am_changes(handle))
		var zero R
		if problem != nil {
			return zero, problem
		}
		var decoded []changeJSON
		if err := json.Unmarshal(raw, &decoded); err != nil {
			return zero, &failure{"other", err.Error()}
		}
		changes := make([]Ch, len(decoded))
		for index, each := range decoded {
			message := ""
			if each.Message != nil {
				message = *each.Message
			}
			deps := each.Deps
			if deps == nil {
				deps = []string{}
			}
			changes[index] = change(each.Hash)(actorOf(named, unnamed, each.Actor))(int(each.Seq))(message)(each.Time)(deps)
		}
		return found(changes), nil
	})
}

func ForkImpl[R any](failed func(string) func(string) R, forked func(Document) R, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		var fork *C.Document
		if _, problem := payload(C.am_fork(handle, nil, 0, false, &fork)); problem != nil {
			var zero R
			return zero, problem
		}
		return forked(adopt(fork)), nil
	})
}

func ForkAtImpl[R any](failed func(string) func(string) R, forked func(Document) R, heads []string, document Document) R {
	return withHeads(failed, document, heads, func(handle *C.Document, raw []byte) (R, *failure) {
		var fork *C.Document
		if _, problem := payload(C.am_fork(handle, bytesOf(raw), C.size_t(len(raw)), true, &fork)); problem != nil {
			var zero R
			return zero, problem
		}
		return forked(adopt(fork)), nil
	})
}

func MergeImpl[R any](failed func(string) func(string) R, done R, other Document, document Document) R {
	if other == document {
		return done
	}
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		other.lock.Lock()
		defer other.lock.Unlock()
		defer runtime.KeepAlive(other)
		_, problem := payload(C.am_merge(handle, other.handle))
		return done, problem
	})
}

func CursorImpl[R any](failed func(string) func(string) R, found func(string) R, at int, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		if at < 0 {
			return found(""), &failure{"range", strconv.Itoa(at)}
		}
		cursor, problem := payload(C.am_cursor(handle, C.size_t(at)))
		return found(string(cursor)), problem
	})
}

func ResolveImpl[R any](failed func(string) func(string) R, found func(int) R, cursor string, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		raw, problem := payload(C.am_resolve(handle, bytesOf(cursor), C.size_t(len(cursor))))
		if problem != nil {
			return found(0), problem
		}
		offset, err := strconv.Atoi(string(raw))
		if err != nil {
			return found(0), &failure{"other", err.Error()}
		}
		return found(offset), nil
	})
}

type editJSON struct {
	Inserted bool     `json:"inserted"`
	At       float64  `json:"at"`
	Text     string   `json:"text"`
	Actors   []string `json:"actors"`
}

func DiffImpl[R any, E any, A any](
	failed func(string) func(string) R,
	found func([]E) R,
	inserted func(int) func(string) func(A) E,
	deleted func(int) func(string) func([]A) E,
	named func(string) A,
	unnamed func(string) A,
	before []string,
	after []string,
	document Document,
) R {
	return withHeads(failed, document, before, func(handle *C.Document, rawBefore []byte) (R, *failure) {
		var zero R
		rawAfter, problem := headsBytes(after)
		if problem != nil {
			return zero, problem
		}
		raw, problem := payload(C.am_diff(handle, bytesOf(rawBefore), C.size_t(len(rawBefore)), bytesOf(rawAfter), C.size_t(len(rawAfter))))
		if problem != nil {
			return zero, problem
		}
		var decoded []editJSON
		if err := json.Unmarshal(raw, &decoded); err != nil {
			return zero, &failure{"other", err.Error()}
		}
		edits := make([]E, len(decoded))
		for index, each := range decoded {
			actors := make([]A, len(each.Actors))
			for position, actor := range each.Actors {
				actors[position] = actorOf(named, unnamed, actor)
			}
			if !each.Inserted {
				edits[index] = deleted(int(each.At))(each.Text)(actors)
				continue
			}
			if len(actors) != 1 {
				return zero, &failure{"other", fmt.Sprintf("inserted text %q has %d actors", each.Text, len(actors))}
			}
			edits[index] = inserted(int(each.At))(each.Text)(actors[0])
		}
		return found(edits), nil
	})
}

// actorOf names an actor whose id is printable UTF-8, as setActor makes them.
func actorOf[A any](named func(string) A, unnamed func(string) A, actorHex string) A {
	raw, err := hex.DecodeString(actorHex)
	if err != nil || len(raw) == 0 || !utf8.Valid(raw) {
		return unnamed(actorHex)
	}
	name := string(raw)
	if strings.IndexFunc(name, func(character rune) bool { return !unicode.IsPrint(character) }) >= 0 {
		return unnamed(actorHex)
	}
	return named(name)
}

// guarded turns a Go panic into a failure, so that no call panics into the caller.
func guarded[R any](failed func(string) func(string) R, body func() R) (result R) {
	defer func() {
		if problem := recover(); problem != nil {
			result = failed("panic")(fmt.Sprint(problem))
		}
	}()
	return body()
}

func withDocument[R any](failed func(string) func(string) R, document Document, body func(*C.Document) (R, *failure)) R {
	return guarded(failed, func() R {
		document.lock.Lock()
		defer document.lock.Unlock()
		defer runtime.KeepAlive(document)
		result, problem := body(document.handle)
		if problem != nil {
			return failed(problem.kind)(problem.message)
		}
		return result
	})
}

func withHeads[R any](failed func(string) func(string) R, document Document, heads []string, body func(*C.Document, []byte) (R, *failure)) R {
	raw, problem := headsBytes(heads)
	if problem != nil {
		return failed(problem.kind)(problem.message)
	}
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		return body(handle, raw)
	})
}

func headsBytes(heads []string) ([]byte, *failure) {
	raw := make([]byte, 0, 32*len(heads))
	for _, hash := range heads {
		decoded, err := hex.DecodeString(hash)
		if err != nil || len(decoded) != 32 {
			return nil, &failure{"heads", hash}
		}
		raw = append(raw, decoded...)
	}
	return raw, nil
}

func hashesOf(raw []byte) []string {
	hashes := make([]string, 0, len(raw)/32)
	for start := 0; start+32 <= len(raw); start += 32 {
		hashes = append(hashes, hex.EncodeToString(raw[start:start+32]))
	}
	return hashes
}

// adopt frees the Rust document once Go no longer reaches it.
func adopt(handle *C.Document) Document {
	document := &lockedDocument{handle: handle}
	runtime.AddCleanup(document, func(handle *C.Document) { C.am_free_doc(handle) }, handle)
	return document
}

// payload copies what Rust handed out into Go memory and frees it.
func payload(out C.AmOut) ([]byte, *failure) {
	data := []byte{}
	if out.ptr != nil {
		data = C.GoBytes(unsafe.Pointer(out.ptr), C.int(out.len))
		C.am_free(out.ptr, out.len)
	}
	if !bool(out.failed) {
		return data, nil
	}
	kind, message, _ := strings.Cut(string(data), "\t")
	return nil, &failure{kind, message}
}

// bytesOf points at the bytes of a string or slice without copying; Rust only reads them during
// the call.
func bytesOf[T ~string | ~[]byte](data T) *C.uchar {
	if len(data) == 0 {
		return nil
	}
	switch value := any(data).(type) {
	case string:
		return (*C.uchar)(unsafe.Pointer(unsafe.StringData(value)))
	case []byte:
		return (*C.uchar)(unsafe.Pointer(&value[0]))
	}
	return nil
}

// Peer is what one side knows of another it syncs a document with. Its calls go through the
// document's lock, so one peer's state is only touched together with its document.
type Peer = *peerState

type peerState struct {
	handle *C.Peer
}

func NewPeerImpl[R any](failed func(string) func(string) R, made func(Peer) R) R {
	return guarded(failed, func() R {
		var handle *C.Peer
		if _, problem := payload(C.am_new_peer(&handle)); problem != nil {
			return failed(problem.kind)(problem.message)
		}
		peer := &peerState{handle: handle}
		runtime.AddCleanup(peer, func(handle *C.Peer) { C.am_free_peer(handle) }, handle)
		return made(peer)
	})
}

func SyncMessageImpl[R any](failed func(string) func(string) R, nothing R, message func([]byte) R, peer Peer, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		defer runtime.KeepAlive(peer)
		data, problem := payload(C.am_sync_message(handle, peer.handle))
		if len(data) == 0 {
			return nothing, problem
		}
		return message(data), problem
	})
}

func ReceiveSyncMessageImpl[R any](failed func(string) func(string) R, done R, peer Peer, data []byte, document Document) R {
	return withDocument(failed, document, func(handle *C.Document) (R, *failure) {
		defer runtime.KeepAlive(peer)
		_, problem := payload(C.am_receive_sync_message(handle, peer.handle, bytesOf(data), C.size_t(len(data))))
		return done, problem
	})
}

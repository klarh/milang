// milang (--target web): the world's parts that are JavaScript's, linked in
// with --js-library. Each runs on the thread that has the page and fetch
// (__proxy: 'sync': with --threads workers, the program's own thread waits
// for the call there).

addToLibrary({
  // fetches under way, by number: (done; status; headers; body; err), the
  // parts as bytes
  $miFetches: { next: 0, map: {} },

  $miBytes: (ptr, len) => HEAPU8.slice(ptr, ptr + len),
  $miText__deps: ['$miBytes'],
  $miText: (ptr, len) => new TextDecoder().decode(miBytes(ptr, len)),

  // start a fetch: its number. headers: "name\nvalue\n" for each
  mi_web_fetch_start__deps: ['$miFetches', '$miText', '$miBytes'],
  mi_web_fetch_start__proxy: 'sync',
  mi_web_fetch_start: (url, ulen, method, mlen, hdrs, hlen, body, blen) => {
    const id = ++miFetches.next;
    const f = { done: 0 };
    miFetches.map[id] = f;
    const enc = new TextEncoder();
    try {
      const headers = new Headers();
      const h = miText(hdrs, hlen).split("\n");
      for (let i = 0; i + 1 < h.length; i += 2) headers.append(h[i], h[i + 1]);
      const m = miText(method, mlen);
      const init = { method: m, headers };
      if (blen > 0 || (m !== "GET" && m !== "HEAD")) init.body = miBytes(body, blen);
      fetch(miText(url, ulen), init).then(async (r) => {
        let hs = "";
        r.headers.forEach((v, k) => { hs += k + "\n" + v + "\n"; });
        f.status = r.status;
        f.headers = enc.encode(hs);
        f.body = new Uint8Array(await r.arrayBuffer());
        f.done = 1;
      }).catch((e) => {
        f.err = enc.encode(String((e && e.message) || e) + ((e && e.cause && e.cause.message) ? " (" + e.cause.message + ")" : ""));
        f.done = 1;
      });
    } catch (e) {
      f.err = enc.encode(String((e && e.message) || e));
      f.done = 1;
    }
    return id;
  },

  // whether it is done: 0 or 1
  mi_web_fetch_done__deps: ['$miFetches'],
  mi_web_fetch_done__proxy: 'sync',
  mi_web_fetch_done: (id) => miFetches.map[id].done,

  // its status (an HTTP status; -1: it failed, err says why)
  mi_web_fetch_status__deps: ['$miFetches'],
  mi_web_fetch_status__proxy: 'sync',
  mi_web_fetch_status: (id) => (miFetches.map[id].err ? -1 : miFetches.map[id].status),

  // a part's length in bytes (0: err, 1: headers, 2: body)
  mi_web_fetch_size__deps: ['$miFetches'],
  mi_web_fetch_size__proxy: 'sync',
  mi_web_fetch_size: (id, part) => {
    const f = miFetches.map[id];
    const a = [f.err, f.headers, f.body][part];
    return a ? a.length : 0;
  },

  // copy a part to ptr; and forget the fetch, once its body is copied
  mi_web_fetch_copy__deps: ['$miFetches'],
  mi_web_fetch_copy__proxy: 'sync',
  mi_web_fetch_copy: (id, part, ptr) => {
    const f = miFetches.map[id];
    const a = [f.err, f.headers, f.body][part];
    if (a) HEAPU8.set(a, ptr);
  },
  mi_web_fetch_forget__deps: ['$miFetches'],
  mi_web_fetch_forget__proxy: 'sync',
  mi_web_fetch_forget: (id) => { delete miFetches.map[id]; },

  // values to and from milang: JSON, with {"$int": "..."} for a BigInt
  // (see mi_json_out in the runtime)
  $miFromJson: (text) => JSON.parse(text, (k, v) =>
    (v && typeof v === "object" && !Array.isArray(v) && typeof v.$int === "string" && Object.keys(v).length === 1) ? BigInt(v.$int) : v),
  $miToJson: (v) => JSON.stringify(v, (k, x) =>
    typeof x === "bigint" ? (x >= -9007199254740991n && x <= 9007199254740991n ? Number(x) : { $int: String(x) })
    : x === undefined ? null : x),

  // a message to the page's handler for kind: 0, or -1 with none
  mi_web_send__deps: ['$miText', '$miFromJson'],
  mi_web_send__proxy: 'sync',
  mi_web_send: (kind, klen, json, jlen) => {
    const f = Module["miSend"];
    if (typeof f !== "function") return -1;
    return f(miText(kind, klen), miFromJson(miText(json, jlen))) ? 0 : -1;
  },

  // the messages from the page (Module.miInbox, [kind, data] each): the
  // next one's length, as JSON (-1: none), then the copy that takes it
  $miNext: { json: null },
  mi_web_inbox_size__deps: ['$miNext', '$miToJson'],
  mi_web_inbox_size__proxy: 'sync',
  mi_web_inbox_size: () => {
    if (miNext.json === null) {
      const box = Module["miInbox"];
      if (!box || box.length === 0) return -1;
      const [kind, data] = box.shift();
      miNext.json = new TextEncoder().encode(miToJson({ kind: String(kind), data }));
    }
    return miNext.json.length;
  },
  mi_web_inbox_copy__deps: ['$miNext'],
  mi_web_inbox_copy__proxy: 'sync',
  mi_web_inbox_copy: (ptr) => {
    HEAPU8.set(miNext.json, ptr);
    miNext.json = null;
  },

  // (without threads: page.serve's program waits for no one; each message
  // calls in, mi_web_serve_wake)
  mi_web_serve_start: () => { Module["miServing"] = true; },
});

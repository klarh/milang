// The WASI functions the milang compiler, built for WebAssembly, imports:
// enough for a page. There are no arguments, no environment and no files
// (an import of a file fails as a missing file does); standard output and
// error go to the functions given, standard input is empty, and the clock
// and randomness are the browser's.

const ESUCCESS = 0, EBADF = 8, EINVAL = 28, ENOENT = 44, ESPIPE = 70;

export class ProcExit extends Error {
  constructor(code) { super(`exit ${code}`); this.code = code; }
}

export function wasiImports({ stdout, stderr }) {
  let memory = null;
  const view = () => new DataView(memory.buffer);
  const bytes = () => new Uint8Array(memory.buffer);
  // (text a write ends in the middle of a character finishes on the next)
  const decoders = { 1: new TextDecoder(), 2: new TextDecoder() };
  const sinks = { 1: stdout, 2: stderr };
  const isStd = (fd) => fd >= 0 && fd <= 2;

  const imports = {
    args_sizes_get(argc, size) { view().setUint32(argc, 0, true); view().setUint32(size, 0, true); return ESUCCESS; },
    args_get() { return ESUCCESS; },
    environ_sizes_get(count, size) { view().setUint32(count, 0, true); view().setUint32(size, 0, true); return ESUCCESS; },
    environ_get() { return ESUCCESS; },
    clock_time_get(id, _precision, out) {
      const ns = id === 0 ? BigInt(Date.now()) * 1000000n : BigInt(Math.round(performance.now() * 1e6));
      view().setBigUint64(out, ns, true);
      return ESUCCESS;
    },
    fd_write(fd, iovs, n, written) {
      if (!sinks[fd]) return EBADF;
      const v = view(); let total = 0; const parts = [];
      for (let i = 0; i < n; i++) {
        const ptr = v.getUint32(iovs + i * 8, true), len = v.getUint32(iovs + i * 8 + 4, true);
        parts.push(bytes().slice(ptr, ptr + len)); total += len;
      }
      let text = '';
      for (const p of parts) text += decoders[fd].decode(p, { stream: true });
      if (text) sinks[fd](text);
      v.setUint32(written, total, true);
      return ESUCCESS;
    },
    fd_read(fd, _iovs, _n, nread) {
      if (fd !== 0) return EBADF;
      view().setUint32(nread, 0, true);   // (end of input)
      return ESUCCESS;
    },
    fd_fdstat_get(fd, out) {
      if (!isStd(fd)) return EBADF;
      const v = view();
      v.setUint8(out, 2);                   // a character device
      v.setUint16(out + 2, 0, true);
      v.setBigUint64(out + 8, 0xffffffffffffffffn, true);
      v.setBigUint64(out + 16, 0xffffffffffffffffn, true);
      return ESUCCESS;
    },
    fd_fdstat_set_flags(fd) { return isStd(fd) ? ESUCCESS : EBADF; },
    fd_filestat_get(fd, out) {
      if (!isStd(fd)) return EBADF;
      const b = bytes(); b.fill(0, out, out + 64); b[out + 16] = 2;
      return ESUCCESS;
    },
    fd_filestat_set_size() { return EBADF; },
    fd_prestat_get() { return EBADF; },          // (no directories)
    fd_prestat_dir_name() { return EBADF; },
    fd_close(fd) { return isStd(fd) ? ESUCCESS : EBADF; },
    fd_seek(fd) { return isStd(fd) ? ESPIPE : EBADF; },
    fd_readdir() { return EBADF; },
    path_create_directory() { return ENOENT; },
    path_filestat_get() { return ENOENT; },
    path_filestat_set_times() { return ENOENT; },
    path_open() { return ENOENT; },
    path_readlink() { return ENOENT; },
    path_remove_directory() { return ENOENT; },
    path_rename() { return ENOENT; },
    path_unlink_file() { return ENOENT; },
    // Waiting: on the clock (the earliest of them, waited out: a page has
    // no way to block, so a sleep spins), and on the standard files, which
    // are always ready
    poll_oneoff(subs, events, n, nevents) {
      const v = view(); let wait = null;
      for (let i = 0; i < n; i++) {
        const s = subs + i * 48;
        if (v.getUint8(s + 8) === 0) {
          const t = Number(v.getBigUint64(s + 24, true)) / 1e6;
          const abs = v.getUint16(s + 40, true) & 1;
          const ms = abs ? t - performance.now() : t;
          wait = wait === null ? ms : Math.min(wait, ms);
        }
      }
      if (wait !== null) { const end = performance.now() + wait; while (performance.now() < end) {} }
      for (let i = 0; i < n; i++) {
        const s = subs + i * 48, e = events + i * 32;
        bytes().fill(0, e, e + 32);
        v.setBigUint64(e, v.getBigUint64(s, true), true);
        v.setUint8(e + 10, v.getUint8(s + 8));
      }
      v.setUint32(nevents, n, true);
      return ESUCCESS;
    },
    proc_exit(code) { throw new ProcExit(code); },
    random_get(buf, len) {
      for (let off = 0; off < len; off += 65536) {
        crypto.getRandomValues(new Uint8Array(memory.buffer, buf + off, Math.min(65536, len - off)));
      }
      return ESUCCESS;
    },
  };
  return { imports, setMemory(m) { memory = m; } };
}

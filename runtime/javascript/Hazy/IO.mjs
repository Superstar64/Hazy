import fs from "node:fs";

import { force } from "../Hazy.mjs";

class Handle {
  constructor(fd, hint) {
    this.fd = fd;
    this.hint = hint;
    this.buffer = new Uint8Array(0);
  }
}

class EOFError extends Error {
  constructor() {
    super("EOFError");
  }
}

export const hint = (handle0) => {
  const handle = force(handle0);
  return '"' + handle.fd + "<" + handle.hint + '>"';
};

export const stdin = new Handle(0, "stdin");
export const stdout = new Handle(1, "stdout");
export const stderr = new Handle(2, "stderr");

export const openFile = (path0) => (mode0) => () => {
  const path = force(path0);
  const mode = force(mode0);
  const flags = ["r", "w", "a", "r+"][mode];
  const fd = fs.openSync(path, flags);
  return { a: 0, b: new Handle(fd, path) };
};

export const hClose = (handle0) => () => {
  const handle = force(handle0);
  fs.closeSync(handle.fd);
  return { a: 0, b: { a: 0 } };
};

export const hGetLineUTF8 = (handle0) => () => {
  const handle = force(handle0);
  const buffers = [];
  while (true) {
    for (let i = 0; i < handle.buffer.length; i++) {
      if (handle.buffer[i] === 10) {
        buffers.push(handle.buffer.slice(0, i));
        handle.buffer = handle.buffer.slice(i + 1);
        const text = Buffer.concat(buffers).toString();
        return { a: 0, b: text };
      }
    }
    buffers.push(handle.buffer);
    handle.buffer = new Uint8Array(4096);
    const read = fs.readSync(handle.fd, handle.buffer);
    if (read === 0) {
      throw new EOFError();
    }
    handle.buffer = handle.buffer.slice(0, read);
  }
};

export const hPutStrUTF8 = (handle0) => (text0) => () => {
  const handle = force(handle0);
  let text = Buffer.from(force(text0));
  while (text.length > 0) {
    const written = fs.writeSync(handle.fd, text);
    text = text.subarray(written);
  }
  return { a: 0, b: { a: 0 } };
};

/* Deterministic sampling and an uncompressed ZIP container for the PNG frames. */
(function (root) {
  'use strict';

  const archiveLimit = 80 * 1024 * 1024;
  const encoder = new TextEncoder();
  const crcTable = Uint32Array.from({ length: 256 }, (_, index) => {
    let crc = index;
    for (let bit = 0; bit < 8; bit += 1) crc = crc & 1 ? 0xedb88320 ^ (crc >>> 1) : crc >>> 1;
    return crc >>> 0;
  });

  function crc32(bytes) {
    let crc = 0xffffffff;
    for (const byte of bytes) crc = (crc >>> 8) ^ crcTable[(crc ^ byte) & 255];
    return (crc ^ 0xffffffff) >>> 0;
  }

  function settings(input) {
    const { start, end, width, height, frames } = input;
    if (![start, end].every((beat) => Number.isFinite(beat) && Math.abs(beat) <= 1000000) || end <= start) {
      throw new Error('filmBeatRange');
    }
    if (![width, height].every((size) => Number.isInteger(size) && size >= 64 && size <= 3840) || width * height > 8294400) {
      throw new Error('filmResolutionLimit');
    }
    if (!Number.isInteger(frames) || frames < 1 || frames > 240) throw new Error('filmFrameLimit');
    if (width * height * frames > 600000000) throw new Error('filmWorkLimit');
    return { ...input, start, end, width, height, frames };
  }

  function beatAt({ start, end, frames }, index) {
    return start + (end - start) * (index / frames);
  }

  function header(size, signature) {
    const binary = new Uint8Array(size);
    const view = new DataView(binary.buffer);
    view.setUint32(0, signature, true);
    return { binary, u16: (offset, value) => view.setUint16(offset, value, true), u32: (offset, value) => view.setUint32(offset, value, true) };
  }

  class Archive {
    #local = [];
    #central = [];
    #offset = 0;
    #directorySize = 0;
    #limit;

    constructor(limit = archiveLimit) { this.#limit = limit; }

    async add(name, blob) {
      const filename = encoder.encode(name);
      const size = blob.size;
      if (this.#offset + this.#directorySize + 98 + filename.length * 2 + size > this.#limit) {
        throw new Error('filmArchiveLimit');
      }
      const crc = crc32(new Uint8Array(await blob.arrayBuffer()));
      const local = header(30, 0x04034b50);
      local.u16(4, 20);
      local.u16(6, 0x800);
      local.u16(12, 33); // 1980-01-01 in the DOS date field.
      local.u32(14, crc);
      local.u32(18, size);
      local.u32(22, size);
      local.u16(26, filename.length);
      const central = header(46, 0x02014b50);
      central.u16(4, 20);
      central.u16(6, 20);
      central.u16(8, 0x800);
      central.u16(14, 33);
      central.u32(16, crc);
      central.u32(20, size);
      central.u32(24, size);
      central.u16(28, filename.length);
      central.u32(42, this.#offset);
      this.#local.push(local.binary, filename, blob);
      this.#central.push(central.binary, filename);
      this.#offset += 30 + filename.length + size;
      this.#directorySize += 46 + filename.length;
    }

    finish() {
      const end = header(22, 0x06054b50);
      const files = this.#central.length / 2;
      end.u16(8, files);
      end.u16(10, files);
      end.u32(12, this.#directorySize);
      end.u32(16, this.#offset);
      return new Blob([...this.#local, ...this.#central, end.binary], { type: 'application/zip' });
    }
  }

  root.UtsuroiSequence = Object.freeze({ settings, beatAt, crc32, Archive });
  if (typeof module !== 'undefined') module.exports = root.UtsuroiSequence;
})(globalThis);

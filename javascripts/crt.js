  // global wasm constants
  const PAGE_SIZE = 65536;
  const decoder = new TextDecoder("utf-8");
  const encoder = new TextEncoder();

  window.scriptArgsMap = new Map();
  let nextScriptId = 1;
  // dynamic library registrar
  Object.defineProperty(window, 'registerDynamicLibrary', {
    get() {
      const sid = document.currentScript?.dataset.sid;
      if (!sid) return undefined;
      const args = window.scriptArgsMap.get(sid);
      return args.registerDynamicLibrary;
    },
    configurable: true
  });
  Object.defineProperty(window, 'wasm', {
    get() {
      const sid = document.currentScript?.dataset.sid;
      if (!sid) return undefined;
      return window.scriptArgsMap.get(sid);
    },
    configurable: true
  });

  // # environment tests
  // ## JSPI
  // <!-- jspi.js -->


  // .. and functions

  // let timerId = null;
  // function armTimer() {
  //   if (timerId !== null) {
  //     clearTimeout(timerId);
  //   }
  //   timerId = setTimeout(flush, 1000);
  // }

  // function flush() {
  //   console.log("flush")
  //   if (timerId !== null) {
  //     clearTimeout(timerId);
  //     timerId = null;
  //   }
  //   if (stderr.length > 0) {
  //     const out = stderr;
  //     stderr = "";
  //     console.error(out);
  //   }
  // }

  async function preloadFile(name, url = name) {
    const res = await fetch(url, { cache: 'reload' });
    if (!res.ok) {
      throw new Error(`Failed to load ${url}: ${res.status}`);
    }
    const buf = await res.arrayBuffer();
    return { name: name, data: new Uint8Array(buf) };
  }

  function Cruntime()
  {
    let exports = null;

    let memory = null;
    let malloc = null;

    function setInt(i32, value) {
      const mem = new Int32Array(memory.buffer);
      mem[i32 >> 2] = value;
    };
    let setLong = setInt;

    function setUInt(u32, value) {
      const mem = new Uint32Array(memory.buffer);
      mem[u32 >>> 2] = value;
    };
    let setULong = setUInt;

    function readCString(ptr) {
      const bytes = new Uint8Array(memory.buffer);
      let end = ptr;
      while (bytes[end] !== 0) end++;
      return decoder.decode(bytes.subarray(ptr, end));
    }

    function setCString(ptr, value, maxLen) {
      const bytes = new Uint8Array(memory.buffer);
      const encoded = encoder.encode(String(value));
      let out = encoded;

      if (maxLen !== undefined) {
        if (maxLen <= 0) return;
        if (encoded.length >= maxLen) {
          out = encoded.subarray(0, maxLen - 1);
        }
      }

      bytes.set(out, ptr);
      bytes[ptr + out.length] = 0;
      return ptr;
    }

    // stdio
    let stdout = "";
    let stderr = "";

    // files
    const files = new Map(); // имя файла -> Uint8Array

    function __mmap(name, data) {
      if (!data)
        throw new Error(`File not preloaded: ${name}`);

      // window.wasmPrint(`crt: __mmap ${name} (${data.length})\n`)
      const ptr = data.length > 0 ? malloc(data.length) : 0;
      if (data.length > 0 && !ptr)
        throw new Error(`malloc failed for ${name} (${data.length} bytes)`);

      // console.log(`  data.length = ${data.length}`)
      if (data.length > 0) {
        new Uint8Array(exports.memory.buffer, ptr, data.length).set(data);
      }

      let file = { ptr, data, len: data.length };
      files.set(name, file);
      return file;
    }

    function __memcpy(dst, src, n) {
      console.log("***  memcpy");
      dst = dst >>> 0;
      src = src >>> 0;

      const heap = new Uint8Array(memory.buffer);
      heap.copyWithin(dst, src, src + n);
      return dst;
    }

    let nextFd = 3;
    const fds = new Map();   // fd -> { data: Uint8Array, ptr: number, end: number, cursor: number }
    function __open(file, flags, mode) {
      let fd = nextFd++;
      fds.set(fd, {
        ptr: file.ptr,
        end: file.len,
        cursor: 0,
        data: file.data
      });
      return fd;
    }

    // -- math fallback functions -----------------------
    // these math functions are fallback functions that usually should not be called
    const mathFallbacks =
      ["sqrt", "sin", "asin", "cos", "acos", "tan", "atan", "log", "exp", "pow", "floor", "atan2"]
        .reduce((acc, name) => {
          acc[name] = (...args) => {
              console.error(` Math fallback ${name}(${args.join(", ")})`);
              return Math[name](...args);
          };
          acc[name+"f"] = (...args) => {
              console.error(` Math fallback ${name}f(${args.join(", ")})`);
              return Math.fround(Math[name](...args));
          };
          return acc;
        }, {});

    // -- dynamic libraries -----------------------
    const dynamicLibraries = new Set();
    // let nextDLibraryId = 1;

    const dls = {};   // dl -> { }
    let nextDl = 1;
    function __dlopen(path) {
      let library = dynamicLibraries[path];
      if (library) {
        let dl = nextDl++;
        dls[dl] = library;
        console.log("__dlopen: ", dls[1]);
        return dl;
      }
      return 0;
    }



    // these math functions are fallback functions that usually should not be called
    function findTableIndex(table, fn) {
      for (let i = 0; i < table.length; i++) {
        // console.log(`i = ${i}, -> ${table.get(i)}`)
        if (table.get(i) === fn) {
          return i;
        }
      }
      return 0;
    }
    function registerFunction(table, fn) {
      // если функции нет, можем использовать ее:
      // for (let i = 0; i < table.length; i++) {
      //   if (table.get(i) === null) {
      //     table.set(i, wasmFn);
      //     return i;
      //   }
      // }
      const index = table.length;
      table.grow(1, fn); // или fnTable.grow(1); fnTable.set(index, fn);
      return index;
    }

    // ??????????????????????????????????
// Кодирует массив байт в LEB128 (нужен для длин секций/строк)
function encodeULEB128(value) {
  const out = [];
  do {
    let byte = value & 0x7f;
    value >>>= 7;
    if (value !== 0) byte |= 0x80;
    out.push(byte);
  } while (value !== 0);
  return out;
}

function encodeString(str) {
  const bytes = new TextEncoder().encode(str);
  return [...encodeULEB128(bytes.length), ...bytes];
}

function section(id, content) {
  return [id, ...encodeULEB128(content.length), ...content];
}

// paramTypes и resultTypes — массивы Wasm-кодов типов, например [0x7f, 0x7f] и [0x7f]
// TODO: reuse for same arguments, по ключу paramTypes.join(',') + ':' + resultTypes.join(',')
function makeTrampolineWasm(paramTypes, resultTypes) {
  const header = [0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00];

  // Type section (id = 1): 1 тип функции
  const funcType = [
    0x60,
    ...encodeULEB128(paramTypes.length), ...paramTypes,
    ...encodeULEB128(resultTypes.length), ...resultTypes,
  ];
  const typeSec = section(1, [0x01, ...funcType]);

  // Import section (id = 2): импортируем "env"."fn" как func с типом 0
  const importSec = section(2, [
    0x01,
    ...encodeString("env"),
    ...encodeString("fn"),
    0x00, // kind = func
    0x00, // typeidx = 0
  ]);

  // Export section (id = 7): экспортируем func 0 как "fn"
  const exportSec = section(7, [
    0x01,
    ...encodeString("fn"),
    0x00, // kind = func
    0x00, // funcidx = 0
  ]);

  // Code section (id = 10): 0 тел функций (функция импортирована, не определена в модуле)
  const codeSec = section(10, [0x00]);

  return new Uint8Array([
    ...header,
    ...typeSec,
    ...importSec,
    ...exportSec,
    ...codeSec,
  ]);
}

const I32 = 0x7f; // int, unsigned int, ...
const VPTR = 0x7f; // same as I32, void*, char*, etc.
const I64 = 0x7e; // long long, (u)int64_t. для i64 JS должен вернуть BigInt, а не обычный Number
const FLOAT = 0x7d;
const DOUBLE = 0x7c;
// externref = 0x6f, funcref = 0x70

function jsToWasmFunc(jsFn, paramTypes, resultTypes) {
  const bytes = makeTrampolineWasm(paramTypes, resultTypes);
  const mod = new WebAssembly.Module(bytes);
  const inst = new WebAssembly.Instance(mod, { env: { fn: jsFn } });
  return inst.exports.fn;
}

// const wrapped = jsToWasmFunc((a, b) => a + b, [I32, I32], [I32]);
// const ptr = putInTable(fnTable, wrapped);
// return ptr;

    function registerDynamicLibrary(name, functions) {
      console.log(`registerDynamicLibrary(${name}, ${functions})`)

      dynamicLibraries[name] = functions;
    }

// ?????????????????????????

    // --------------------------------------------------
    // yield'ing
    function yield() {
      return new Promise(resolve => {
        setTimeout(resolve, 1);
        // another yield, faster:
        // const ch = new MessageChannel();
        // ch.port1.onmessage = () => resolve();
        // ch.port2.postMessage(null);
      });
    }

    // --- stdin -----
    const stdin = [];

    // --------------------------------------------------
    // ok
    return {
      bind(instance) {
        exports = instance.exports;
        memory = instance.exports.memory; // todo: remove
        malloc = instance.exports.malloc; // todo: remove

        return instance.exports;
      },
      mmap: __mmap,
      main(...args) {
        // collect arguments into wasm memory
        const { memory, malloc, free, __main_argc_argv } = exports;
        const enc = new TextEncoder();

        const argc = args.length;

        const encoded = args.map((s) => enc.encode(s));
        const argvBytes = (argc + 1) * 4;
        let stringsBytes = 0;
        for (const b of encoded) {
          stringsBytes += b.length + 1;
        }

        const totalBytes = argvBytes + stringsBytes;
        const argv = malloc(totalBytes);

        let strings = argv + argvBytes;

        const mem8 = new Uint8Array(memory.buffer);
        const mem32 = new Uint32Array(memory.buffer);
        const argvIdxBase = argv >>> 2;

        for (let i = 0; i < encoded.length; i++) {
          const b = encoded[i];
          mem8.set(b, strings);
          mem8[strings + b.length] = 0;
          mem32[argvIdxBase + i] = strings;
          strings += b.length + 1;
        }
        mem32[argvIdxBase + encoded.length] = 0;

        return WebAssembly.promising(__main_argc_argv)(argc, argv);
      },

      pushStdin: (data) => {
        stdin.push(...data);
      },

      env: {
        __wasm_grow: (pages) => {
          const prev = memory.grow(pages);
          // console.info(`__wasm_grow(${pages}) -> ${prev}`);
          if (prev === -1) return 0;
          return (prev + pages) * PAGE_SIZE;
        },

        // stdio.h
        open: new WebAssembly.Suspending((pathPtr, flags, mode) => {
          const path = readCString(pathPtr).replace(/^(?:\.\/)+/, "");
          console.log("path: ", path);

          let file = files.get(path);
          if (file)
            return __open(file, flags, mode);

          return (async () => {
            try {
              const res = await preloadFile(path);
              console.log(`loaded ${path}, ${res.data.length} bytes length`);

              const file = __mmap(path, res.data);
              console.log(`${path} mapped`)
              return __open(file, flags, mode);

            } catch (error) {
              // console.error("[open] async error:", error);
              setInt(exports.errno.value, 2); // ENOENT
              return -1;
            }
          })();
        }),
        close: (fd) => {
          console.info("close", fd);

          let file = fds.get(fd);
          if (!file) {
            setInt(exports.errno.value, 2); // ENOENT
            return -1;
          }
          fds.delete(fd);
          return 0;
        },

        read: new WebAssembly.Suspending(async (fd, dstPtr, count) => {
          switch (fd) {
            case 0: {
              let data = stdin.splice(0, count);
              if (data.length == 0) {
                await yield();
                setInt(exports.errno.value, 11); // EAGAIN
                return -1;
              }
              let mem = new Uint8Array(memory.buffer);
              mem.set(new Uint8Array(data), dstPtr);

              setInt(exports.errno.value, 0); // OK
              return data.length;
            }
            default: {
              let file = fds.get(fd);
              if (!file) {
                  setInt(exports.errno.value, 2); // ENOENT
                  return -1;
              }

              let len = Math.min(file.end - file.cursor, count);

              let begin = file.ptr + file.cursor;
              let end = begin + len;

              let mem = new Uint8Array(memory.buffer);
              mem.set(mem.subarray(begin, end), dstPtr);

              file.cursor += len;
              return len;
            }
          };

        }),
        write: new WebAssembly.Suspending(async(fd, bufPtr, len) => {
          if (!memory || len <= 0) {
              return 0;
          }
          const bytes = new Uint8Array(memory.buffer, bufPtr, len);

          switch (fd) {
            case 1: { // write asynchronously to avoid blocking the browser on long writes
                const text = new TextDecoder("utf-8").decode(bytes);
                return new Promise(resolve => {
                  setTimeout(() => {
                    wasmWrite(text);
                    resolve(len);
                  }, 0);
                });
            }
            case 2: { // write immediately
                const text = new TextDecoder("utf-8").decode(bytes);
                wasmWrite(text);
                console.error(text);
                break;
            }
            default: {
                // todo: write to file
                const text = new TextDecoder("utf-8").decode(bytes);
                console.log(text);
                setInt(exports.errno.value, 1); // EPERM
                return -1;
            }
          }
          return len;
        }),

        fstat: (fd, stat) => {
          let file = fds.get(fd);
          if (!file) {
            setInt(exports.errno.value, 2); // ENOENT
            return -1;
          }

          setULong(stat +  0, 0); // st_dev   /* Device.  */
          setULong(stat +  4, 0); // st_ino   /* File serial number.  */
          setInt  (stat +  8, 0); // st_mode; /* File mode.  */
          setInt  (stat + 12, 0); // st_nlink;/* Link count.  */
          setInt  (stat + 16, 0); // st_uid;  /* User ID of the file's owner.  */
          setInt  (stat + 20, 0); // st_gid;  /* Group ID of the file's group. */
          setLong (stat + 24, 0); // st_rdev; /* Device number, if device.  */
          setLong (stat + 28, 0); // __pad1;
          setLong (stat + 32, file.end); // st_size; /* Size of file, in bytes.  */

          return 0;
        },

        fcntl: (fd, cmd, args) => {
          // console.error(` *** fcntl ${fd}, ${cmd}, ${args}`);

          switch (cmd) {
            default:
              return -1;
          }
        },

        // flush: () => {
        //   errno.value = 0;
        // },

        // not implemented yet
        assert: (assertion) => {
          if (!assertion)
            console.error("assert!");
        },
        // _UTSNAME_LENGTH = 65
        uname: (structPtr) => {
          setCString(structPtr + 65*0, "Wasm", 65); // sysname
          setCString(structPtr + 65*1, location.hostname, 65); // nodename
          setCString(structPtr + 65*2, "", 65); // release
          setCString(structPtr + 65*3, navigator.appVersion, 65); // version
          setCString(structPtr + 65*4, "wasm32", 65); // machine
          return 0;
        },

        memcpy: __memcpy,


        mkstemp: (x) => { console.error(" *** mkstemp"); return 0; },
        unlink: (x) => { console.error(" *** unlink"); return 0; },
        send: (x) => { console.error(" *** send"); return 0; },

        stat: (x) => { console.error(" *** stat"); return 0; },

        abort: () => {
          WebAssembly.RuntimeError("abort()")
        },
        exit: (code) => {
          console.error(`*** exit(${code})`);
          throw { exitCode: code | 0 };
        },

        sched_yield: new WebAssembly.Suspending(yield),

        signal: (x) => { return 0; },
        modf: (x) => { console.error(" *** modf"); return 0; },
        longjmp: (x) => { console.error(" *** longjmp"); return 0; },
        gettimeofday: (x) => { console.error(" *** gettimeofday"); return 0; },
        lseek: (x) => { console.error(" *** lseek"); return 0; },
        lstat: (x) => { console.error(" *** lstat"); return 0; },
        fsync: (x) => { console.error(" *** fsync"); return 0; },
        pipe: (x) => { console.error(" *** pipe"); return 0; },
        dup: (x) => { console.error(" *** dup"); return 0; },
        dup2: (x) => { console.error(" *** dup2"); return 0; },
        tcgetattr: (x) => { console.error(" *** tcgetattr"); return 0; },
        nanosleep: new WebAssembly.Suspending(async (x) => {
          yield();
          return 0;
        }),
        dlclose: (x) => { console.error(" *** dlclose"); return 0; },
        dlerror: (x) => { console.error(" *** dlerror"); return 0; },
        time: (x) => { console.error(" *** time"); return 0; },
        localtime: (x) => { console.error(" *** localtime"); return 0; },
        strftime: (x) => { console.error(" *** strftime"); return 0; },
        getrlimit: (x) => { console.error(" *** getrlimit"); return 0; },
        getrusage: (x) => { console.error(" *** getrusage"); return 0; },
        sysinfo: (x) => { console.error(" *** sysinfo"); return 0; },
        unsetenv: (x) => { console.error(" *** unsetenv"); return 0; },
        setenv: (x) => { console.error(" *** setenv"); return 0; },
        getenv: (x) => { console.error(" *** getenv"); return 0; },
        strchr: (x) => { console.error(" *** strchr"); return 0; },
        system: (x) => { console.error(" *** system"); return 0; },

        ...mathFallbacks,

        setjmp: (x) => { console.error(" *** setjmp"); return 0; },

        console_log: (x) => {
          console.log(readCString(x));
        },

        // ----------------------------
        dlopen: new WebAssembly.Suspending((path, flags) => {
          console.info(` *** dlopen(${path}${path ? ': "' + readCString(path) + '"' : ''}, ${flags})`);
          if (path == 0)
            return -1; // "-1" means "main module"

          path = readCString(path)
          if (path == "test.so")
            return 1;
          return (async () => {
            // our dynamic module is a "<name>.js"
            const id = String(nextScriptId++);
            scriptArgsMap.set(id, {
              malloc, setCString, readCString,
              registerDynamicLibrary
            });
            try {
              // preload js to reset the browser's cache
              const res = await fetch("extensions/wasm/" + path,
                  { cache: 'no-store' }); // или 'reload'

              const s = document.createElement('script');
              s.src = "extensions/wasm/" + path;
              s.dataset.sid = id;
              s.async = false;
              await new Promise((resolve, reject) => {
                s.onload = () => resolve(s);
                s.onerror = () => reject(new Error('Failed to load ' + path));
                document.head.appendChild(s);
              });

              return __dlopen(path);

            } catch (error) {
              console.error("[dlopen] async error:", error);
              return 0;
            } finally {
              scriptArgsMap.delete(id);
            }
          })();

        }),
        dlsym: (handle, symbol) => {
          // console.info(` *** dlsym(${handle}, ${readCString(symbol)}`);
          symbol = readCString(symbol);

          if (handle == -1) { // self
            let fn = exports[symbol];
            if (typeof fn === "function") {
              const idx = findTableIndex(exports.__indirect_function_table, fn);
              if (idx !== 0)
                return idx;

              return registerFunction(exports.__indirect_function_table, fn);
            }
            return 0; // not found
          }

          // external module
          const library = dls[handle]; if (!library) return (console.error(`no library ${handle} is loaded`), 0);
          const fsig = library[symbol];   if (!fsig) return (console.error(`no function name ${symbol} found`), 0);

          const T = { v: VPTR, s: VPTR, i: I32, l: I64, f: FLOAT, d: DOUBLE, '?': I32 };
          const [sig, fn] = fsig;
          const [p, r] = sig.split("->").map(s => [...s].map(c => T[c]));

          const wrapped = jsToWasmFunc(fn, p, r);
          const ptr = registerFunction(exports.__indirect_function_table, wrapped);
          return ptr;
        }
      }
    }
  };

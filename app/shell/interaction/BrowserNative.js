const nativeBridge = () => window.webkit?.messageHandlers?.browser || window.chrome?.webview;

export const environment = () => ({
  origin: location.origin,
  href: location.href,
  path: location.pathname,
  hash: location.hash,
  search: location.search,
  contentType: document.contentType,
  body: {...document.body?.dataset},
  userAgent: navigator.userAgent,
  platform: navigator.platform,
  touchPoints: navigator.maxTouchPoints,
  installed: navigator.standalone === true || matchMedia('(display-mode: standalone)').matches,
  dark: matchMedia('(prefers-color-scheme: dark)').matches,
  touch: matchMedia('(pointer: coarse)').matches,
  width: innerWidth,
  height: innerHeight,
  orientation: screen.orientation?.type || '',
  viewportHeight: visualViewport?.height || innerHeight,
  viewportScale: visualViewport?.scale || 1,
  hidden: document.hidden,
  secure: isSecureContext,
  native: !!nativeBridge(),
  online: navigator.onLine
});
export const now = () => Date.now();
export const uuid = () => crypto.randomUUID();
export const requestImpl = url => options => async () => {
  const r = await fetch(url, {...options, signal: AbortSignal.timeout(options.timeout)});
  return {status: r.status, mime: r.headers.get('Content-Type') || '', text: await r.text()};
};
export const storageRead = key => () => {
  try {
    return localStorage.getItem(key) || '';
  } catch (error) {
    if (error instanceof DOMException) return '';
    throw error;
  }
};
export const storageWrite = key => value => () => {
  try {
    localStorage.setItem(key, value);
    return true;
  } catch (error) {
    if (error instanceof DOMException) return false;
    throw error;
  }
};
export const storageRemove = key => () => localStorage.removeItem(key);
export const storageKeys = () => Object.keys(localStorage);
export const openSocket = url => opened => message => closed => () => {
  const s = new WebSocket(url);
  s.onopen = () => opened();
  s.onmessage = e => message(typeof e.data === 'string' ? e.data : '')();
  s.onclose = e => closed(e.code)();
  s.onerror = () => s.close();
  return s;
};
export const socketSend = socket => value => () => socket.send(value);
export const socketClose = socket => () => socket.close();
const eventValue = e => ({
  type: e.type,
  message: e.message || e.reason?.message || '',
  key: e.key || '',
  code: e.code || '',
  shift: !!e.shiftKey,
  meta: !!e.metaKey,
  ctrl: !!e.ctrlKey,
  composing: !!e.isComposing,
  id: e.target?.id || '',
  tag: e.target?.tagName || '',
  value: e.target?.value || '',
  checked: !!e.target?.checked,
  start: e.target?.selectionStart || 0,
  end: e.target?.selectionEnd || 0,
  open: !!e.target?.open,
  dataset: {...e.target?.dataset},
  ancestors: e.composedPath?.().map(n => n.id).filter(Boolean) || [],
  storageKey: e.key || '',
  x: e.clientX || 0,
  y: e.clientY || 0
});
export const callback = name => emit => () => {
  const fn = value => emit(value)();
  window[name] = fn;
  return () => {
    if (window[name] === fn) delete window[name];
  };
};
export const eventData = e => () => eventValue(e);
export const focus = selector => () => document.querySelector(selector)?.focus();
export const selectRange = selector => start => end => () =>
  document.querySelector(selector)?.setSelectionRange(start, end);
const geometry = n => {
  if (!n) return {};
  const r = n.getBoundingClientRect();
  return {
    x: r.x,
    y: r.y,
    width: r.width,
    height: r.height,
    top: r.top,
    bottom: r.bottom,
    scrollTop: n.scrollTop,
    scrollHeight: n.scrollHeight,
    clientHeight: n.clientHeight,
    clientWidth: n.clientWidth,
    scrollWidth: n.scrollWidth,
    dataset: {...n.dataset},
    value: n.value || '',
    start: n.selectionStart || 0,
    end: n.selectionEnd || 0,
    text: n.textContent || '',
    focused: document.activeElement === n,
    open: !!n.open
  };
};
export const measure = selector => () => geometry(document.querySelector(selector));
export const measureChildren = selector => () =>
  [...(document.querySelector(selector)?.children || [])].map(geometry);
export const scrollIntoView = selector => () =>
  document.querySelector(selector)?.scrollIntoView({block: 'start'});
export const cssProperty = selector => name => () => {
  const n = document.querySelector(selector);
  return n ? getComputedStyle(n).getPropertyValue(name).trim() : '';
};
export const setStyle = selector => name => value => () =>
  document.querySelector(selector)?.style.setProperty(name, value);
export const setAttribute = selector => name => value => () =>
  document.querySelector(selector)?.setAttribute(name, value);
export const title = value => () => {
  document.title = value;
};
export const nativeMessage = value => () => {
  if (window.webkit?.messageHandlers?.browser) window.webkit.messageHandlers.browser.postMessage(value);
  else window.chrome?.webview?.postMessage(value);
};
export const historyPush = value => () => history.pushState(value, '');
export const historyReplace = path => () => history.replaceState(null, '', path);
export const historyBack = () => history.back();
export const reload = () => location.reload();
export const confirm = text => () => window.confirm(text);
export const clipboard = text => () => navigator.clipboard.writeText(text);
export const pickFile = accept => () => new Promise((resolve, reject) => {
  const input = document.createElement('input');
  input.type = 'file';
  input.accept = accept;
  input.style.cssText = 'position:fixed;left:-10000px;width:1px;height:1px;opacity:0';
  document.body.appendChild(input);
  let settled = false;
  const finish = (fn, value) => {
    if (settled) return;
    settled = true;
    input.remove();
    fn(value);
  };
  input.addEventListener('cancel', () => finish(resolve, null));
  input.addEventListener('change', () => finish(resolve, input.files[0] || null));
  try {
    input.click();
  } catch (error) {
    finish(reject, error);
  }
});
export const fileInfo = file => ({name: file.name, mime: file.type, size: file.size});
export const readFile = file => () => new Promise((resolve, reject) => {
  const reader = new FileReader();
  reader.onerror = () => reject(reader.error);
  reader.onabort = () => reject(new Error('File reading was cancelled.'));
  reader.onload = () => resolve(reader.result);
  reader.readAsDataURL(file);
});
export const canvasQR = image => width => height => () => {
  const canvas = document.createElement('canvas');
  canvas.width = width;
  canvas.height = height;
  const context = canvas.getContext('2d', {willReadFrequently: true});
  context.drawImage(image, 0, 0, width, height);
  const pixels = context.getImageData(0, 0, width, height).data;
  return RemoteVendor.jsQR(pixels, width, height)?.data || '';
};
export const loadImage = source => async () => {
  const image = new Image();
  image.src = source;
  await image.decode();
  return image;
};
export const imageSize = image => ({width: image.naturalWidth, height: image.naturalHeight});
export const videoImage = selector => () => {
  const video = document.querySelector(selector);
  return video?.readyState >= 2 && video.videoWidth ? video : null;
};
export const videoSize = video => ({width: video.videoWidth, height: video.videoHeight});
export const getCamera = constraints => () => navigator.mediaDevices.getUserMedia(constraints);
export const attachCamera = selector => stream => async () => {
  const video = document.querySelector(selector);
  video.srcObject = stream;
  await video.play();
};
export const cameraStop = stream => () => stream.getTracks().forEach(t => t.stop());
export const qrImageImpl = text => options => () => RemoteVendor.QRCode.toDataURL(text, options);
export const parseURL = base => value => {
  try {
    const u = new URL(value, base || undefined);
    return {href: u.href, origin: u.origin, protocol: u.protocol, host: u.hostname, path: u.pathname,
      search: u.search, hash: u.hash, username: u.username, password: u.password};
  } catch (error) {
    if (error instanceof TypeError) return null;
    throw error;
  }
};
export const encodeURI = encodeURIComponent;
export const decodeURI = value => {
  try {
    return decodeURIComponent(value);
  } catch {
    return value;
  }
};
const bytes = s =>
  typeof s === 'string' ? Uint8Array.from(atob(s), c => c.charCodeAt(0)) : Uint8Array.from(Object.values(s));
const b64 = b => btoa(Array.from(b, x => String.fromCharCode(x)).join(''));
export const base64Encode = value => b64(new TextEncoder().encode(value));
export const base64Decode = value => {
  try {
    return new TextDecoder().decode(bytes(value));
  } catch (error) {
    if (error instanceof DOMException) return null;
    throw error;
  }
};
export const byteKey = value => typeof value === 'string' ? value : b64(bytes(value));
export const startHostCrypto = () => SapiensCrypto.startHost();
export const byteLength = value => {
  try {
    return bytes(value).length;
  } catch {
    return -1;
  }
};
export const parseTime = value => {
  const n = Date.parse(value);
  return Number.isFinite(n) ? n : 0;
};
export const formatDate = locale => options => value => {
  const d = new Date(value);
  return Number.isFinite(d.getTime()) ? d.toLocaleString(locale || undefined, options) : '';
};
export const registerWorker = path => async () => {
  if ('serviceWorker' in navigator) await navigator.serviceWorker.register(path);
};
export const workerInstall = name => action => () => self.addEventListener(name, e => e.waitUntil(action({})()));
export const workerFetch = eligible => action => () => self.addEventListener('fetch', e => {
  const u = new URL(e.request.url);
  const r = {method: e.request.method, origin: u.origin, localOrigin: location.origin, url: e.request.url,
    path: u.pathname, mode: e.request.mode};
  if (eligible(r)) e.respondWith(action(r)());
});
export const cacheAll = key => urls => async () => {
  const c = await caches.open(key);
  await c.addAll(urls);
};
export const cacheKeys = () => caches.keys();
export const cacheDelete = key => async () => {
  await caches.delete(key);
};
export const fetchResponse = url => () => fetch(url);
export const activateWorker = () => self.skipWaiting();

export const requestBytesImpl = url => options => async () => {
  const r = await fetch(url, {...options, signal: AbortSignal.timeout(options.timeout)});
  return {status: r.status, mime: r.headers.get('Content-Type') || '', body: b64(new Uint8Array(await r.arrayBuffer()))};
};
export const removeAttribute = selector => name => () => document.querySelector(selector)?.removeAttribute(name);
export const timestamp = value => new Date(value).toISOString();

export const styleSheet = id => css => () => {
  let s = document.getElementById(id);
  if (!s) {
    s = document.createElement("style");
    s.id = id;
    document.documentElement.append(s);
  }
  s.textContent = css;
};
export const callbackResult = name => fn => () => {
  window[name] = value => fn(value)();
};

export const subscribeEvent = target => name => emit => () => {
  const node = target === "document" ? document : window;
  const listener = e => emit(e)();
  node.addEventListener(name, listener);
  return () => node.removeEventListener(name, listener);
};

export const subscribeMedia = query => emit => () => {
  const media = matchMedia(query);
  const listener = () => emit();
  media.addEventListener("change", listener);
  return () => media.removeEventListener("change", listener);
};
export const socketState = socket => () => socket.readyState;
export const sameSocket = a => b => a === b;
export const queryAll = selector => () => Array.from(document.querySelectorAll(selector));
export const property = node => key => () => node[key] ?? null;
export const setProperty = node => key => value => () => {
  node[key] = value;
};
export const nodeAttribute = node => key => value => () => node.setAttribute(key, value);
export const listen = selector => event => action => () => {
  const node = document.querySelector(selector);
  node?.addEventListener(event, e => action(e)());
};
export const detail = event => event.detail || 0;
export const callback2 = name => action => () => {
  window[name] = (a, b) => action(a)(b)();
};
export const rootAttribute = name => () => document.documentElement.getAttribute(name) || '';
export const topFrame = () => window.top === window;
export const sessionRead = key => () => sessionStorage.getItem(key) || '';
export const sessionWrite = key => value => () => sessionStorage.setItem(key, value);
export const observeStorage = notify => () => {
  const set = Storage.prototype.setItem;
  Storage.prototype.setItem = function (key, value) {
    set.call(this, key, value);
    if (this === localStorage) notify(String(key))(String(value))();
  };
};
export const nativeAvailable = () => !!nativeBridge();

const eventTarget = target => {
  if (target === 'document') return document;
  if (target === 'viewport') return visualViewport;
  return window;
};
export const subscribeRaw = target => name => emit => () => {
  const node = eventTarget(target);
  const fn = event => emit(event)();
  node?.addEventListener(name, fn);
  return () => node?.removeEventListener(name, fn);
};
export const promptInstall = event => async () => {
  await event.prompt();
};
export const registration = async () => (await navigator.serviceWorker?.getRegistration()) || null;
export const registrationUpdate = value => () => value.update();
export const registrationWorkers = value => [value.installing, value.waiting, value.active];
export const workerState = worker => () => worker.state;
export const workerStateChange = worker => action => () => {
  worker.addEventListener('statechange', action);
  return () => worker.removeEventListener('statechange', action);
};
export const cachedResponse = key => url => ignoreSearch => async () => {
  const cache = await caches.open(key);
  return (await cache.match(url, {ignoreSearch})) || null;
};
export const scrollTo = selector => value => () => {
  const node = document.querySelector(selector);
  if (node) node.scrollTop = value;
};
export const dialogOpen = node => () => node.open;
export const openDialog = node => () => node.showModal();
export const closeDialog = node => () => node.close();
export const digestImpl = algorithm => parts => async () => {
  const chunks = parts.map(bytes);
  const data = new Uint8Array(chunks.reduce((n, b) => n + b.length, 0));
  let cursor = 0;
  for (const chunk of chunks) {
    data.set(chunk, cursor);
    cursor += chunk.length;
  }
  return Array.from(new Uint8Array(await crypto.subtle.digest(algorithm, data)));
};
export const markupNodes = source => {
  const template = document.createElement('template');
  template.innerHTML = source;
  return Array.from(template.content.childNodes);
};
export const nodeType = node => node.nodeType;
export const nodeText = node => node.textContent || '';
export const nodeTag = node => node.localName;
export const nodeAttrs = node => Object.fromEntries(Array.from(node.attributes, a => [a.name, a.value]));
export const nodeChildren = node => Array.from(node.childNodes);
export const nodeSource = node => node.outerHTML;
let installEvent = null;
export const keepInstallEvent = event => () => { installEvent = event; };
export const takeInstallEvent = () => {
  const event = installEvent;
  installEvent = null;
  return event;
};

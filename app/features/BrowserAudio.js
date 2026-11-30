export const allocate = size => () => new Float32Array(size);
export const sampleCount = samples => samples.length;
export const sampleAt = samples => index => samples[index];
export const writeSample = samples => index => value => () => {
  samples[index] = value;
};
export const sliceSamples = start => end => samples => samples.slice(start,end);
export const appendSamples = a => b => {
  const result = new Float32Array(a.length + b.length);
  result.set(a);
  result.set(b, a.length);
  return result;
};
export const allocateWave = size => () => new DataView(new ArrayBuffer(size));
export const write8 = view => offset => value => () => view.setUint8(offset,value);
export const write16 = view => offset => value => () => view.setInt16(offset,value,true);
export const write32 = view => offset => value => () => view.setUint32(offset,value,true);
export const waveBase64 = view => {
  const bytes = new Uint8Array(view.buffer);
  let text = '';
  for (let i = 0; i < bytes.length; i += 32768) {
    text += String.fromCharCode(...bytes.subarray(i, i + 32768));
  }
  return btoa(text);
};
export const microphone = constraints => () => navigator.mediaDevices.getUserMedia(constraints).catch(normalize);
export const newContext = () => new AudioContext();
export const sampleRate = context => context.sampleRate;
export const loadWorklet = context => url => () => context.audioWorklet.addModule(url).catch(normalize);
export const connectAudio = context => stream => name => receive => () => {
  const source = context.createMediaStreamSource(stream);
  const node = new AudioWorkletNode(context, name);
  node.port.onmessage = event => receive(event.data)();
  source.connect(node);
  node.connect(context.destination);
  return {source, node};
};
export const disconnectAudio = connection => () => {
  connection.node.port.onmessage = null;
  connection.source.disconnect();
  connection.node.disconnect();
};
export const stopTracks = stream => () => stream.getTracks().forEach(track=>track.stop());
export const closeContext = context => () => context.close().catch(normalize);
export const microphoneAvailable = () => !!navigator.mediaDevices?.getUserMedia;
const normalize = error => {
  const plainError = error instanceof Error && !(error instanceof DOMException);
  if (plainError) throw error;
  const prefix = error?.name ? error.name + ': ' : '';
  throw new Error(prefix + (error?.message || String(error)));
};

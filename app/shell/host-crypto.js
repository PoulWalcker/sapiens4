const alive = new WebSocket(location.origin.replace(/^http/, 'ws') + '/api/host/alive');
alive.addEventListener('close', () => window.close());
SapiensCrypto.startHost();

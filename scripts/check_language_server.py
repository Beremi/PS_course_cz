"""Check R language-server initialization, completion and syntax diagnostics."""
import json
import os
from pathlib import Path
import selectors
import subprocess
import sys
import tempfile
import time

with tempfile.TemporaryDirectory(prefix='.ps-lsp-', dir=Path.home()) as directory:
    path = Path(directory) / 'example.R'
    path.write_text('mean(c(1, 2))\nmea\n')
    process = subprocess.Popen(['R', '--slave', '-e', 'options(languageserver.debug = TRUE); languageserver::run()' if os.environ.get('PS_LSP_DEBUG') else 'languageserver::run()'],
                               stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                               stderr=sys.stderr if os.environ.get('PS_LSP_DEBUG') else subprocess.DEVNULL)
    selector = selectors.DefaultSelector()
    selector.register(process.stdout, selectors.EVENT_READ)
    buffer = b''

    def send(method, params, request_id=None):
        message = {'jsonrpc': '2.0', 'method': method, 'params': params}
        if request_id is not None:
            message['id'] = request_id
        data = json.dumps(message).encode()
        process.stdin.write(f'Content-Length: {len(data)}\r\n\r\n'.encode() + data)
        process.stdin.flush()

    def receive(predicate, timeout=45):
        global buffer
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if b'\r\n\r\n' in buffer:
                header, body = buffer.split(b'\r\n\r\n', 1)
                length = int(next(x.split(b':', 1)[1] for x in header.split(b'\r\n')
                                  if x.lower().startswith(b'content-length:')))
                if len(body) >= length:
                    message = json.loads(body[:length])
                    if os.environ.get('PS_LSP_DEBUG'):
                        print(str(message)[:1500], flush=True)
                    buffer = body[length:]
                    if predicate(message):
                        return message
                    continue
            if selector.select(timeout=0.2):
                data = os.read(process.stdout.fileno(), 65536)
                if not data:
                    raise RuntimeError('R language server exited unexpectedly')
                buffer += data
        raise TimeoutError('R language server did not return the expected response')

    try:
        send('initialize', {'processId': os.getpid(), 'rootUri': Path(directory).as_uri(), 'rootPath': directory,
                            'capabilities': {}}, 1)
        initialized = receive(lambda x: x.get('id') == 1)
        assert 'result' in initialized, initialized
        send('initialized', {})
        send('textDocument/didOpen', {'textDocument': {'uri': path.as_uri(),
             'languageId': 'r', 'version': 1, 'text': path.read_text()}})
        send('textDocument/completion', {'textDocument': {'uri': path.as_uri()},
             'position': {'line': 1, 'character': 3}}, 2)
        response = receive(lambda x: x.get('id') == 2)
        result = response.get('result') or []
        items = result.get('items', []) if isinstance(result, dict) else result
        assert any(x.get('label', '').startswith('mean') for x in items), response
        send('textDocument/didChange', {'textDocument': {'uri': path.as_uri(), 'version': 2},
             'contentChanges': [{'text': 'mean(1))\n'}]})
        diagnostic = receive(lambda x: x.get('method') == 'textDocument/publishDiagnostics'
                             and any(d.get('severity') == 1
                                     for d in x.get('params', {}).get('diagnostics', [])))
        assert all('Failed to run diagnostics' not in d.get('message', '')
                   for d in diagnostic['params']['diagnostics']), diagnostic
        print('PASS: R language-server initialization, mean completion and syntax diagnostics')
        send('shutdown', None, 3)
        receive(lambda x: x.get('id') == 3)
        send('exit', None)
    finally:
        selector.close()
        process.terminate()
        process.wait(timeout=10)

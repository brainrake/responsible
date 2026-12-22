module Network.HTTP.Transport

import Network.Address
import Network.HTTP.Types

-- Node runs each Idris handler synchronously on the event loop.
export
newLock : IO (Maybe (IO (), IO ()))
newLock = pure Nothing

%foreign """
    node:lambda:(host, port, limit, handle) => {
      const server = require('node:http').createServer((req, res) => {
        const chunks = [];
        let size = 0;
        req.on('error', () => res.destroy());
        req.on('data', chunk => {
          if (res.writableEnded) return;
          size += chunk.length;
          if (size > limit) return res.writeHead(413).end();
          chunks.push(chunk);
        });
        req.on('end', () => {
          if (res.writableEnded) return;
          let body;
          try {
            body = new TextDecoder('utf-8', { fatal: true, ignoreBOM: true }).decode(Buffer.concat(chunks));
          } catch {
            return res.writeHead(400).end();
          }
          handle(req.method)(req.url)(req.rawHeaders)(body)(res)();
        });
      });
      server.setTimeout(5000);
      let next = Number(port);
      server.on('error', err => {
        if (err.code !== 'EADDRINUSE' || next >= Number(port) + 10 || next >= 65535) throw err;
        server.listen(++next, host);
      });
      server.once('listening', () => {
        console.log('Listening on http://' + host + ':' + server.address().port + '/');
      });
      server.listen(next, host);
    }
    """
prim__listen : String -> Int -> Int -> (String -> String -> AnyPtr -> String -> AnyPtr -> PrimIO ()) -> PrimIO ()

%foreign "node:lambda:hs => hs.length"
headerCount : AnyPtr -> Int32

%foreign "node:lambda:(hs, i) => hs[i]"
headerAt : AnyPtr -> Int32 -> String

%foreign "node:lambda:(res, key, value) => res.appendHeader(key, value)"
prim__header : AnyPtr -> String -> String -> PrimIO ()

%foreign "node:lambda:(res, code, body) => { res.statusCode = Number(code); res.end(body); }"
prim__end : AnyPtr -> Int -> String -> PrimIO ()

||| Serve requests using Node's built-in HTTP server.
export
serve : NetworkAddress -> (Request -> IO Response) -> IO ()
serve (host, port) app = primIO $ prim__listen (show host) port maxBody $ \verb, target, hs, body, res => toPrim $ do
    let headers = [(headerAt hs i, headerAt hs (i + 1)) | i <- [0,2..headerCount hs - 1]]
    let req = requestFromTarget (methodFromString verb) target headers body
    reply <- prepareResponse <$> app req
    for_ reply.headers $ \(k, v) => primIO (prim__header res k v)
    primIO (prim__end res reply.code reply.body)
    putStrLn $ verb ++ " " ++ req.path ++ " " ++ show reply.code

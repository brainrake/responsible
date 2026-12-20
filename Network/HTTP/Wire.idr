module Network.HTTP.Wire

import Data.Buffer
import Data.List
import Data.Maybe
import Data.String
import Data.String.Parser
import Network.HTTP.Types
import Network.Address
import Network.FFI

maxHeader : Int
maxHeader = 65536

||| Maximum request body size in bytes across HTTP transports.
export
maxBody : Int
maxBody = 8388608


-- Idris 0.8's Network.FFI adds a flags argument absent from idris_net.h.
%foreign "C:idrnet_send_bytes, libidris2_support, idris_net.h"
prim__sendBytes : Int -> Buffer -> Int -> PrimIO Int

||| Write all UTF-8 bytes, retrying even if a partial write splits a character.
export
sendAll : Socket -> String -> IO (Either String ())
sendAll sock text = do
    let size = stringByteLength text
    Just buf <- newBuffer size
        | Nothing => pure $ Left "Cannot allocate send buffer"
    setString buf 0 text
    write buf size
  where
    write : Buffer -> Int -> IO (Either String ())
    write buf size = do
        n <- primIO $ prim__sendBytes sock.descriptor buf size
        if n == size then pure (Right ())
          else if n <= 0 then pure (Left "Socket write failed")
          else do
            Just rest <- newBuffer (size - n)
                | Nothing => pure $ Left "Cannot allocate send buffer"
            copyData buf n (size - n) rest 0
            write rest (size - n)


fieldChar : Char -> Bool
fieldChar c = c == '\t' || (c >= ' ' && ord c /= 127)

||| Check HTTP header name and value characters.
export
validHeader : Header -> Bool
validHeader (k, v) = k /= "" && all token (unpack k) && all fieldChar (unpack v)
  where
    token : Char -> Bool
    token c = ord c < 128 && (isAlphaNum c || elem c (unpack "!#$%&'*+-.^_`|~"))


contentLength : Headers -> Either String (Maybe Int)
contentLength hs = do
    unless (all validHeader hs) $ Left "Invalid HTTP header"
    when (isJust (lookupHeader "Transfer-Encoding" hs)) $ Left "Unsupported Transfer-Encoding"
    case filter (\(k, _) => toLower k == "content-length") hs of
        [] => Right Nothing
        [(_, v)] => case unpack (trim v) of
            [] => Left "Empty Content-Length"
            ds => Just <$> foldlM digitValue 0 ds
        _ => Left "Multiple Content-Length headers"
  where
    digitValue : Int -> Char -> Either String Int
    digitValue n c =
        let next = n * 10 + ord c - ord '0' in
        if c < '0' || c > '9' then Left "Invalid Content-Length"
        else if next > maxBody then Left "HTTP body too large"
        else Right next


-- Nothing means a close-delimited response. Requests never use this mode.
Frame : Type -> Type
Frame a = (Maybe Int, String -> a)

requestFrame : String -> Either String (Frame Request)
requestFrame text = do
    (MkRequest method path query hs _, _) <- parse parseRequest text
    len <- contentLength hs
    pure (Just (fromMaybe 0 len), MkRequest method path query hs)


responseHead : Parser (Int, Headers)
responseHead = do
    _ <- string "HTTP/1."
    _ <- char '0' <|> char '1'
    _ <- char ' '
    status <- takeWhile1 isDigit
    _ <- char ' '
    _ <- takeWhile fieldChar
    _ <- string "\r\n"
    hs <- parseHeaders
    _ <- string "\r\n"
    eos
    pure (if length status == 3 then cast status else 0, hs)

responseFrame : Method -> String -> Either String (Frame Response)
responseFrame method text = do
    ((code, hs), _) <- parse responseHead text
    when (code < 200 || code > 599) $ Left "Invalid or unsupported HTTP status"
    len <- contentLength hs
    when (code == 204 && isJust len) $ Left "Content-Length on 204 response"
    let empty = method == Head || code == 204 || code == 304
    pure (if empty then Just 0 else len, MkResponse code hs)


-- Resume at most three bytes before the new data to catch split CRLFCRLF.
headerEnd : Buffer -> Int -> Int -> IO (Maybe Int)
headerEnd buf pos used = do
    if pos + 4 > used then pure Nothing else do
        b <- getBits8 buf pos
        if b /= 13 then headerEnd buf (pos + 1) used else do
            lf <- getBits8 buf (pos + 1)
            cr <- getBits8 buf (pos + 2)
            end <- getBits8 buf (pos + 3)
            if lf == 10 && cr == 13 && end == 10 then pure (Just (pos + 4))
              else headerEnd buf (pos + 1) used


-- Some backends replace invalid sequences with U+FFFD. Only round-trip
-- suspect strings so a literal replacement character remains valid input.
decode : Buffer -> Int -> Int -> IO (Either String String)
decode buf start count = do
    text <- getString buf start count
    if stringByteLength text /= count then pure (Left "Invalid UTF-8")
      else if not (isInfixOf "�" text) then pure (Right text)
      else do
        Just check <- newBuffer count
            | Nothing => pure $ Left "Cannot allocate UTF-8 buffer"
        setString check 0 text
        verify check text 0
  where
    verify : Buffer -> String -> Int -> IO (Either String String)
    verify check text i = do
        if i == count then pure (Right text) else do
            x <- getBits8 buf (start + i)
            y <- getBits8 check i
            if x == y then verify check text (i + 1) else pure (Left "Invalid UTF-8")


grow : Buffer -> Int -> Int -> IO (Maybe Buffer)
grow buf needed limit = do
    size <- rawSize buf
    if needed <= size then pure (Just buf) else resizeBuffer buf (min limit (size * 2))


receive : Socket -> (String -> Either String (Frame a)) -> IO (Either String a)
receive sock frame = do
    Just chunk <- newBuffer 8192
        | Nothing => pure $ Left "Cannot allocate receive buffer"
    Just buf <- newBuffer maxHeader
        | Nothing => pure $ Left "Cannot allocate header buffer"
    headersLoop chunk buf 0
  where
    readChunk : Buffer -> Int -> IO Int
    readChunk chunk limit = primIO $ prim__idrnet_recv_bytes sock.descriptor chunk (min 8192 limit) 0

    bodyLoop : Buffer -> Buffer -> Int -> Int -> Frame a -> IO (Either String a)
    bodyLoop chunk buf start used (len, build) = do
        let count = used - start
        let limit = fromMaybe maxBody len
        if count > limit then pure (Left "Excess HTTP body bytes")
          else if len == Just count then map build <$> decode buf start count
          else do
            n <- readChunk chunk (fromMaybe (maxBody + 1) len - count)
            if n < 0 then pure (Left "Socket read failed")
              else if n == 0 then
                if isJust len then pure (Left "Truncated HTTP body")
                  else map build <$> decode buf start count
              else do
                Just dest <- grow buf (used + n) (start + limit + 1)
                    | Nothing => pure $ Left "Cannot grow receive buffer"
                copyData chunk 0 n dest used
                bodyLoop chunk dest start (used + n) (len, build)

    headersLoop : Buffer -> Buffer -> Int -> IO (Either String a)
    headersLoop chunk buf used = do
        if used == maxHeader then pure (Left "HTTP headers too large") else do
            n <- readChunk chunk (maxHeader - used)
            if n <= 0 then pure (Left "Incomplete HTTP headers") else do
                copyData chunk 0 n buf used
                Just start <- headerEnd buf (max 0 (used - 3)) (used + n)
                    | Nothing => headersLoop chunk buf (used + n)
                text <- decode buf 0 start
                case the (Either String (Frame a)) (text >>= frame) of
                    Left err => pure (Left err)
                    Right info => bodyLoop chunk buf start (used + n) info


||| Read one bounded HTTP request using Content-Length for the body.
export
receiveRequest : Socket -> IO (Either String Request)
receiveRequest sock = receive sock requestFrame


||| Send one HTTP request over IPv4 and close the connection.
export
exchange : NetworkAddress -> Method -> String -> Headers -> String -> IO (Either String Response)
exchange (addr@(IPv4Addr _ _ _ _), port) method target hs body = do
    Right sock <- socket AF_INET Stream 0
        | Left err => pure $ Left ("Socket creation failed: " ++ show err)
    result <- run sock
    close sock
    pure result
  where
    run : Socket -> IO (Either String Response)
    run sock = do
        0 <- connect sock addr port
            | err => pure $ Left ("Connect failed: " ++ show err)
        let headers = [("Host", show addr ++ ":" ++ show port),
                       ("Content-Length", show (stringByteLength body)),
                       ("Connection", "close")] ++ hs
        Right () <- sendAll sock (show method ++ " " ++ target ++ " HTTP/1.1\r\n" ++
                                  encodeHeaders headers ++ "\r\n" ++ body)
            | Left err => pure (Left err)
        receive sock (responseFrame method)
exchange _ _ _ _ _ = pure $ Left "Only IPv4 addresses are supported"

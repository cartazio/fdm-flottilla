{-# LANGUAGE OverloadedStrings #-}
-- JSON-RPC envelope and Moonraker object selection; independent of transport.
-- Author: Carter Schonwald
module Fleetholm.Chrome.Moonraker.Protocol
    ( Request, method, params, Fault (..), decodeRequest, reply, failure, notify
    , objectParameter, textParameter, select ) where

import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Data.Vector qualified as V

data Request = Request { identity :: !(Maybe Value), method :: !Text, arguments :: !Value }
    deriving Show
data Fault = Fault !Int !Text deriving (Eq, Show)

decodeRequest :: ByteString -> Either Fault Request
decodeRequest bytes = case eitherDecode bytes of
    Left _ -> Left (Fault (-32700) "Invalid JSON")
    Right (Object fields) | KM.lookup "jsonrpc" fields == Just (String "2.0")
        , Just (String name) <- KM.lookup "method" fields -> do
            let ident = KM.lookup "id" fields
            case ident of
                Just (Array _) -> invalid
                Just (Object _) -> invalid
                Just (Bool _) -> invalid
                _ -> pure ()
            Right (Request ident name (maybe (Object KM.empty) id (KM.lookup "params" fields)))
    Right _ -> invalid
  where invalid = Left (Fault (-32600) "Invalid JSON-RPC request")

-- Parameter validation happens after envelope recognition: failures retain the
-- request ID, and notifications still suppress their error response.
params :: Request -> Either Fault Object
params request = case arguments request of
    Object fields -> Right fields
    _ -> Left (Fault (-32602) "This API requires named parameters")

reply :: Request -> Either Fault Value -> Maybe Value
reply request result = (\ident -> envelope ident result) <$> identity request
failure :: Fault -> Value
failure problem = envelope Null (Left problem)
envelope :: Value -> Either Fault Value -> Value
envelope ident result = object (["jsonrpc" .= String "2.0", "id" .= ident] ++
    [either (\(Fault code message) -> "error" .= object ["code" .= code,"message" .= message])
            ("result" .=) result])
notify :: Text -> [Value] -> Value
notify name values = object ["jsonrpc" .= String "2.0", "method" .= name, "params" .= values]

objectParameter :: Key -> Object -> Either Fault Object
objectParameter key fields = case KM.lookup key fields of
    Just (Object value) -> Right value
    _ -> Left (Fault (-32602) ("Expected object parameter: " <> Key.toText key))
textParameter :: Key -> Object -> Either Fault Text
textParameter key fields = case KM.lookup key fields of
    Just (String value) -> Right value
    _ -> Left (Fault (-32602) ("Expected text parameter: " <> Key.toText key))

-- Unknown objects/fields are omitted, as in Moonraker's printer queries.
-- Validate even selectors for absent objects: malformed input is not success.
select :: Object -> Object -> Either Fault Object
select requested available = KM.fromList . concat <$> traverse choose (KM.toList requested)
  where
    choose (key,selection) = do
        names <- case selection of
            Null -> Right Nothing
            Array values -> Just <$> traverse field (V.toList values)
            _ -> Left bad
        pure $ case KM.lookup key available of
            Nothing -> []
            Just value -> [(key, case (names,value) of
                (Just fields,Object contents) -> Object (KM.filterWithKey (\k _ -> k `elem` fields) contents)
                _ -> value)]
    field (String name) = Right (Key.fromText name)
    field _ = Left bad
    bad = Fault (-32602) "Object selectors must be null or lists of field names"

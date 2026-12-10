module ShineApi.Infra.Auth
  ( AuthConfig (..)
  , AuthUser (..)
  , hashPassword
  , verifyPassword
  , signJwt
  , verifyJwt
  , requireAuth
  , extractBearerToken
  ) where

import Ask hiding (JwtClaims)
import Crypto.Hash (Digest, SHA256, hash)
import Crypto.MAC.HMAC (HMAC, hmac)
import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict', encode)
import Data.ByteArray (constEq, convert)
import Data.ByteString qualified as BS
import Data.ByteString.Base64.URL qualified as B64Url
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BSL
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Generics (Generic)

newtype AuthConfig = AuthConfig
  { jwtSecret :: BS.ByteString
  }

data AuthUser = AuthUser
  { userId :: !Int64
  , email :: !Text
  }
  deriving stock (Eq, Show, Generic)

data JwtClaims = JwtClaims
  { sub :: !Int64
  , email :: !Text
  , exp :: !Int64
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Base64URL without '=' padding (RFC 7515).
b64UrlEncode :: BS.ByteString -> BS.ByteString
b64UrlEncode = BS8.takeWhile (/= '=') . B64Url.encode

b64UrlDecode :: BS.ByteString -> Either String BS.ByteString
b64UrlDecode raw =
  let remLen = BS.length raw `mod` 4
      padded = case remLen of
        2 -> raw <> "=="
        3 -> raw <> "="
        _ -> raw
   in B64Url.decode padded

-- | Iterative salted SHA-256 password hashing (10,000 rounds, stored as "<salt_b64>$<hash_b64>").
stretchHash :: BS.ByteString -> BS.ByteString -> BS.ByteString
stretchHash salt pass =
  go (10000 :: Int) (sha256 (salt <> ":" <> pass))
  where
    sha256 :: BS.ByteString -> BS.ByteString
    sha256 bs = convert (hash bs :: Digest SHA256)

    go :: Int -> BS.ByteString -> BS.ByteString
    go 0 acc = acc
    go n acc = go (n - 1) (sha256 (salt <> acc))

hashPassword :: Text -> IO Text
hashPassword plain = do
  salt <- getRandomBytes 16
  let derived = stretchHash salt (TE.encodeUtf8 plain)
  pure (TE.decodeUtf8 (b64UrlEncode salt) <> "$" <> TE.decodeUtf8 (b64UrlEncode derived))

verifyPassword :: Text -> Text -> Bool
verifyPassword plain stored =
  case T.splitOn "$" stored of
    [saltTxt, hashTxt] ->
      case (b64UrlDecode (TE.encodeUtf8 saltTxt), b64UrlDecode (TE.encodeUtf8 hashTxt)) of
        (Right salt, Right expected) ->
          let actual = stretchHash salt (TE.encodeUtf8 plain)
           in constEq actual expected
        _ -> False
    _ -> False

hmacSha256 :: BS.ByteString -> BS.ByteString -> BS.ByteString
hmacSha256 secret msg = convert (hmac secret msg :: HMAC SHA256)

-- | Sign a 7-day HS256 JWT for the given user.
signJwt :: AuthConfig -> Int64 -> Text -> IO Text
signJwt cfg uid userEmail = do
  now <- round <$> getPOSIXTime
  let claims = JwtClaims {sub = uid, email = userEmail, exp = now + 7 * 24 * 3600}
      hdrB64 = b64UrlEncode "{\"alg\":\"HS256\",\"typ\":\"JWT\"}"
      payB64 = b64UrlEncode (BSL.toStrict (encode claims))
      signingInput = hdrB64 <> "." <> payB64
      sigB64 = b64UrlEncode (hmacSha256 cfg.jwtSecret signingInput)
  pure (TE.decodeUtf8 (signingInput <> "." <> sigB64))

verifyJwt :: AuthConfig -> Text -> IO (Either Text AuthUser)
verifyJwt cfg token =
  case T.splitOn "." (T.strip token) of
    [hdrTxt, payTxt, sigTxt] -> do
      let signingInput = TE.encodeUtf8 (hdrTxt <> "." <> payTxt)
          expectedSig = b64UrlEncode (hmacSha256 cfg.jwtSecret signingInput)
      if not (constEq (TE.encodeUtf8 sigTxt) expectedSig)
        then pure (Left "Token invalide")
        else case b64UrlDecode (TE.encodeUtf8 payTxt) of
          Left _ -> pure (Left "Payload JWT illisible")
          Right payBytes -> case eitherDecodeStrict' @JwtClaims payBytes of
            Left _ -> pure (Left "Claims JWT invalides")
            Right claims -> do
              now <- round <$> getPOSIXTime
              if claims.exp < now
                then pure (Left "Session expirée")
                else pure (Right (AuthUser {userId = claims.sub, email = claims.email}))
    _ -> pure (Left "Format de token invalide")

extractBearerToken :: Request -> Maybe Text
extractBearerToken req = do
  raw <- header "Authorization" req
  let txt = T.strip raw
  T.stripPrefix "Bearer " txt

-- | Require a valid Bearer JWT in the request, or abort with 401.
requireAuth :: Request -> AskM Container AuthUser
requireAuth req = do
  authCfg <- resolve @AuthConfig
  case extractBearerToken req of
    Nothing -> abortUnauthorized "Authentification requise"
    Just tok -> do
      res <- liftIO (verifyJwt authCfg tok)
      case res of
        Left msg -> abortUnauthorized msg
        Right user -> pure user

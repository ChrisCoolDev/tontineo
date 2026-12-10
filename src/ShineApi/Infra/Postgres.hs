module ShineApi.Infra.Postgres
  ( PostgresConfig (..)
  , openPostgresDb
  , postgresFromEnv
  ) where

import Ask (Config, DbConnection (..), DbError (..), DbHandle (..), SqlDialect (..), SqlRow, SqlValue (..), getTextOr)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (SomeException, onException, throwIO, try)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (defaultTimeLocale, formatTime)
import Data.Vector qualified as V
import Database.PostgreSQL.LibPQ qualified as PQ
import Text.Read (readMaybe)

newtype PostgresConfig = PostgresConfig
  { connectionUrl :: Text
  }
  deriving stock (Eq, Show)

toPgParam :: SqlValue -> Maybe (PQ.Oid, BS.ByteString, PQ.Format)
toPgParam val = case val of
  SqlNull -> Nothing
  SqlInteger n -> Just (PQ.Oid 0, BS8.pack (show n), PQ.Text)
  SqlDouble d -> Just (PQ.Oid 0, BS8.pack (show d), PQ.Text)
  SqlText t -> Just (PQ.Oid 0, TE.encodeUtf8 t, PQ.Text)
  SqlBool b -> Just (PQ.Oid 0, if b then "true" else "false", PQ.Text)
  SqlBlob bs -> Just (PQ.Oid 17, bs, PQ.Binary)
  SqlNumeric s -> Just (PQ.Oid 0, BS8.pack (show s), PQ.Text)
  SqlTimestamp ts -> Just (PQ.Oid 0, BS8.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" ts), PQ.Text)
  SqlUuid u -> Just (PQ.Oid 0, BS8.pack (show u), PQ.Text)
  SqlJson v -> Just (PQ.Oid 0, BSL.toStrict (Aeson.encode v), PQ.Text)

fromPgField :: PQ.Oid -> Maybe BS.ByteString -> SqlValue
fromPgField _ Nothing = SqlNull
fromPgField (PQ.Oid oid) (Just bs) = case oid of
  16 -> SqlBool (bs == "t" || bs == "true" || bs == "1")
  20 -> parseInt bs
  21 -> parseInt bs
  23 -> parseInt bs
  700 -> parseDbl bs
  701 -> parseDbl bs
  17 -> SqlBlob bs
  _ -> SqlText (TE.decodeUtf8With lenientDecode bs)
  where
    parseInt :: BS.ByteString -> SqlValue
    parseInt raw = case readMaybe @Int64 (BS8.unpack raw) of
      Just n -> SqlInteger n
      Nothing -> SqlText (TE.decodeUtf8With lenientDecode raw)

    parseDbl :: BS.ByteString -> SqlValue
    parseDbl raw = case readMaybe @Double (BS8.unpack raw) of
      Just d -> SqlDouble d
      Nothing -> SqlText (TE.decodeUtf8With lenientDecode raw)

extractResultError :: PQ.Connection -> Maybe PQ.Result -> IO Text
extractResultError conn mRes = do
  mResErr <- case mRes of
    Nothing -> pure Nothing
    Just res -> PQ.resultErrorMessage res
  case mResErr of
    Just msg | not (BS.null msg) -> pure (TE.decodeUtf8With lenientDecode msg)
    _ -> do
      mConnErr <- PQ.errorMessage conn
      pure $ case mConnErr of
        Just msg | not (BS.null msg) -> TE.decodeUtf8With lenientDecode msg
        _ -> "Unknown PostgreSQL error"

checkResultStatus :: PQ.Connection -> Maybe PQ.Result -> IO PQ.Result
checkResultStatus conn Nothing = do
  err <- extractResultError conn Nothing
  throwIO (DbQueryError err)
checkResultStatus conn (Just res) = do
  st <- PQ.resultStatus res
  case st of
    PQ.CommandOk -> pure res
    PQ.TuplesOk -> pure res
    PQ.EmptyQuery -> pure res
    _ -> do
      err <- extractResultError conn (Just res)
      throwIO (DbQueryError err)

readRows :: PQ.Result -> IO [SqlRow]
readRows res = do
  PQ.Row nRows <- PQ.ntuples res
  PQ.Col nCols <- PQ.nfields res
  colOids <- mapM (PQ.ftype res . PQ.Col) [0 .. nCols - 1]
  mapM (readRow nCols colOids) [0 .. nRows - 1]
  where
    readRow nCols colOids rIdx =
      V.fromList
        <$> mapM
          ( \(cIdx, oid) -> do
              mVal <- PQ.getvalue res (PQ.Row rIdx) (PQ.Col cIdx)
              pure (fromPgField oid mVal)
          )
          (zip [0 .. nCols - 1] colOids)

mkConn :: PQ.Connection -> DbConnection
mkConn conn =
  DbConnection
    { dialect = PostgresDialect
    , queryRaw = \sql params -> do
        mRes <- PQ.execParams conn (TE.encodeUtf8 sql) (map toPgParam params) PQ.Text
        res <- checkResultStatus conn mRes
        readRows res
    , execRaw = \sql params -> do
        mRes <- PQ.execParams conn (TE.encodeUtf8 sql) (map toPgParam params) PQ.Text
        res <- checkResultStatus conn mRes
        mTuples <- PQ.cmdTuples res
        pure $ case mTuples >>= readMaybe @Int64 . BS8.unpack of
          Just n -> n
          Nothing -> 0
    , execBatch = \sql -> do
        mRes <- PQ.exec conn (TE.encodeUtf8 sql)
        _ <- checkResultStatus conn mRes
        pure ()
    }

connectFresh :: Text -> IO PQ.Connection
connectFresh connUrl = do
  conn <- PQ.connectdb (TE.encodeUtf8 connUrl)
  st <- PQ.status conn
  if st == PQ.ConnectionOk
    then pure conn
    else do
      mErr <- PQ.errorMessage conn
      PQ.finish conn
      let msg = fromMaybe "Failed to connect to PostgreSQL" (TE.decodeUtf8With lenientDecode <$> mErr)
      throwIO (DbQueryError ("PostgreSQL connection failed: " <> msg))

-- | Ensure the connection is alive (handles Neon serverless idle compute wakeups).
ensureHealthyConn :: Text -> IORef PQ.Connection -> IO PQ.Connection
ensureHealthyConn connUrl connRef = do
  conn <- readIORef connRef
  st <- PQ.status conn
  if st == PQ.ConnectionOk
    then do
      pingRes <- PQ.exec conn "SELECT 1"
      case pingRes of
        Just r -> do
          rSt <- PQ.resultStatus r
          if rSt == PQ.TuplesOk
            then pure conn
            else reconnect conn
        Nothing -> reconnect conn
    else reconnect conn
  where
    reconnect oldConn = do
      _ <- try @SomeException (PQ.finish oldConn)
      fresh <- connectFresh connUrl
      writeIORef connRef fresh
      pure fresh

-- | Open a thread-safe PostgreSQL (Neon) 'DbHandle'.
openPostgresDb :: PostgresConfig -> IO DbHandle
openPostgresDb cfg = do
  initialConn <- connectFresh cfg.connectionUrl
  connRef <- newIORef initialConn
  lock <- newMVar ()
  closedRef <- newIORef False

  let withLiveConn :: (PQ.Connection -> IO a) -> IO a
      withLiveConn action =
        withMVar lock $ \_ -> do
          isClosed <- atomicModifyIORef' closedRef (\c -> (c, c))
          if isClosed
            then throwIO (DbQueryError "PostgreSQL database handle is closed")
            else do
              conn <- ensureHealthyConn cfg.connectionUrl connRef
              action conn

  pure
    DbHandle
      { dialect = PostgresDialect
      , withConnection = \action -> withLiveConn (\conn -> action (mkConn conn))
      , withTransaction = \action -> withLiveConn $ \conn -> do
          _ <- PQ.exec conn "BEGIN;" >>= checkResultStatus conn
          res <-
            action (mkConn conn) `onException` do
              _ <- try @SomeException (PQ.exec conn "ROLLBACK;")
              pure ()
          _ <- PQ.exec conn "COMMIT;" >>= checkResultStatus conn
          pure res
      , closeDb =
          withMVar lock $ \_ -> do
            shouldClose <- atomicModifyIORef' closedRef $ \alreadyClosed ->
              if alreadyClosed then (True, False) else (True, True)
            if shouldClose
              then do
                conn <- readIORef connRef
                PQ.finish conn
              else pure ()
      }

-- | Open a PostgreSQL 'DbHandle' reading @DATABASE_URL@ from 'Config'.
postgresFromEnv :: Config -> IO DbHandle
postgresFromEnv cfg =
  let url = T.strip (getTextOr "DATABASE_URL" "" cfg)
   in if T.null url
        then throwIO (DbQueryError "DATABASE_URL is not set. Please configure your Neon PostgreSQL connection string in .env")
        else openPostgresDb (PostgresConfig url)

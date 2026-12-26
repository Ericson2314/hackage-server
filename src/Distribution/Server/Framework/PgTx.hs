{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- | Transaction monad for PostgreSQL operations.
--
-- 'PgTx' is a 'ReaderT' over a single 'PG.Connection', ensuring all
-- operations within a transaction use the same connection. The type
-- system prevents accidentally using the connection pool inside a
-- transaction.
--
-- Use 'beamTx' for beam queries and 'pgTxRaw' for raw
-- postgresql-simple operations.
module Distribution.Server.Framework.PgTx
  ( PgTx(..)  -- constructor exported for runPgTx in PostgreSQL module
  , beamTx
  , pgTxRaw
    -- * SQL statements
  , pgQuery
  , pgExecute
  , pgExecuteMany
  , pgForEach
  , pgQueryBatched
  ) where

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO(..))
import Control.Monad.Reader (ReaderT(..), ask)
import qualified Database.PostgreSQL.Simple as PG
import Database.Beam.Postgres (Pg, runBeamPostgres)

-- | A monad for transactional database operations.
-- All operations use the same connection (from the reader).
newtype PgTx a = PgTx (ReaderT PG.Connection IO a)
  deriving (Functor, Applicative, Monad, MonadIO)

-- | Run a beam query inside the transaction.
beamTx :: Pg a -> PgTx a
beamTx action = PgTx $ do
  conn <- ask
  liftIO $ runBeamPostgres conn action

-- | Run a raw postgresql-simple operation inside the transaction.
pgTxRaw :: (PG.Connection -> IO a) -> PgTx a
pgTxRaw action = PgTx $ do
  conn <- ask
  liftIO $ action conn

-- | Run a query with parameters.
pgQuery :: (PG.ToRow q, PG.FromRow r) => PG.Query -> q -> PgTx [r]
pgQuery sql params = pgTxRaw $ \conn -> PG.query conn sql params

-- | Run a statement with parameters. Returns the number of affected rows.
pgExecute :: PG.ToRow q => PG.Query -> q -> PgTx Int
pgExecute sql params = pgTxRaw $ \conn -> fromIntegral <$> PG.execute conn sql params

-- | Run a statement with a @VALUES (?, ...)@ for a list of rows, in batches.
-- Does nothing if there are no rows.
pgExecuteMany :: PG.ToRow q => PG.Query -> [q] -> PgTx ()
pgExecuteMany _ [] = return ()
pgExecuteMany sql rows = do
    pgTxRaw $ \conn -> void $ PG.executeMany conn sql batch
    pgExecuteMany sql rest
  where
    (batch, rest) = splitAt 1000 rows

-- | Run an action for each row of a query, without having all rows in memory
-- at once. This uses a cursor, so it has to be in a transaction.
pgForEach :: (PG.ToRow q, PG.FromRow r) => PG.Query -> q -> (r -> IO ()) -> PgTx ()
pgForEach sql params action = pgTxRaw $ \conn ->
  PG.foldWithOptions smallBatches conn sql params () (\() row -> action row)

-- | The rows of each batch are in memory that is only freed once the garbage
-- collector finds that nothing uses it. With many large rows in a batch that
-- takes until a major collection, by which time there can be a lot of them.
-- A small batch is already dead at the next minor one.
smallBatches :: PG.FoldOptions
smallBatches = PG.defaultFoldOptions { PG.fetchQuantity = PG.Fixed 16 }

-- | Like 'pgQuery', but for large results. PostgreSQL's client library would
-- otherwise have a copy of the whole result in memory, which the process then
-- tends to keep. For small results this is slower. It has to be in a
-- transaction.
pgQueryBatched :: (PG.ToRow q, PG.FromRow r) => PG.Query -> q -> PgTx [r]
pgQueryBatched sql params = pgTxRaw $ \conn ->
  reverse <$> PG.foldWithOptions smallBatches conn sql params [] (\rows row -> return (row : rows))

-- | Statements which modify the Chinook database.
module Chinook.Statements where

import Chinook.Schema
import Data.Int (Int32)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Database.Beam
import Database.Beam.Backend.SQL.BeamExtensions (runInsertReturningList)
import Database.Beam.Sqlite (SqliteM)

addCustomers :: [Customer] -> SqliteM ()
addCustomers = runInsert . insert (customer chinookDb) . insertValues

addTracks :: [Track] -> SqliteM ()
addTracks = runInsert . insert (track chinookDb) . insertValues

addInvoice :: Int32 -> CustomerId -> Address -> [(TrackId, Scientific, Int32)] -> SqliteM ()
addInvoice newInvoiceId customerKey billingAddress items = do
  runInsert $
    insert (invoice chinookDb) $
      insertExpressions
        [ Invoice
            (val_ newInvoiceId)
            (val_ customerKey)
            currentTimestamp_
            (val_ billingAddress)
            (val_ (sum [price * fromIntegral quantity | (_, price, quantity) <- items]))
        ]
  runInsert $
    insert (invoiceLine chinookDb) $
      insertExpressions
        [ InvoiceLine
            default_
            (val_ (InvoiceId newInvoiceId))
            (val_ trackKey)
            (val_ price)
            (val_ quantity)
        | (trackKey, price, quantity) <- items
        ]

addPlaylist :: Text -> SqliteM [Playlist]
addPlaylist name =
  runInsertReturningList $
    insert (playlist chinookDb) $
      insertExpressions [Playlist default_ (just_ (val_ name))]

copyPlaylist :: PlaylistId -> PlaylistId -> SqliteM ()
copyPlaylist from to =
  runInsert $
    insert (playlistTrack chinookDb) $
      insertFrom $ do
        entry <- all_ (playlistTrack chinookDb)
        guard_ (playlistTrackPlaylistId entry ==. val_ from)
        pure entry {playlistTrackPlaylistId = val_ to}

saveCustomer :: Customer -> SqliteM ()
saveCustomer = runUpdate . save (customer chinookDb)

moveCustomer :: CustomerId -> Address -> SqliteM ()
moveCustomer customerKey newAddress =
  runUpdate $
    update
      (customer chinookDb)
      (\c -> customerAddress c <-. val_ newAddress)
      (\c -> pk c ==. val_ customerKey)

raisePrices :: GenreId -> Scientific -> SqliteM ()
raisePrices (GenreId genreKey) factor =
  runUpdate $
    update
      (track chinookDb)
      (\t -> trackUnitPrice t <-. current_ (trackUnitPrice t) * val_ factor)
      (\t -> trackGenreId t ==. just_ (GenreId (val_ genreKey)))

deleteInvoice :: InvoiceId -> SqliteM ()
deleteInvoice invoiceKey = do
  runDelete $
    delete (invoiceLine chinookDb) (\l -> invoiceLineInvoice l ==. val_ invoiceKey)
  runDelete $
    delete (invoice chinookDb) (\i -> pk i ==. val_ invoiceKey)

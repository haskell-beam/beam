{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | The kind of queries found in an application, on the Chinook database.
module Chinook.Queries where

import Chinook.Schema
import Data.Int (Int32)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Database.Beam
import Database.Beam.Sqlite (Sqlite, SqliteM)

customerById :: Int32 -> SqliteM (Maybe Customer)
customerById = runSelectReturningOne . lookup_ (customer chinookDb) . CustomerId

customersFrom :: Text -> SqliteM [Customer]
customersFrom country =
  runSelectReturningList $
    select $
      orderBy_ (\c -> (asc_ (customerLastName c), asc_ (customerFirstName c))) $
        filter_
          (\c -> addressCountry (customerAddress c) ==. just_ (val_ country))
          (all_ (customer chinookDb))

searchTracks :: Text -> Integer -> Integer -> SqliteM [(Track, Maybe Album, Maybe Genre)]
searchTracks pattern_ pageSize page =
  runSelectReturningList $
    select $
      limit_ pageSize $
        offset_ (page * pageSize) $
          orderBy_ (\(t, _, _) -> asc_ (trackName t)) $ do
            t <- all_ (track chinookDb)
            guard_ (trackName t `like_` val_ pattern_)
            a <- leftJoin_ (all_ (album chinookDb)) (\a -> trackAlbumId t ==. just_ (pk a))
            g <- leftJoin_ (all_ (genre chinookDb)) (\g -> trackGenreId t ==. just_ (pk g))
            pure (t, a, g)

invoiceDetails :: InvoiceId -> SqliteM [(Invoice, Customer, InvoiceLine, Track, Artist)]
invoiceDetails invoiceKey =
  runSelectReturningList $
    select $ do
      i <- filter_ (\i -> pk i ==. val_ invoiceKey) (all_ (invoice chinookDb))
      c <- related_ (customer chinookDb) (invoiceCustomer i)
      l <- oneToMany_ (invoiceLine chinookDb) invoiceLineInvoice i
      t <- related_ (track chinookDb) (invoiceLineTrack l)
      al <- join_ (album chinookDb) (\al -> trackAlbumId t ==. just_ (pk al))
      ar <- related_ (artist chinookDb) (albumArtist al)
      pure (i, c, l, t, ar)

playlistTracks :: Text -> SqliteM [(Playlist, Track)]
playlistTracks name =
  runSelectReturningList $
    select $
      manyToMany_
        (playlistTrack chinookDb)
        playlistTrackPlaylistId
        playlistTrackTrackId
        ( filter_
            (\p -> playlistName p ==. just_ (val_ name))
            (all_ (playlist chinookDb))
        )
        (all_ (track chinookDb))

employeesWithManagers :: SqliteM [(Employee, Maybe Employee)]
employeesWithManagers =
  runSelectReturningList $
    select $ do
      e <- all_ (employee chinookDb)
      m <-
        leftJoin_
          (all_ (employee chinookDb))
          (\m -> employeeReportsTo e ==. just_ (pk m))
      pure (e, m)

genreSummaries :: SqliteM [(Genre, Int32, Int32)]
genreSummaries =
  runSelectReturningList $
    select $
      filter_ (\(_, trackCount, _) -> trackCount >=. 10) $
        aggregate_
          ( \(g, t) ->
              ( group_ g
              , as_ @Int32 (count_ (trackId t))
              , fromMaybe_ 0 (sum_ (trackMilliseconds t)) `div_` 1000
              )
          )
          $ do
            g <- all_ (genre chinookDb)
            t <- join_ (track chinookDb) (\t -> trackGenreId t ==. just_ (pk g))
            pure (g, t)

bestCustomers :: SqliteM [(Customer, Maybe Scientific)]
bestCustomers =
  runSelectReturningList $
    select $
      limit_ 10 $
        orderBy_ (desc_ . snd) $ do
          (customerKey, total) <-
            aggregate_ (\i -> (group_ (invoiceCustomer i), sum_ (invoiceTotal i))) $
              all_ (invoice chinookDb)
          c <- related_ (customer chinookDb) customerKey
          pure (c, total)

invoiceSizes :: SqliteM [(Text, Int32, Maybe Scientific)]
invoiceSizes =
  runSelectReturningList $
    select $
      aggregate_ (\(size, total) -> (group_ size, as_ @Int32 countAll_, avg_ total)) $ do
        i <- all_ (invoice chinookDb)
        let size =
              if_
                [ (invoiceTotal i >. 10) `then_` as_ @Text "large"
                , (invoiceTotal i >. 5) `then_` "medium"
                ]
                (else_ "small")
        pure (size, invoiceTotal i)

tracksNeverSold :: SqliteM [Track]
tracksNeverSold =
  runSelectReturningList $
    select $
      filter_
        ( \t ->
            not_ $
              exists_ $
                filter_ (\l -> invoiceLineTrack l ==. pk t) $
                  all_ (invoiceLine chinookDb)
        )
        (all_ (track chinookDb))

people :: SqliteM [(Text, Text)]
people =
  runSelectReturningList $
    select $
      union_
        ((\c -> (customerFirstName c, customerLastName c)) <$> all_ (customer chinookDb))
        ((\e -> (employeeFirstName e, employeeLastName e)) <$> all_ (employee chinookDb))

salesByEmployee :: SqliteM [(Text, Maybe Scientific)]
salesByEmployee =
  runSelectReturningList $
    select $
      aggregate_ (\(e, total) -> (group_ (employeeEmailOrName e), sum_ (fromMaybe_ 0 total))) $ do
        (customerKey, total) <-
          subselect_ $
            aggregate_ (\i -> (group_ (invoiceCustomer i), sum_ (invoiceTotal i))) $
              all_ (invoice chinookDb)
        c <- related_ (customer chinookDb) customerKey
        e <- join_ (employee chinookDb) (\e -> customerSupportRep c ==. just_ (pk e))
        pure (e, total)
 where
  employeeEmailOrName :: EmployeeT (QExpr Sqlite s) -> QExpr Sqlite s Text
  employeeEmailOrName e = fromMaybe_ (employeeLastName e) (employeeEmail e)

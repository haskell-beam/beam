{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | The Chinook database schema, both derived and as a hand-written migration.
module Chinook.Migration where

import Chinook.Schema
import Data.Int (Int32)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Database.Beam
import Database.Beam.Migrate
import Database.Beam.Sqlite (Sqlite)

derivedDb :: CheckedDatabaseSettings Sqlite ChinookDb
derivedDb =
  defaultMigratableDbSettings @Sqlite
    `withDbModification` dbModification
      { -- The default name would be "track", which is taken
        playlistTrack = renameCheckedEntity (const "playlist_track")
      }

checkedDb :: CheckedDatabaseSettings Sqlite ChinookDb
checkedDb = evaluateDatabase migrationSteps

migrationSteps :: MigrationSteps Sqlite () (CheckedDatabaseSettings Sqlite ChinookDb)
migrationSteps = migrationStep "Create the Chinook tables" (const createTables)

createTables :: Migration Sqlite (CheckedDatabaseSettings Sqlite ChinookDb)
createTables =
  ChinookDb
    <$> createTable
      "Album"
      ( Album
          (key "AlbumId")
          (field "Title" (varchar (Just 160)) notNull)
          (ArtistId (key "ArtistId"))
      )
    <*> createTable
      "Artist"
      (Artist (key "ArtistId") (field "Name" (varchar (Just 120)) notNull))
    <*> createTable
      "Customer"
      ( Customer
          (key "CustomerId")
          (field "FirstName" (varchar (Just 40)) notNull)
          (field "LastName" (varchar (Just 20)) notNull)
          (optional "Company" 80)
          (addressFields "")
          (optional "Phone" 24)
          (optional "Fax" 24)
          (field "Email" (varchar (Just 60)) notNull unique)
          (EmployeeId (optionalKey "SupportRepId"))
      )
    <*> createTable
      "Employee"
      ( Employee
          (key "EmployeeId")
          (field "LastName" (varchar (Just 20)) notNull)
          (field "FirstName" (varchar (Just 20)) notNull)
          (optional "Title" 30)
          (EmployeeId (optionalKey "ReportsTo"))
          (field "BirthDate" (maybeType timestamp))
          (field "HireDate" (maybeType timestamp))
          (addressFields "")
          (optional "Phone" 24)
          (optional "Fax" 24)
          (optional "Email" 60)
      )
    <*> createTable
      "Genre"
      (Genre (key "GenreId") (field "Name" (varchar (Just 120)) notNull))
    <*> createTable
      "Invoice"
      ( Invoice
          (key "InvoiceId")
          (CustomerId (key "CustomerId"))
          (field "InvoiceDate" timestamp (defaultTo_ currentTimestamp_) notNull)
          (addressFields "Billing")
          (price "Total")
      )
    <*> createTable
      "InvoiceLine"
      ( InvoiceLine
          (key "InvoiceLineId")
          (InvoiceId (key "InvoiceId"))
          (TrackId (key "TrackId"))
          (price "UnitPrice")
          (field "Quantity" int notNull)
      )
    <*> createTable
      "MediaType"
      (MediaType (key "MediaTypeId") (optional "Name" 120))
    <*> createTable
      "Playlist"
      (Playlist (key "PlaylistId") (optional "Name" 120))
    <*> createTable
      "PlaylistTrack"
      (PlaylistTrack (PlaylistId (key "PlaylistId")) (TrackId (key "TrackId")))
    <*> createTable
      "Track"
      ( Track
          (key "TrackId")
          (field "Name" (varchar (Just 200)) notNull)
          (AlbumId (optionalKey "AlbumId"))
          (MediaTypeId (key "MediaTypeId"))
          (GenreId (optionalKey "GenreId"))
          (optional "Composer" 220)
          (field "Milliseconds" int notNull)
          (field "Bytes" int notNull)
          (price "UnitPrice")
      )
 where
  key :: Text -> TableFieldSchema Sqlite Int32
  key name = field name int notNull

  optionalKey :: Text -> TableFieldSchema Sqlite (Maybe Int32)
  optionalKey name = field name (maybeType int)

  optional :: Text -> Word -> TableFieldSchema Sqlite (Maybe Text)
  optional name size = field name (maybeType (varchar (Just size)))

  price :: Text -> TableFieldSchema Sqlite Scientific
  price name = field name (numeric (Just (10, Just 2))) notNull

  addressFields :: Text -> AddressMixin (TableFieldSchema Sqlite)
  addressFields prefix =
    Address
      (optional (prefix <> "Address") 70)
      (optional (prefix <> "City") 40)
      (optional (prefix <> "State") 40)
      (optional (prefix <> "Country") 40)
      (optional (prefix <> "PostalCode") 10)

{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

{- | The tables of the Chinook example database, which is also the one used in
the documentation.
-}
module Chinook.Schema where

import Data.Int (Int32)
import Data.Scientific (Scientific)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Time (LocalTime)
import Database.Beam

-- * Address

data AddressMixin f = Address
  { address :: Columnar f (Maybe Text)
  , addressCity :: Columnar f (Maybe Text)
  , addressState :: Columnar f (Maybe Text)
  , addressCountry :: Columnar f (Maybe Text)
  , addressPostalCode :: Columnar f (Maybe Text)
  }
  deriving (Generic, Beamable)

type Address = AddressMixin Identity

deriving instance Show Address
deriving instance Eq Address

-- * Artist

data ArtistT f = Artist
  { artistId :: Columnar f Int32
  , artistName :: Columnar f Text
  }
  deriving (Generic, Beamable)

type Artist = ArtistT Identity

deriving instance Show Artist
deriving instance Eq Artist

instance Table ArtistT where
  data PrimaryKey ArtistT f = ArtistId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = ArtistId . artistId

type ArtistId = PrimaryKey ArtistT Identity

deriving instance Show ArtistId
deriving instance Eq ArtistId

-- * Album

data AlbumT f = Album
  { albumId :: Columnar f Int32
  , albumTitle :: Columnar f Text
  , albumArtist :: PrimaryKey ArtistT f
  }
  deriving (Generic, Beamable)

type Album = AlbumT Identity

deriving instance Show Album
deriving instance Eq Album

instance Table AlbumT where
  data PrimaryKey AlbumT f = AlbumId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = AlbumId . albumId

type AlbumId = PrimaryKey AlbumT Identity

deriving instance Show AlbumId
deriving instance Eq AlbumId
deriving instance Show (PrimaryKey AlbumT (Nullable Identity))
deriving instance Eq (PrimaryKey AlbumT (Nullable Identity))

-- * Employee

data EmployeeT f = Employee
  { employeeId :: Columnar f Int32
  , employeeLastName :: Columnar f Text
  , employeeFirstName :: Columnar f Text
  , employeeTitle :: Columnar f (Maybe Text)
  , employeeReportsTo :: PrimaryKey EmployeeT (Nullable f)
  , employeeBirthDate :: Columnar f (Maybe LocalTime)
  , employeeHireDate :: Columnar f (Maybe LocalTime)
  , employeeAddress :: AddressMixin f
  , employeePhone :: Columnar f (Maybe Text)
  , employeeFax :: Columnar f (Maybe Text)
  , employeeEmail :: Columnar f (Maybe Text)
  }
  deriving (Generic, Beamable)

type Employee = EmployeeT Identity

deriving instance Show Employee
deriving instance Eq Employee

instance Table EmployeeT where
  data PrimaryKey EmployeeT f = EmployeeId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = EmployeeId . employeeId

type EmployeeId = PrimaryKey EmployeeT Identity

deriving instance Show EmployeeId
deriving instance Eq EmployeeId
deriving instance Show (PrimaryKey EmployeeT (Nullable Identity))
deriving instance Eq (PrimaryKey EmployeeT (Nullable Identity))

-- * Customer

data CustomerT f = Customer
  { customerId :: Columnar f Int32
  , customerFirstName :: Columnar f Text
  , customerLastName :: Columnar f Text
  , customerCompany :: Columnar f (Maybe Text)
  , customerAddress :: AddressMixin f
  , customerPhone :: Columnar f (Maybe Text)
  , customerFax :: Columnar f (Maybe Text)
  , customerEmail :: Columnar f Text
  , customerSupportRep :: PrimaryKey EmployeeT (Nullable f)
  }
  deriving (Generic, Beamable)

type Customer = CustomerT Identity

deriving instance Show Customer
deriving instance Eq Customer

instance Table CustomerT where
  data PrimaryKey CustomerT f = CustomerId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = CustomerId . customerId

type CustomerId = PrimaryKey CustomerT Identity

deriving instance Show CustomerId
deriving instance Eq CustomerId

-- * Genre

data GenreT f = Genre
  { genreId :: Columnar f Int32
  , genreName :: Columnar f Text
  }
  deriving (Generic, Beamable)

type Genre = GenreT Identity

deriving instance Show Genre
deriving instance Eq Genre

instance Table GenreT where
  data PrimaryKey GenreT f = GenreId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = GenreId . genreId

type GenreId = PrimaryKey GenreT Identity

deriving instance Show GenreId
deriving instance Eq GenreId
deriving instance Show (PrimaryKey GenreT (Nullable Identity))
deriving instance Eq (PrimaryKey GenreT (Nullable Identity))

-- * Invoice

data InvoiceT f = Invoice
  { invoiceId :: Columnar f Int32
  , invoiceCustomer :: PrimaryKey CustomerT f
  , invoiceDate :: Columnar f LocalTime
  , invoiceBillingAddress :: AddressMixin f
  , invoiceTotal :: Columnar f Scientific
  }
  deriving (Generic, Beamable)

type Invoice = InvoiceT Identity

deriving instance Show Invoice
deriving instance Eq Invoice

instance Table InvoiceT where
  data PrimaryKey InvoiceT f = InvoiceId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = InvoiceId . invoiceId

type InvoiceId = PrimaryKey InvoiceT Identity

deriving instance Show InvoiceId
deriving instance Eq InvoiceId

-- * InvoiceLine

data InvoiceLineT f = InvoiceLine
  { invoiceLineId :: Columnar f Int32
  , invoiceLineInvoice :: PrimaryKey InvoiceT f
  , invoiceLineTrack :: PrimaryKey TrackT f
  , invoiceLineUnitPrice :: Columnar f Scientific
  , invoiceLineQuantity :: Columnar f Int32
  }
  deriving (Generic, Beamable)

type InvoiceLine = InvoiceLineT Identity

deriving instance Show InvoiceLine
deriving instance Eq InvoiceLine

instance Table InvoiceLineT where
  data PrimaryKey InvoiceLineT f = InvoiceLineId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = InvoiceLineId . invoiceLineId

type InvoiceLineId = PrimaryKey InvoiceLineT Identity

deriving instance Show InvoiceLineId
deriving instance Eq InvoiceLineId

-- * MediaType

data MediaTypeT f = MediaType
  { mediaTypeId :: Columnar f Int32
  , mediaTypeName :: Columnar f (Maybe Text)
  }
  deriving (Generic, Beamable)

type MediaType = MediaTypeT Identity

deriving instance Show MediaType
deriving instance Eq MediaType

instance Table MediaTypeT where
  data PrimaryKey MediaTypeT f = MediaTypeId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = MediaTypeId . mediaTypeId

type MediaTypeId = PrimaryKey MediaTypeT Identity

deriving instance Show MediaTypeId
deriving instance Eq MediaTypeId

-- * Playlist

data PlaylistT f = Playlist
  { playlistId :: Columnar f Int32
  , playlistName :: Columnar f (Maybe Text)
  }
  deriving (Generic, Beamable)

type Playlist = PlaylistT Identity

deriving instance Show Playlist
deriving instance Eq Playlist

instance Table PlaylistT where
  data PrimaryKey PlaylistT f = PlaylistId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = PlaylistId . playlistId

type PlaylistId = PrimaryKey PlaylistT Identity

deriving instance Show PlaylistId
deriving instance Eq PlaylistId

-- * PlaylistTrack

data PlaylistTrackT f = PlaylistTrack
  { playlistTrackPlaylistId :: PrimaryKey PlaylistT f
  , playlistTrackTrackId :: PrimaryKey TrackT f
  }
  deriving (Generic, Beamable)

type PlaylistTrack = PlaylistTrackT Identity

deriving instance Show PlaylistTrack
deriving instance Eq PlaylistTrack

instance Table PlaylistTrackT where
  data PrimaryKey PlaylistTrackT f
    = PlaylistTrackId (PrimaryKey PlaylistT f) (PrimaryKey TrackT f)
    deriving (Generic, Beamable)
  primaryKey = PlaylistTrackId <$> playlistTrackPlaylistId <*> playlistTrackTrackId

type PlaylistTrackId = PrimaryKey PlaylistTrackT Identity

deriving instance Show PlaylistTrackId
deriving instance Eq PlaylistTrackId

-- * Track

data TrackT f = Track
  { trackId :: Columnar f Int32
  , trackName :: Columnar f Text
  , trackAlbumId :: PrimaryKey AlbumT (Nullable f)
  , trackMediaTypeId :: PrimaryKey MediaTypeT f
  , trackGenreId :: PrimaryKey GenreT (Nullable f)
  , trackComposer :: Columnar f (Maybe Text)
  , trackMilliseconds :: Columnar f Int32
  , trackBytes :: Columnar f Int32
  , trackUnitPrice :: Columnar f Scientific
  }
  deriving (Generic, Beamable)

type Track = TrackT Identity

deriving instance Show Track
deriving instance Eq Track

instance Table TrackT where
  data PrimaryKey TrackT f = TrackId (Columnar f Int32)
    deriving (Generic, Beamable)
  primaryKey = TrackId . trackId

type TrackId = PrimaryKey TrackT Identity

deriving instance Show TrackId
deriving instance Eq TrackId

-- * Database

data ChinookDb entity = ChinookDb
  { album :: entity (TableEntity AlbumT)
  , artist :: entity (TableEntity ArtistT)
  , customer :: entity (TableEntity CustomerT)
  , employee :: entity (TableEntity EmployeeT)
  , genre :: entity (TableEntity GenreT)
  , invoice :: entity (TableEntity InvoiceT)
  , invoiceLine :: entity (TableEntity InvoiceLineT)
  , mediaType :: entity (TableEntity MediaTypeT)
  , playlist :: entity (TableEntity PlaylistT)
  , playlistTrack :: entity (TableEntity PlaylistTrackT)
  , track :: entity (TableEntity TrackT)
  }
  deriving (Generic, Database be)

chinookDb :: DatabaseSettings be ChinookDb
chinookDb =
  defaultDbSettings
    `withDbModification` dbModification
      { album =
          setEntityName "Album"
            <> modifyTableFields (Album "AlbumId" "Title" (ArtistId "ArtistId"))
      , artist =
          setEntityName "Artist"
            <> modifyTableFields (Artist "ArtistId" "Name")
      , customer =
          setEntityName "Customer"
            <> modifyTableFields
              ( Customer
                  "CustomerId"
                  "FirstName"
                  "LastName"
                  "Company"
                  (addressFields "")
                  "Phone"
                  "Fax"
                  "Email"
                  (EmployeeId "SupportRepId")
              )
      , employee =
          setEntityName "Employee"
            <> modifyTableFields
              ( Employee
                  "EmployeeId"
                  "LastName"
                  "FirstName"
                  "Title"
                  (EmployeeId "ReportsTo")
                  "BirthDate"
                  "HireDate"
                  (addressFields "")
                  "Phone"
                  "Fax"
                  "Email"
              )
      , genre =
          setEntityName "Genre"
            <> modifyTableFields (Genre "GenreId" "Name")
      , invoice =
          setEntityName "Invoice"
            <> modifyTableFields
              ( Invoice
                  "InvoiceId"
                  (CustomerId "CustomerId")
                  "InvoiceDate"
                  (addressFields "Billing")
                  "Total"
              )
      , invoiceLine =
          setEntityName "InvoiceLine"
            <> modifyTableFields
              ( InvoiceLine
                  "InvoiceLineId"
                  (InvoiceId "InvoiceId")
                  (TrackId "TrackId")
                  "UnitPrice"
                  "Quantity"
              )
      , mediaType =
          setEntityName "MediaType"
            <> modifyTableFields (MediaType "MediaTypeId" "Name")
      , playlist =
          setEntityName "Playlist"
            <> modifyTableFields (Playlist "PlaylistId" "Name")
      , playlistTrack =
          setEntityName "PlaylistTrack"
            <> modifyTableFields
              (PlaylistTrack (PlaylistId "PlaylistId") (TrackId "TrackId"))
      , track =
          setEntityName "Track"
            <> modifyTableFields
              ( Track
                  "TrackId"
                  "Name"
                  (AlbumId "AlbumId")
                  (MediaTypeId "MediaTypeId")
                  (GenreId "GenreId")
                  "Composer"
                  "Milliseconds"
                  "Bytes"
                  "UnitPrice"
              )
      }
 where
  addressFields prefix =
    Address
      (fromString (prefix <> "Address"))
      (fromString (prefix <> "City"))
      (fromString (prefix <> "State"))
      (fromString (prefix <> "Country"))
      (fromString (prefix <> "PostalCode"))

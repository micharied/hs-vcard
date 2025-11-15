{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}

module Text.VCard (
    -- $doc
    VCard (..),
    ShowVCard (..),
    ReadVCard (..),
    UID (..),
    Kind (..),
    Gender (..),
    Related (..),
    RelatedValue (..),
    RelatedType (..),
    Impp (..),
    Anniversary (..),
    CommonName,
    IndividualNames (..),
    VCardProperty (..),
    AddrType (..),
    TelType (..),
    EmailType (..),
    AgentData (..),
    Data (..),
    Class (..),
    Property (..),
    ParseError (..),
    parsePropertyWithRead,
    parseDeprecated,
    parseIndividualNames,
    parseCommonName,
    parseRawPropertyLine,
    parsePropertyFromRaw,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isAlpha, isDigit, isUpper)
import Data.Foldable (asum)
import Data.Maybe (listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (FormatTime, TimeZone, UTCTime, formatTime, minutesToTimeZone)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Debug.Trace (trace)
import GHC.Generics (Generic)
import Text.Read (readMaybe)

class ShowVCard a where
    showText :: a -> Text

class ReadVCard a where
    readText :: Text -> Maybe a

{- | Calling @show@ on @VCard@ will output a RFC 6350-compliant VCard that
can, for example, be easily saved to a file and imported by any supporting
program.
   | Calling @readText@ on a 'Text' value containing a RFC 6350-compliant VCard,
will parse it into a 'VCard' value or return 'Nothing' if parsing fails.

   Note that not all VCard properties are supported by this module.
-}
data VCard = VCard
    { vcardCommonName :: CommonName
    , vcardIndividualNames :: IndividualNames
    , vcardUID :: Maybe UID
    , vcardKind :: Maybe Kind
    , vcardGender :: Maybe Gender
    , vcardAnniversary :: Maybe Anniversary
    , vcardImpp :: [Impp]
    , vcardRelated :: [Related]
    , vcardProperties :: [VCardProperty]
    }
    deriving (Eq, Show, Generic)

{- | Common name of the represented person. E.g.,

> CommonName "Mr. Michael A. F. Schade"
-}
type CommonName = Text

-- | A unique identifier for the VCard entity.
newtype UID = UID Text
    deriving (Eq, Show, Generic)

-- | Defines the KIND property values supported by RFC 6350.
data Kind = Individual | Org | Group | Location
    deriving (Eq, Show, Generic)

{- | Represents the GENDER property, where the first component is the sex and
the optional second component is a free-form gender identity description.
-}
data Gender = Gender
    { genderSex :: Maybe Text
    , genderIdentity :: Maybe Text
    }
    deriving (Eq, Show, Generic)

-- | Represents one or more IMPP URIs for the VCard entity.
newtype Impp = Impp Text
    deriving (Eq, Show, Generic)

-- | Represents the ANNIVERSARY date or date-time value.
newtype Anniversary = Anniversary UTCTime
    deriving (Eq, Show, Generic)

-- | Describes the TYPE parameter of a RELATED entry.
newtype RelatedType = RelatedType Text
    deriving (Eq, Show, Generic)

-- | Describes the various value kinds that RELATED supports.
data RelatedValue
    = RelatedURI Text
    | RelatedText Text
    deriving (Eq, Show, Generic)

-- | Represents a RELATED property pairing a value with an optional TYPE.
data Related = Related
    { relatedType :: Maybe RelatedType
    , relatedValue :: RelatedValue
    }
    deriving (Eq, Show, Generic)

{- | A breakdown of the vCard entity's name, corresponding, in sequence, to
Family Name, Given Name, Additional Names, Honorific Prefixes, and Honorific
Suffixes. E.g.,

> IndividualNames ["Schade"] ["Michael"] ["Anthony", "Fanetti"] [] ["Esq."]
-}
data IndividualNames = IndividualNames
    { familyName :: [Text]
    , givenName :: [Text]
    , additionalNames :: [Text]
    , honorificPrefixes :: [Text]
    , honorificSuffixes :: [Text]
    }
    deriving (Eq, Show, Generic)

data VCardProperty
    = {- | A list of nicknames belonging to the VCard entity. E.g.,

      > Nickname ["Mike", "Mikey"]
      -}
      Nickname [Text]
    | {- | A photo of the VCard entity. E.g.,

      > Photo (URI "http://accentuate.us/smedia/images/michael.jpg")
      -}
      Photo
        { phtType :: Maybe Text
        -- ^ Registered IANA format
        , phtData :: Data
        }
    | {- | Specifies the birth date of the VCard entity. E.g.,

      > Birthday $ UTCTime (fromGregorian 1991 10 14) (secondsToDiffTime 0)
      -}
      Birthday UTCTime
    | {- | A physical address associated with the vCard entity. E.g.,

      > Address [AddrParcel, AddrPostal] "PO Box 935" "" "" "Fenton" "MO"
      >                                  "63026" "USA"
      -}
      Address
        { addrType :: [AddrType]
        , poBox :: Text
        , extAddress :: Text
        , streetAddress :: Text
        , locality :: Text
        -- ^ City
        , region :: Text
        -- ^ State or Province
        , postalCode :: Text
        , countryName :: Text
        }
    | {- | Formatted text about the delivery address. This is typically similar
      to the information in Address. E.g.,

      > Label  [AddrParcel, AddrPostal]
      >        ["Michael Schade", "PO Box 935", "Fenton, MO 63026"]
      -}
      Label
        { lblType :: [AddrType]
        , label :: [Text]
        -- ^ Will be newline separated
        }
    | {- | A telephone number for the VCard entity, as well as a list of
      properties describing the telephone number. E.g.,

      > Telephone [TelCell, TelPreferred] "+1-555-555-5555"
      -}
      Telephone
        { telType :: [TelType]
        , number :: Text
        }
    | {- | An email address for the VCard entity, including a list of properties
      describing it. E.g.,

      > Email [EmailInternet, EmailPreferred] "hackage@mschade.me"
      -}
      Email
        { emailType :: [EmailType]
        , email :: Text
        }
    | {- | Specifies the mailing agent the vCard entity uses. E.g.,

      > Mailer "MichaelMail 4.2" -- Not a real mailing agent, unfortunately :(
      -}
      Mailer Text
    | {- | Represents the time zone of the vCard entity. E.g.,

      > TZ (hoursToTimeZone (-6))
      -}
      TZ TimeZone
    | {- | Relates to the global positioning of the vCard entity. The value is
      (latitude, longitude) and must be specified as decimal degrees,
      preferably to six decimal places.

      > Geo (37.386013, -122.082932)
      -}
      Geo (Double, Double)
    | {- | The VCard entity's job title or other position. E.g.,

      > Title "Co-Founder"
      -}
      Title Text
    | {- | Specifies the role associated with the title. E.g.,

      > Role "Anything"   -- For the co-founder, or
      > Role "Programmer" -- For someone the title "Research and Development"
      -}
      Role Text
    | {- | An image of the vCard entity's logo. This would typically relate to
      their organization. E.g.,

      > Logo (URI "http://spearheaddev.com/smedia/images/logo-trans.png")
      -}
      Logo
        { lgoType :: Maybe Text
        -- ^ Registered IANA format
        , lgoData :: Data
        }
    | {- | Indicates the vCard of an assistant or area administrator who is
      typically separately addressable. E.g.,

      > Agent (AgentURI "CID:JQPUBLIC.part3.960129T083020.xyzMail@host3.com")

      or

      > Agent (AgentVCard (VCard   [ CommonName "James Q. Helpful"
      >                            , Email [EmailInternet] "j@spearheaddev.com"
      >                            ]))
      -}
      Agent AgentData
    | {- | The organization to which an entity belongs followed by organizational
      unit names. E.g.,

      > Organization ["Spearhead Development, L.L.C.", "Executive"]
      -}
      Organization [Text]
    | {- | General categories to describe the vCard entity. E.g.,

      > Categories ["Internet", "Web Services", "Programmers"]
      -}
      Categories [Text]
    | {- | A general note about the vCard entity. E.g.,

      > Note "Email is the absolute best contact method."
      -}
      Note Text
    | {- | Specifies the identifier of the product that created this vCard. E.g.,

      > ProductId "-//ONLINE DIRECTORY//NONSGML Version 1//EN"

      Please note well that, by RFC 2426 guidelines, \"implementations SHOULD
      use a method such as that specified for Formal Public Identifiers in ISO
      9070 to assure that the text value is unique,\" but this module does not
      support that.
      -}
      ProductId Text
    | {- | Distinguishes the current revision from other renditions. E.g.,

      > Revision $ UTCTime (fromGregorian 2011 04 16) (secondsToDiffTime 0)
      -}
      Revision UTCTime
    | {- | Provides a locale- or national-language-specific formatting of the
      formatted name based on the vCard entity's family or given name. E.g.,

      > SortString "Schade"
      -}
      SortString Text
    | {- | Specifies information in a digital sound format to annotate some
      aspect of the vCard. This is typically for the proper pronunciation of the
      vCard entity's name. E.g.,

      > Sound  "BASIC"
      >        (URI "CID:JOHNQPUBLIC.part8.19960229T080000.xyzMail@host1.com")
      -}
      Sound
        { sndType :: Maybe Text
        -- ^ Registered IANA format
        , sndData :: Data
        }
    | {- | A website associated with the vCard entity. E.g.,

      > URL "http://spearheaddev.com/"
      -}
      URL Text
    | {- | Describes the general intention of the vCard owner as to how
      accessible the included information should be. E.g.,

      > Class ClassConfidential
      -}
      Class Class
    | {- | Specifies a public key or authentication certificate associated with
      the vCard entity. E.g.,

      > Key "x509" (Binary "dGhpcyBjb3VsZCBiZSAKbXkgY2VydGlmaWNhdGUK")
      -}
      Key
        { keyType :: Maybe Text
        -- ^ Registered IANA format
        , keyData :: Data
        }
    deriving (Eq, Show, Generic)

-- | Represents the various types or properties of an address.
data AddrType
    = AddrDomestic
    | AddrInternational
    | AddrPostal
    | AddrParcel
    | AddrHome
    | AddrWork
    | AddrPreferred
    deriving (Eq, Show, Generic)

-- | Represents the various types or properties of a telephone number.
data TelType
    = TelHome
    | TelMessage
    | TelWork
    | TelVoice
    | TelFax
    | TelCell
    | TelVideo
    | TelPager
    | TelBBS
    | TelModem
    | TelCar
    | TelISDN
    | TelPCS
    | TelPreferred
    deriving (Eq, Show, Generic)

-- | Represents the various types or properties of an email address.
data EmailType = EmailInternet | EmailX400 | EmailPreferred
    deriving (Eq, Show, Generic)

{- | Represents the data associated with a vCard's Agent. This could be a URI
to such a vCard or the embedded contents of the vCard itself.
-}
data AgentData = AgentURI Text | AgentVCard VCard
    deriving (Eq, Show, Generic)

-- | Represents the various types of data that can be included in a vCard.
data Data = URI Text | Binary Text
    deriving (Eq, Show, Generic)

-- | Classifies the vCard's intended access level.
data Class = ClassPublic | ClassPrivate | ClassConfidential
    deriving (Eq, Show, Generic)

-- Show/Render VCard

instance ShowVCard VCard where
    showText
        VCard
            { vcardCommonName = fn
            , vcardIndividualNames = ns
            , vcardUID = uid
            , vcardKind = kind
            , vcardGender = gender
            , vcardAnniversary = anniversary
            , vcardImpp = impps
            , vcardRelated = relateds
            , vcardProperties = vps
            } =
            let headerLines =
                    [ "FN:" <> escapeText fn
                    , showText ns
                    ]
                specialLines =
                    concat
                        [ maybeToList (showUIDLine <$> uid)
                        , maybeToList (showKindLine <$> kind)
                        , maybeToList (gender >>= showGenderLine)
                        , maybeToList (showAnniversaryLine <$> anniversary)
                        , map showImppLine impps
                        , map showRelatedLine relateds
                        ]
                bodyLines = headerLines ++ specialLines ++ map showText vps
             in T.intercalate
                    "\n"
                    [ "BEGIN:vCard"
                    , "VERSION:4.0"
                    , T.intercalate "\n" bodyLines
                    , "END:vCard"
                    ]

showUIDLine :: UID -> Text
showUIDLine (UID value) = "UID:" <> escapeText value

showKindLine :: Kind -> Text
showKindLine k = "KIND:" <> showText k

showGenderLine :: Gender -> Maybe Text
showGenderLine (Gender sex identity)
    | hasContent = Just ("GENDER:" <> sexPart <> identitySuffix)
    | otherwise = Nothing
  where
    hasContent = maybe False (const True) sex || maybe False (const True) identity
    sexPart = maybe "" escapeText sex
    identitySuffix = maybe "" ((";" <>) . escapeText) identity

showAnniversaryLine :: Anniversary -> Text
showAnniversaryLine (Anniversary time) = "ANNIVERSARY:" <> fmtTime "%Y-%m-%d" time

showImppLine :: Impp -> Text
showImppLine (Impp value) = "IMPP:" <> escapeText value

showRelatedLine :: Related -> Text
showRelatedLine (Related mType value) =
    "RELATED" <> typeSuffix <> ":" <> showRelatedValue value
  where
    typeSuffix = maybe "" ((";TYPE=" <>) . escapeText . relatedTypeText) mType

relatedTypeText :: RelatedType -> Text
relatedTypeText (RelatedType value) = value

showRelatedValue :: RelatedValue -> Text
showRelatedValue (RelatedURI value) = escapeText value
showRelatedValue (RelatedText value) = escapeText value

instance ShowVCard IndividualNames where
    showText (IndividualNames fn gn an hp hs) =
        "N:" <> T.intercalate ";" (map (escapeText . T.intercalate ",") [fn, gn, an, hp, hs])

instance ShowVCard VCardProperty where
    showText (Nickname nn) = "NICKNAME:" <> T.intercalate "," (map (escapeText) nn)
    showText (Photo t d) = "PHOTO" <> showMaybeTypeText t <> showText d
    showText (Birthday bd) = "BDAY:" <> fmtTime "%Y-%m-%d" bd
    showText (Address ts po e s l r ps c) =
        "ADR" <> showTypesText (map showText ts) <> ":" <> T.intercalate ";" (map (escapeText) [po, e, s, l, r, ps, c])
    showText (Label ts l) =
        "LABEL" <> showTypesText (map showText ts) <> ":" <> T.intercalate "\n" (map (escapeText) l)
    showText (Telephone ts n) =
        "TEL" <> showTypesText (map showText ts) <> ":" <> escapeText (n)
    showText (Email ts e) =
        "EMAIL" <> showTypesText (map showText ts) <> ":" <> escapeText (e)
    showText (Mailer m) = "MAILER:" <> escapeText (m)
    showText (TZ time) =
        let (h, m) = splitAt 3 (show time)
         in "TZ:" <> (T.pack h <> ":" <> T.pack m)
    showText (Geo (lat, lon)) = "GEO:" <> T.intercalate ";" (map (T.pack . show) [lat, lon])
    showText (Title t) = "TITLE:" <> escapeText (t)
    showText (Role r) = "ROLE:" <> escapeText (r)
    showText (Logo t d) = "LOGO" <> showMaybeTypeText t <> showText d
    showText (Agent a) = "AGENT:" <> escapeText (showText a)
    showText (Organization os) = "ORG:" <> T.intercalate ";" (map (escapeText) os)
    showText (Categories cs) = "CATEGORIES:" <> T.intercalate "," (map (escapeText) cs)
    showText (Note n) = "NOTE:" <> escapeText (n)
    showText (ProductId pid) = "PRODID:" <> escapeText (pid)
    showText (Revision r) = "REV:" <> fmtTime "%Y-%m-%d" r
    showText (SortString s) = "SORT-STRING:" <> escapeText (s)
    showText (Sound t s) = "SOUND" <> showMaybeTypeText t <> showText s
    showText (URL u) = "URL:" <> escapeText (u)
    showText (Class c) = "CLASS:" <> showText c
    showText (Key t k) = "KEY" <> showMaybeTypeText t <> showText k

instance ShowVCard AddrType where
    showText AddrDomestic = "DOM"
    showText AddrInternational = "INTL"
    showText AddrPostal = "POSTAL"
    showText AddrParcel = "PARCEL"
    showText AddrHome = "HOME"
    showText AddrWork = "WORK"
    showText AddrPreferred = "PREF"

instance ShowVCard TelType where
    showText TelHome = "HOME"
    showText TelMessage = "MSG"
    showText TelWork = "WORK"
    showText TelVoice = "VOICE"
    showText TelFax = "FAX"
    showText TelCell = "CELL"
    showText TelVideo = "VIDEO"
    showText TelPager = "PAGER"
    showText TelBBS = "BBS"
    showText TelModem = "MODEM"
    showText TelCar = "CAR"
    showText TelISDN = "ISDN"
    showText TelPCS = "PCS"
    showText TelPreferred = "PREF"

instance ShowVCard EmailType where
    showText EmailInternet = "INTERNET"
    showText EmailX400 = "X400"
    showText EmailPreferred = "PREF"

instance ShowVCard AgentData where
    showText (AgentURI u) = "VALUE=uri:" <> escapeText (u)
    showText (AgentVCard v) = escapeText (showText v)

instance ShowVCard Data where
    showText (URI u) = "VALUE=uri:" <> escapeText (u)
    showText (Binary b) = "ENCODING=b:" <> b

instance ShowVCard Class where
    showText ClassPublic = "PUBLIC"
    showText ClassPrivate = "PRIVATE"
    showText ClassConfidential = "CONFIDENTIAL"

showMaybeTypeText :: Maybe Text -> Text
showMaybeTypeText Nothing = ";"
showMaybeTypeText (Just t) = ";TYPE=" <> escapeText (t) <> ";"

showTypesText :: [Text] -> Text
showTypesText [] = ""
showTypesText ts = ";TYPE=" <> T.intercalate "," ts

fmtTime :: (FormatTime t) => Text -> t -> Text
fmtTime fmt t = T.pack (formatTime defaultTimeLocale (T.unpack fmt) t)

escapeText :: Text -> Text
escapeText = T.concatMap escapeChar
  where
    escapeChar ',' = "\\,"
    escapeChar ';' = "\\;"
    escapeChar c = T.singleton c

-- ------------------
-- Read/Parse VCard
-- ------------------

data ParseError
    = UnknownEnumValue Text Text
    deriving (Eq, Show)

data Property = Property
    { propertyName :: Text
    , propertyValue :: Text
    }
    deriving (Eq, Show)

parsePropertyWithRead ::
    (ReadVCard a) =>
    Text ->
    (VCard -> a -> VCard) ->
    Property ->
    VCard ->
    Either ParseError VCard
parsePropertyWithRead fieldName setter prop vc =
    case readText (propertyValue prop) of
        Just value -> Right (setter vc value)
        Nothing -> Left (UnknownEnumValue fieldName (propertyValue prop))

parseDeprecated :: Property -> VCard -> Either ParseError VCard
parseDeprecated _ = Right

parseVCard :: T.Text -> Maybe VCard
parseVCard raw =
    case combinePropertyLines (T.lines raw) of
        ("BEGIN:vCard" : versionLine : fnLine : nLine : rest) ->
            parseVCardBody versionLine fnLine nLine rest
        _ -> Nothing

parseVCardBody :: T.Text -> T.Text -> T.Text -> [T.Text] -> Maybe VCard
parseVCardBody versionLine fnLine nLine rest = do
    _ <- parseVersionLine versionLine
    fn <- parseCommonName fnLine
    names <- parseIndividualNames nLine
    let (propertyLines, remaining) = break (== "END:vCard") rest
    guard (not (null remaining))
    let nonEmptyLines = filter (not . T.null) propertyLines
        rawProperties = foldr collectRaw [] nonEmptyLines
        collectRaw line acc =
            let raw = line
             in case parseRawPropertyLine raw of
                    Just parsed -> parsed : acc
                    Nothing -> trace (T.unpack $ "Unsupported line: " <> raw) acc
        properties = mapMaybe parsePropertyFromRaw rawProperties
        parsedFields = foldl' applyParsedField initialParsedFields rawProperties
    pure
        VCard
            { vcardCommonName = fn
            , vcardIndividualNames = names
            , vcardUID = pfUID parsedFields
            , vcardKind = pfKind parsedFields
            , vcardGender = pfGender parsedFields
            , vcardAnniversary = pfAnniversary parsedFields
            , vcardImpp = reverse (pfImpp parsedFields)
            , vcardRelated = reverse (pfRelated parsedFields)
            , vcardProperties = properties
            }

parseVersionLine :: T.Text -> Maybe ()
parseVersionLine line =
    let prefix = "VERSION:"
     in case T.stripPrefix prefix line of
            Just versionText ->
                case T.strip versionText of
                    "3.0" -> Just ()
                    "4.0" -> Just ()
                    _ -> Nothing
            _ -> Nothing

parseCommonName :: T.Text -> Maybe CommonName
parseCommonName line = T.stripPrefix "FN:" line >>= (Just . unescapeText . T.strip)

parseIndividualNames :: T.Text -> Maybe IndividualNames
parseIndividualNames line = T.stripPrefix "N:" line >>= buildIndividualNames

buildIndividualNames :: Text -> Maybe IndividualNames
buildIndividualNames raw =
    let segments = T.splitOn ";" raw
        converted = map (filter (not . T.null) . T.splitOn "," . unescapeText) segments
     in case converted of
            [fn, gn, an, hp, hs] | length segments == 5 -> Just (IndividualNames fn gn an hp hs)
            _ -> Nothing

type RawProperty = (Text, [(Text, Text)], Text)

parseRawPropertyLine :: Text -> Maybe RawProperty
parseRawPropertyLine raw =
    case splitAtColon raw of
        Just (key, value, hasColon) ->
            let (name, paramsSection) = T.span (/= ';') key
                tokens = parseParamTokens paramsSection
                (valueOverride, remainingTokens) =
                    if not hasColon && T.null value
                        then case tokens of
                            (first : rest)
                                | not (T.any (== '=') first) -> (Just first, rest)
                            _ -> (Nothing, tokens)
                        else (Nothing, tokens)
                finalValue =
                    if T.null value
                        then maybe "" id valueOverride
                        else value
                params = parseParams remainingTokens
             in Just (name, params, finalValue)
        Nothing -> Nothing

parseParamTokens :: Text -> [Text]
parseParamTokens paramsSection =
    case T.stripPrefix ";" paramsSection of
        Just rest -> filter (not . T.null) (T.splitOn ";" rest)
        Nothing -> []

parsePropertyFromRaw :: RawProperty -> Maybe VCardProperty
parsePropertyFromRaw (name, params, value) = parseProperty name params value

data SpecialField
    = FieldUID UID
    | FieldKind Kind
    | FieldGender Gender
    | FieldAnniversary Anniversary
    | FieldImpp Impp
    | FieldRelated Related

data ParsedFields = ParsedFields
    { pfUID :: Maybe UID
    , pfKind :: Maybe Kind
    , pfGender :: Maybe Gender
    , pfAnniversary :: Maybe Anniversary
    , pfImpp :: [Impp]
    , pfRelated :: [Related]
    }

initialParsedFields :: ParsedFields
initialParsedFields = ParsedFields Nothing Nothing Nothing Nothing [] []

applyParsedField :: ParsedFields -> RawProperty -> ParsedFields
applyParsedField parsed rawProperty =
    case parseSpecialField rawProperty of
        Just special -> updateParsedFields parsed special
        Nothing -> parsed

updateParsedFields :: ParsedFields -> SpecialField -> ParsedFields
updateParsedFields pf (FieldUID uid) = pf{pfUID = setFirst (pfUID pf) uid}
updateParsedFields pf (FieldKind k) = pf{pfKind = setFirst (pfKind pf) k}
updateParsedFields pf (FieldGender gender) = pf{pfGender = setFirst (pfGender pf) gender}
updateParsedFields pf (FieldAnniversary anniversary) = pf{pfAnniversary = setFirst (pfAnniversary pf) anniversary}
updateParsedFields pf (FieldImpp impp) = pf{pfImpp = impp : pfImpp pf}
updateParsedFields pf (FieldRelated related) = pf{pfRelated = related : pfRelated pf}

setFirst :: Maybe a -> a -> Maybe a
setFirst Nothing value = Just value
setFirst existing _ = existing

parseSpecialField :: RawProperty -> Maybe SpecialField
parseSpecialField (name, params, value) =
    let normalizedName = T.toUpper name
        sanitized = T.strip (unescapeText value)
     in case normalizedName of
            "UID" ->
                if T.null sanitized
                    then Nothing
                    else Just (FieldUID (UID (sanitized)))
            "KIND" -> do
                guard (not (T.null sanitized))
                kindValue <- (readText (sanitized) :: Maybe Kind)
                pure (FieldKind kindValue)
            "GENDER" -> do
                guard (not (T.null sanitized))
                genderValue <- parseGender (sanitized)
                pure (FieldGender genderValue)
            "ANNIVERSARY" -> do
                guard (not (T.null sanitized))
                timeValue <- parseUTCTime (sanitized)
                pure (FieldAnniversary (Anniversary timeValue))
            "IMPP" ->
                if T.null sanitized
                    then Nothing
                    else Just (FieldImpp (Impp (sanitized)))
            "RELATED" -> do
                guard (not (T.null sanitized))
                relatedValue' <- parseRelatedValue (sanitized)
                let typeParam = lookupParam "TYPE" params
                    parsedTypes = parseTypeList parseRelatedTypeValue typeParam
                    relatedType' = parsedTypes >>= listToMaybe
                 in pure (FieldRelated (Related relatedType' relatedValue'))
            _ -> Nothing

parseRelatedTypeValue :: Text -> Maybe RelatedType
parseRelatedTypeValue raw = readText ((T.strip raw))

parseProperty :: Text -> [(Text, Text)] -> Text -> Maybe VCardProperty
parseProperty name params value =
    let upperName = T.toUpper name
        typeParam = lookupParam "TYPE" params
        valueParam = lookupParam "VALUE" params
        encodingParam = lookupParam "ENCODING" params
        unescapedValue = unescapeText value
        dataValue = parseData valueParam encodingParam value
     in case upperName of
            "NICKNAME" ->
                let items = map unescapeText (splitUnescaped ',' value)
                 in Just (Nickname items)
            "PHOTO" -> parseDataProperty Photo typeParam dataValue
            "BDAY" ->
                Birthday <$> parseDate unescapedValue
            "ADR" -> parseAddress typeParam value
            "LABEL" -> parseLabel typeParam value
            "TEL" -> Telephone <$> parseTypeList parseTelType typeParam <*> pure (unescapeText value)
            "EMAIL" -> Email <$> parseTypeList parseEmailType typeParam <*> pure (unescapeText value)
            "MAILER" -> Just (Mailer (unescapeText value))
            "TZ" -> TZ <$> parseTimeZone value
            "GEO" -> parseGeo value
            "TITLE" -> Just (Title (unescapeText value))
            "ROLE" -> Just (Role (unescapeText value))
            "LOGO" -> parseDataProperty Logo typeParam dataValue
            "AGENT" -> parseAgent unescapedValue
            "ORG" ->
                let entries = map unescapeText (splitUnescaped ';' value)
                    nonEmpty = filter (not . T.null) entries
                 in Just (Organization nonEmpty)
            "CATEGORIES" ->
                let entries = map unescapeText (splitUnescaped ',' value)
                    nonEmpty = filter (not . T.null) entries
                 in Just (Categories nonEmpty)
            "NOTE" -> Just (Note (unescapeText value))
            "PRODID" -> Just (ProductId (unescapeText value))
            "REV" -> Revision <$> parseDate unescapedValue
            "SORT-STRING" -> Just (SortString (unescapeText value))
            "SOUND" -> parseDataProperty Sound typeParam dataValue
            "URL" -> Just (URL (unescapeText value))
            "CLASS" -> Class <$> parseClass (T.toUpper value)
            "KEY" -> parseDataProperty Key typeParam dataValue
            _ -> Nothing

parseDataProperty ::
    (Maybe Text -> Data -> VCardProperty) ->
    Maybe Text ->
    Maybe Data ->
    Maybe VCardProperty
parseDataProperty _ _ Nothing = Nothing
parseDataProperty constructor t (Just d) = Just (constructor t d)

parseAgent :: Text -> Maybe VCardProperty
parseAgent raw =
    case T.stripPrefix "VALUE=uri:" raw of
        Just uri -> Just $ Agent (AgentURI uri)
        Nothing -> Nothing

parseAddress :: Maybe Text -> Text -> Maybe VCardProperty
parseAddress mType raw =
    let components = map unescapeText (splitUnescaped ';' raw ++ repeat "")
        toList = take 7 components
     in case toList of
            [poBox', ext, street, locality', region', postalCode', country] ->
                Address
                    <$> parseTypeList parseAddrType mType
                    <*> pure poBox'
                    <*> pure ext
                    <*> pure street
                    <*> pure locality'
                    <*> pure region'
                    <*> pure postalCode'
                    <*> pure country
            _ -> Nothing

parseLabel :: Maybe Text -> Text -> Maybe VCardProperty
parseLabel typeParam raw = do
    types <- parseTypeList parseAddrType typeParam
    let lines' = splitUnescaped '\n' raw
        content =
            if T.null raw
                then []
                else map unescapeText lines'
    pure (Label types content)

parseTimeZone :: Text -> Maybe TimeZone
parseTimeZone raw =
    let trimmed = T.strip raw
        parseUTCOffset =
            if T.isPrefixOf "UTC" (T.toUpper trimmed)
                then
                    let offsetText = T.drop 3 trimmed
                     in parseSignedOffset offsetText <|> Just (minutesToTimeZone 0)
                else Nothing
     in parseSignedOffset trimmed <|> parseUTCOffset <|> Just (minutesToTimeZone 0)

parseSignedOffset :: Text -> Maybe TimeZone
parseSignedOffset value =
    case T.uncons value of
        Just (signChar, rest)
            | signChar == '+' || signChar == '-' ->
                let sign = if signChar == '+' then 1 else -1
                 in parseDigits sign rest
        _ -> Nothing

parseDigits :: Int -> Text -> Maybe TimeZone
parseDigits sign rest =
    let digits = T.filter isDigit rest
     in if T.null digits
            then Nothing
            else
                let (hourDigits, minuteDigits) =
                        if T.length digits <= 2
                            then (digits, "")
                            else T.splitAt 2 digits
                 in do
                        hours <- readMaybe (T.unpack hourDigits) :: Maybe Int
                        let minutes =
                                if T.null minuteDigits
                                    then 0
                                    else case readMaybe (T.unpack minuteDigits) :: Maybe Int of
                                        Just m -> m
                                        Nothing -> 0
                            totalMinutes = sign * (hours * 60 + minutes)
                         in Just (minutesToTimeZone totalMinutes)

parseGeo :: Text -> Maybe VCardProperty
parseGeo raw =
    case splitUnescaped ';' raw of
        [latStr, lonStr] ->
            case (readMaybe (T.unpack latStr) :: Maybe Double, readMaybe (T.unpack lonStr) :: Maybe Double) of
                (Just lat, Just lon) -> Just (Geo (lat, lon))
                _ -> Nothing
        _ -> Nothing

parseDate :: Text -> Maybe UTCTime
parseDate = parseUTCTime

parseTypeList :: (Text -> Maybe a) -> Maybe Text -> Maybe [a]
parseTypeList _ Nothing = Just []
parseTypeList parser (Just str) =
    mapM (parser . T.strip . unescapeText) (splitUnescaped ',' str)

parseAddrType :: Text -> Maybe AddrType
parseAddrType value =
    case T.toUpper (T.strip value) of
        "DOM" -> Just AddrDomestic
        "INTL" -> Just AddrInternational
        "POSTAL" -> Just AddrPostal
        "PARCEL" -> Just AddrParcel
        "HOME" -> Just AddrHome
        "WORK" -> Just AddrWork
        "PREF" -> Just AddrPreferred
        _ -> Nothing

parseTelType :: Text -> Maybe TelType
parseTelType value =
    case T.toUpper (T.strip value) of
        "HOME" -> Just TelHome
        "MSG" -> Just TelMessage
        "WORK" -> Just TelWork
        "VOICE" -> Just TelVoice
        "FAX" -> Just TelFax
        "CELL" -> Just TelCell
        "VIDEO" -> Just TelVideo
        "PAGER" -> Just TelPager
        "BBS" -> Just TelBBS
        "MODEM" -> Just TelModem
        "CAR" -> Just TelCar
        "ISDN" -> Just TelISDN
        "PCS" -> Just TelPCS
        "PREF" -> Just TelPreferred
        _ -> Nothing

parseEmailType :: Text -> Maybe EmailType
parseEmailType value =
    case T.toUpper (T.strip value) of
        "INTERNET" -> Just EmailInternet
        "X400" -> Just EmailX400
        "PREF" -> Just EmailPreferred
        _ -> Nothing

parseClass :: Text -> Maybe Class
parseClass value =
    case T.toUpper (T.strip value) of
        "PUBLIC" -> Just ClassPublic
        "PRIVATE" -> Just ClassPrivate
        "CONFIDENTIAL" -> Just ClassConfidential
        _ -> Nothing

parseData :: Maybe Text -> Maybe Text -> Text -> Maybe Data
parseData valueParam encodingParam raw =
    let normalizedValue = fmap (T.toLower . T.strip) valueParam
        normalizedEncoding = fmap (T.toLower . T.strip) encodingParam
     in if normalizedEncoding == Just "b"
            then Just (Binary raw)
            else
                if normalizedValue == Just "uri" || (normalizedValue == Nothing && normalizedEncoding == Nothing)
                    then Just $ URI (unescapeText raw)
                    else Nothing

parseParams :: [Text] -> [(Text, Text)]
parseParams tokens = mapMaybe splitParam tokens

splitParam :: Text -> Maybe (Text, Text)
splitParam param =
    case T.break (== '=') param of
        (key, value) ->
            let value' = case T.uncons value of
                    Just ('=', rest) -> rest
                    _ -> value
             in Just (T.toUpper (T.strip key), value')

lookupParam :: Text -> [(Text, Text)] -> Maybe Text
lookupParam key params = lookup (T.toUpper key) params

splitAtColon :: Text -> Maybe (Text, Text, Bool)
splitAtColon str =
    case T.splitOn ":" str of
        [] -> Nothing
        (a : rest) -> Just (a, T.intercalate ":" rest, not (null rest))

combinePropertyLines :: [T.Text] -> [T.Text]
combinePropertyLines = reverse . foldl combine []
  where
    combine [] line = [line]
    combine (current : rest) line
        | isPropertyStart line = line : current : rest
        | otherwise = (current <> "\n" <> line) : rest

isPropertyStart :: T.Text -> Bool
isPropertyStart line =
    case T.breakOn ":" line of
        (prefix, suffix)
            | T.null suffix -> False
            | otherwise ->
                let name = T.takeWhile (/= ';') prefix
                 in not (T.null name) && T.all isPropChar name
  where
    isPropChar c = c == '-' || c == '_' || isUpper c || isDigit c

-- TODO: do we need this or is T.split enough? Check, but dont change the code
splitUnescaped :: Char -> Text -> [Text]
splitUnescaped delim str = go str False T.empty []
  where
    go txt escaped current acc
        | T.null txt = reverse (current : acc)
        | otherwise =
            let (c, rest) = (T.head txt, T.tail txt)
             in case c of
                    '\\' ->
                        if escaped
                            then go rest False (T.snoc current '\\') acc
                            else go rest True current acc
                    _ ->
                        if c == delim && not escaped
                            then go rest False T.empty (current : acc)
                            else go rest False (T.snoc current c) acc

normalize :: Text -> Text
normalize = T.toLower . T.strip

unescapeText :: Text -> Text
unescapeText = T.concatMap unescapeChar
  where
    unescapeChar '\\' = T.empty
    unescapeChar c = T.singleton c

parseRelatedValue :: T.Text -> Maybe RelatedValue
parseRelatedValue raw =
    let txt = T.strip raw
     in if T.null txt
            then Nothing
            else
                let lower = T.toLower txt
                    urnPrefix = "urn:"
                    uuidPrefix = "uuid:"
                    hasUuidPrefix = T.isPrefixOf uuidPrefix lower
                    hasUrnPrefix = T.isPrefixOf urnPrefix lower
                 in if hasUrnPrefix
                        then Just (RelatedURI txt)
                        else
                            if hasUuidPrefix
                                then
                                    let body = T.drop (T.length uuidPrefix) txt
                                        uri = T.append ("urn:uuid:") body
                                     in Just (RelatedURI uri)
                                else
                                    if hasUriScheme txt
                                        then Just (RelatedURI txt)
                                        else Just (RelatedText txt)

hasUriScheme :: T.Text -> Bool
hasUriScheme txt =
    let (scheme, suffix) = T.breakOn ":" txt
        rest = T.drop 1 suffix
     in not (T.null scheme) && not (T.null rest) && T.all isSchemeChar scheme

isSchemeChar :: Char -> Bool
isSchemeChar c = isAlpha c || isDigit c || c == '+' || c == '-' || c == '.'

instance ReadVCard VCard where
    readText = parseVCard

instance ReadVCard Kind where
    readText raw =
        case normalize raw of
            "individual" -> Just Individual
            "person" -> Just Individual
            "org" -> Just Org
            "company" -> Just Org
            "organization" -> Just Org
            "group" -> Just Group
            "location" -> Just Location
            _ -> Nothing

instance ShowVCard Kind where
    showText Individual = "Individual"
    showText Org = "Org"
    showText Group = "Group"
    showText Location = "Location"

instance ReadVCard Gender where
    readText = parseGender

instance ReadVCard RelatedType where
    readText raw = relatedTypeFromNormalized (normalize raw)

relatedTypeFromNormalized :: Text -> Maybe RelatedType
relatedTypeFromNormalized value =
    let toRelated txt = Just (RelatedType (txt))
     in case value of
            "contact" -> toRelated "contact"
            "agent" -> toRelated "contact"
            "co-worker" -> toRelated "co-worker"
            "coworker" -> toRelated "co-worker"
            "manager" -> toRelated "manager"
            "assistant" -> toRelated "assistant"
            _ -> Nothing

instance ReadVCard RelatedValue where
    readText = parseRelatedValue

instance ReadVCard Anniversary where
    readText t = Anniversary <$> parseUTCTime t

parseUTCTime :: T.Text -> Maybe UTCTime
parseUTCTime raw =
    let txt = T.strip raw
        formats =
            [ "%Y-%m-%d"
            , "%Y%m%d"
            , "%Y-%m-%dT%H:%M:%SZ"
            , "%Y%m%dT%H%M%SZ"
            , "%Y-%m-%dT%H:%M:%S"
            , "%Y%m%dT%H%M%S"
            , "%Y-%m-%dT%H:%M:%S%z"
            , "%Y%m%dT%H%M%S%z"
            ]
        parse fmt = parseTimeM True defaultTimeLocale fmt (T.unpack txt) :: Maybe UTCTime
     in asum (map parse formats)

parseGender :: T.Text -> Maybe Gender
parseGender raw =
    let txt = T.strip raw
        parts = T.splitOn ";" txt
        sexPart =
            case fmap T.toLower (safeHead parts) of
                Just "m" -> Just "M"
                Just "male" -> Just "M"
                Just "f" -> Just "F"
                Just "female" -> Just "F"
                Just "o" -> Just "O"
                Just "n" -> Just "N"
                Just "u" -> Just "U"
                Just "" -> Nothing
                _ -> Nothing

        identityPart =
            case parts of
                _ : ident : _ | not (T.null ident) -> Just ident
                _ -> Nothing
        hasContent =
            maybe False (const True) sexPart
                || maybe False (const True) identityPart
     in if hasContent
            then Just (Gender sexPart identityPart)
            else Nothing
  where
    safeHead [] = Nothing
    safeHead (x : _) = Just x

{- $doc

This package implements the RFC 2426 vCard 3.0 spec
(<http://www.ietf.org/rfc/rfc2426.txt>)

Its usage is fairly simple and intuitive. For example, below is how one
would produce a VCard for Frank Dawson, one of the RFC 2426 authors:

> VCard  "Frank Dawson"
>        (IndividualNames ["Dawson"] ["Frank"] [] [] [])
>        [ Organization ["Lotus Development Corporation"]
>        , Address [AddrWork, AddrPostal, AddrParcel] "" ""
>                    "6544 Battleford Drive"
>                    "Raleigh" "NC" "27613-3502" "U.S.A"
>        , Telephone [TelVoice, TelMessage, TelWork] "+1-919-676-9515"
>        , Telephone [TelFax, TelWork] "+1-919-676-9564"
>        , Email [EmailInternet, EmailPreferred] "Frank_Dawson@Lotus.com"
>        , Email [EmailInternet] "fdawson@earthlink.net"
>        , URL "http://home.earthlink.net/~fdawson"
>        ]

Although this package is fairly well documented, even with general
explanations about the various VCard properties, RFC 2426 should be
consulted for the final say on the meaning or application of any of the
VCard properties.
-}

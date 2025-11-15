{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -fconstraint-solver-iterations=10 #-}

module Text.VCardSpec (spec) where

import Data.Text (Text)
import Test.Hspec
import Test.QuickCheck
import Test.QuickCheck.Arbitrary.Generic (genericArbitrary)

import qualified Data.Text as T
import Data.Time (TimeZone, UTCTime (..), fromGregorian, hoursToTimeZone, secondsToDiffTime, timeZoneMinutes, toGregorian)
import Text.VCard

spec :: Spec
spec = do
    describe "unit test" $ do
        it "parses kind correctly" $ do
            readText "individual" `shouldBe` Just Individual
            readText "Individual" `shouldBe` Just Individual
            readText "person" `shouldBe` Just Individual
            readText "org" `shouldBe` Just Org
            readText "company" `shouldBe` Just Org
            readText "unknown" `shouldBe` (Nothing :: Maybe Kind)

        it "parse individual names" $ do
            parseIndividualNames "N:Example;Michael;;;" `shouldBe` Just (IndividualNames ["Example"] ["Michael"] [] [] [])
            parseIndividualNames "N:;;;;" `shouldBe` Just (IndividualNames [] [] [] [] [])
            parseIndividualNames "N:Doe;Jane;;;" `shouldBe` Just (IndividualNames ["Doe"] ["Jane"] [] [] [])
            parseIndividualNames "N:Smith;John;A.;Mr.;Jr." `shouldBe` Just (IndividualNames ["Smith"] ["John"] ["A."] ["Mr."] ["Jr."])

        it "parse common name" $ do
            parseCommonName "FN:Mr. Michael Example" `shouldBe` Just "Mr. Michael Example"
            parseCommonName "FN:John Doe" `shouldBe` Just "John Doe"
            parseCommonName "FN:   Jane Smith   " `shouldBe` Just "Jane Smith"
            parseCommonName "FN:" `shouldBe` Just ""

        it "parse vcard property" $ do
            let parseProperty t = parsePropertyFromRaw =<< parseRawPropertyLine t
                propertyCases =
                    [ ("NICKNAME:Mike,Mikey", Nickname ["Mike", "Mikey"])
                    , ("NICKNAME:Solo", Nickname ["Solo"])
                    , ("PHOTO;TYPE=image/jpeg;VALUE=uri:http://example.com/michael.jpg", Photo (Just "image/jpeg") (URI "http://example.com/michael.jpg"))
                    , ("PHOTO;VALUE=uri:https://example.com/photo.png", Photo Nothing (URI "https://example.com/photo.png"))
                    , ("PHOTO:http://www.example.com/pub/photos/jqpublic.gif", Photo Nothing (URI "http://www.example.com/pub/photos/jqpublic.gif"))
                    , ("BDAY:1988-10-05", Birthday (mkUTCTime 1988 10 5))
                    , ("BDAY:1990-01-02", Birthday (mkUTCTime 1990 1 2))
                    , ("BDAY;19531015T231000Z", Birthday (UTCTime (fromGregorian 1953 10 15) (secondsToDiffTime (23 * 3600 + 10 * 60))))
                    , ("ADR;TYPE=HOME,POSTAL:PO Box 123;Floor 1;123 Main Street;Exampleville;EX;12345;USA", Address [AddrHome, AddrPostal] "PO Box 123" "Floor 1" "123 Main Street" "Exampleville" "EX" "12345" "USA")
                    , ("ADR;TYPE=WORK:;;456 Side St;Elsewhere;State;67890;USA", Address [AddrWork] "" "" "456 Side St" "Elsewhere" "State" "67890" "USA")
                    , ("LABEL:Line1\nLine2", Label [] ["Line1", "Line2"])
                    , ("LABEL:Single", Label [] ["Single"])
                    , ("TEL;TYPE=CELL:+1-555-0100", Telephone [TelCell] "+1-555-0100")
                    , ("TEL:+1-555-0199", Telephone [] "+1-555-0199")
                    , ("EMAIL;TYPE=INTERNET:michael@example.com", Email [EmailInternet] "michael@example.com")
                    , ("EMAIL:mike@example.org", Email [] "mike@example.org")
                    , ("MAILER:MichaelMail 4.2", Mailer "MichaelMail 4.2")
                    , ("MAILER:OtherMailer", Mailer "OtherMailer")
                    , ("TZ:UTC", TZ (hoursToTimeZone 0))
                    , ("TZ:UTC-06", TZ (hoursToTimeZone (-6)))
                    , ("GEO:37.386013;-122.082932", Geo (37.386013, -122.082932))
                    , ("GEO:45.0;-90.0", Geo (45.0, -90.0))
                    , ("TITLE:Chief Visionary Officer", Title "Chief Visionary Officer")
                    , ("TITLE:Engineer", Title "Engineer")
                    , ("ROLE:Leader", Role "Leader")
                    , ("ROLE:Engineer", Role "Engineer")
                    , ("LOGO;TYPE=image/png;VALUE=uri:http://example.com/logo.png", Logo (Just "image/png") (URI "http://example.com/logo.png"))
                    , ("LOGO;ENCODING=b:ZmFrZQ==", Logo Nothing (Binary "ZmFrZQ=="))
                    , ("AGENT:VALUE=uri:mailto:assistant@example.com", Agent (AgentURI "mailto:assistant@example.com"))
                    , ("AGENT:VALUE=uri:impp:buddy@example.com", Agent (AgentURI "impp:buddy@example.com"))
                    , ("ORG:Example Corp;Engineering", Organization ["Example Corp", "Engineering"])
                    , ("ORG:SoloOrg", Organization ["SoloOrg"])
                    , ("CATEGORIES:engineering,software", Categories ["engineering", "software"])
                    , ("CATEGORIES:management", Categories ["management"])
                    , ("NOTE:Email is the best contact method.", Note "Email is the best contact method.")
                    , ("NOTE:Another note", Note "Another note")
                    , ("PRODID:-//ONLINE DIRECTORY//NONSGML Version 1//EN", ProductId "-//ONLINE DIRECTORY//NONSGML Version 1//EN")
                    , ("PRODID:Custom", ProductId "Custom")
                    , ("REV:2024-04-16", Revision (mkUTCTime 2024 4 16))
                    , ("REV:2023-01-01", Revision (mkUTCTime 2023 1 1))
                    , ("SORT-STRING:Example", SortString "Example")
                    , ("SORT-STRING:Other", SortString "Other")
                    , ("SOUND;TYPE=audio/basic;VALUE=uri:http://example.com/sound.wav", Sound (Just "audio/basic") (URI "http://example.com/sound.wav"))
                    , ("SOUND;ENCODING=b:U1RBTkQ=", Sound Nothing (Binary "U1RBTkQ="))
                    , ("URL:https://example.com/", URL "https://example.com/")
                    , ("URL:http://localhost", URL "http://localhost")
                    , ("CLASS:PUBLIC", Class ClassPublic)
                    , ("CLASS:PRIVATE", Class ClassPrivate)
                    , ("KEY;TYPE=x509;VALUE=uri:https://example.com/key.pem", Key (Just "x509") (URI "https://example.com/key.pem"))
                    , ("KEY;ENCODING=b:QUJD", Key Nothing (Binary "QUJD"))
                    ]

            mapM_ (\(raw, expected) -> parseProperty raw `shouldBe` Just expected) propertyCases

        -- TODO: check if this is correct behavior?
        it "parse gender correctly" $ do
            readText "M" `shouldBe` Just (Gender (Just "M") Nothing)
            readText "male" `shouldBe` Just (Gender (Just "M") Nothing)
            readText "F;nonbinary" `shouldBe` Just (Gender (Just "F") (Just "nonbinary"))
            readText ";nonbinary" `shouldBe` Just (Gender Nothing (Just "nonbinary"))
            readText "unknown" `shouldBe` (Nothing :: Maybe Gender)

        it "parses related types for v4 and v3 values" $ do
            readText "contact" `shouldBe` Just (RelatedType (T.pack "contact"))
            readText "agent" `shouldBe` Just (RelatedType (T.pack "contact"))
            readText "co-worker" `shouldBe` Just (RelatedType (T.pack "co-worker"))
            readText "coworker" `shouldBe` Just (RelatedType (T.pack "co-worker"))
            readText "manager" `shouldBe` Just (RelatedType (T.pack "manager"))
            readText "company" `shouldBe` (Nothing :: Maybe RelatedType)

        it "falls back to related URIs/text" $ do
            readText "urn:mailto:foo@example.com" `shouldBe` Just (RelatedURI (T.pack "urn:mailto:foo@example.com"))
            readText "uuid:1234" `shouldBe` Just (RelatedURI (T.pack "urn:uuid:1234"))
            readText "Project Mentor" `shouldBe` Just (RelatedText (T.pack "Project Mentor"))

        it "parse anniversary supports multiple date formats" $ do
            readText "2020-05-03" `shouldBe` Just (Anniversary (mkUTCTime 2020 5 3))
            readText "20200503" `shouldBe` Just (Anniversary (mkUTCTime 2020 5 3))
            readText "2021-12-31T23:59:59Z" `shouldBe` Just (Anniversary (UTCTime (fromGregorian 2021 12 31) (secondsToDiffTime (23 * 3600 + 59 * 60 + 59))))

        describe "parser helper functions" $ do
            it "injects parsed values through parsePropertyWithRead" $ do
                let setter vc value = vc{vcardKind = Just value}
                    prop = Property (T.pack "KIND") (T.pack "company")
                parsePropertyWithRead (T.pack "KIND") setter prop expectedVCardOutputV3
                    `shouldBe` Right (expectedVCardOutputV3{vcardKind = Just Org})

            it "rejects unsupported enum values" $ do
                let setter vc value = vc{vcardKind = Just value}
                    prop = Property (T.pack "KIND") (T.pack "alien")
                parsePropertyWithRead (T.pack "KIND") setter prop expectedVCardOutputV3
                    `shouldBe` Left (UnknownEnumValue (T.pack "KIND") (T.pack "alien"))

            it "drops deprecated fields via parseDeprecated" $ do
                let prop = Property (T.pack "LABEL") (T.pack "ignored")
                parseDeprecated prop expectedVCardOutputV3 `shouldBe` Right expectedVCardOutputV3

    describe "integration test" $ do
        it "parse a version 3 vcard text" $ do
            readText version3VCardString `shouldBe` Just expectedVCardOutputV3
        it "parse a version 4 vcard text" $
            readText version4VCardString `shouldBe` Just sampleVCardV4
        it "renders a vcard" $
            showText sampleVCardV4 `shouldBe` version4VCardString
    describe "property test" $ do
        it "parse should be inverse render" $
            property $
                \v -> (readText . showText) v == Just (v :: (VCard))

sampleVCardV4 :: VCard
sampleVCardV4 =
    VCard
        { vcardCommonName = "Mr. Michael Example"
        , vcardIndividualNames =
            IndividualNames
                ["Example"]
                ["Michael"]
                ["Anthony"]
                ["Mr."]
                ["Esq."]
        , vcardUID = Just (UID ("urn:uuid:4d3ed5e4-93bd-11ee-8c99-0242ac120002"))
        , vcardKind = Just Individual
        , vcardGender = Just (Gender (Just ("M")) (Just ("male")))
        , vcardAnniversary = Just (Anniversary (mkUTCTime 2010 5 1))
        , vcardImpp =
            [ Impp ("impp:skype:michael")
            , Impp ("impp:xmpp:michael@example.com")
            ]
        , vcardRelated =
            [ Related (Just (RelatedType ("assistant"))) (RelatedURI ("mailto:assistant@example.com"))
            , Related Nothing (RelatedText ("Project Mentor"))
            ]
        , vcardProperties =
            [ ProductId "-//ONLINE DIRECTORY//NONSGML Version 1//EN"
            , Nickname ["Mike", "Mikey"]
            , Birthday (mkUTCTime 1988 10 5)
            , Address
                [AddrHome, AddrPostal]
                "PO Box 123"
                ""
                "123 Main Street"
                "Exampleville"
                "EX"
                "12345-6789"
                "USA"
            , Photo (Just "image/jpeg") (URI "http://example.com/michael.jpg")
            , Telephone [TelCell, TelPreferred] "+1-555-555-0123"
            , Telephone [TelWork] "+1-555-555-0199"
            , Email [EmailInternet, EmailPreferred] "michael@example.com"
            , Mailer "MichaelMail 4.2"
            , TZ (hoursToTimeZone (-6))
            , Geo (37.386013, -122.082932)
            , Title "Co-Founder"
            , Role "Chief Visionary Officer"
            , Logo (Just "image/png") (URI "http://example.com/logo.png")
            , Agent (AgentURI "mailto:assistant@example.com")
            , Organization ["Example Corp", "Engineering"]
            , Categories ["engineering", "software"]
            , Note "Email is the absolute best contact method."
            , Revision (mkUTCTime 2024 4 16)
            , SortString "Example"
            , Sound (Just "audio/basic") (URI "http://example.com/sound.wav")
            , URL "https://example.com/"
            , Class ClassPublic
            , Key (Just "x509") (URI "https://example.com/key.pem")
            ]
        }

version4VCardString :: Text
version4VCardString =
    T.intercalate
        "\n"
        [ "BEGIN:vCard"
        , "VERSION:4.0"
        , "FN:Mr. Michael Example"
        , "N:Example;Michael;Anthony;Mr.;Esq."
        , "UID:urn:uuid:4d3ed5e4-93bd-11ee-8c99-0242ac120002"
        , "KIND:Individual"
        , "GENDER:M;male"
        , "ANNIVERSARY:2010-05-01"
        , "IMPP:impp:skype:michael"
        , "IMPP:impp:xmpp:michael@example.com"
        , "RELATED;TYPE=assistant:mailto:assistant@example.com"
        , "RELATED:Project Mentor"
        , "PRODID:-//ONLINE DIRECTORY//NONSGML Version 1//EN"
        , "NICKNAME:Mike,Mikey"
        , "BDAY:1988-10-05"
        , "ADR;TYPE=HOME,POSTAL:PO Box 123;;123 Main Street;Exampleville;EX;12345-6789;USA"
        , "PHOTO;TYPE=image/jpeg;VALUE=uri:http://example.com/michael.jpg"
        , "TEL;TYPE=CELL,PREF:+1-555-555-0123"
        , "TEL;TYPE=WORK:+1-555-555-0199"
        , "EMAIL;TYPE=INTERNET,PREF:michael@example.com"
        , "MAILER:MichaelMail 4.2"
        , "TZ:-06:00"
        , "GEO:37.386013;-122.082932"
        , "TITLE:Co-Founder"
        , "ROLE:Chief Visionary Officer"
        , "LOGO;TYPE=image/png;VALUE=uri:http://example.com/logo.png"
        , "AGENT:VALUE=uri:mailto:assistant@example.com"
        , "ORG:Example Corp;Engineering"
        , "CATEGORIES:engineering,software"
        , "NOTE:Email is the absolute best contact method."
        , "REV:2024-04-16"
        , "SORT-STRING:Example"
        , "SOUND;TYPE=audio/basic;VALUE=uri:http://example.com/sound.wav"
        , "URL:https://example.com/"
        , "CLASS:PUBLIC"
        , "KEY;TYPE=x509;VALUE=uri:https://example.com/key.pem"
        , "END:vCard"
        ]

mkUTCTime :: Integer -> Int -> Int -> UTCTime
mkUTCTime y m d = UTCTime (fromGregorian y m d) (secondsToDiffTime 0)

expectedVCardOutputV3 :: VCard
expectedVCardOutputV3 =
    VCard
        { vcardCommonName = "Mr. Michael Example"
        , vcardIndividualNames = IndividualNames ["Example"] ["Michael"] [] [] []
        , vcardUID = Nothing
        , vcardKind = Nothing
        , vcardGender = Nothing
        , vcardAnniversary = Nothing
        , vcardImpp = []
        , vcardRelated = []
        , vcardProperties = [ProductId "-//ONLINE DIRECTORY//NONSGML Version 1//EN"]
        }

version3VCardString :: Text
version3VCardString =
    T.intercalate
        "\n"
        [ "BEGIN:vCard"
        , "VERSION:3.0"
        , "FN:Mr. Michael Example"
        , "N:Example;Michael;;;"
        , "PRODID:-//ONLINE DIRECTORY//NONSGML Version 1//EN"
        , "END:vCard"
        ]

instance Arbitrary VCard where
    arbitrary =
        VCard
            <$> arbitrary
            <*> arbitrary
            <*> pure Nothing
            <*> pure Nothing
            <*> pure Nothing
            <*> pure Nothing
            <*> pure []
            <*> pure []
            <*> arbitrary
    shrink = genericShrink

instance Arbitrary UID where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary Kind where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary Gender where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary Impp where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary Anniversary where
    arbitrary = Anniversary <$> arbitrary
    shrink = genericShrink

instance Arbitrary RelatedType where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary RelatedValue where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary Related where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary IndividualNames where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary VCardProperty where
    arbitrary = do
        prop <- genericArbitrary
        case prop of
            Nickname [] -> Nickname . pure <$> arbitrary
            _ -> return prop
    shrink = map normalizeNickname . genericShrink
      where
        normalizeNickname (Nickname []) = Nickname [""]
        normalizeNickname other = other

instance Arbitrary AddrType where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary TelType where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary EmailType where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary AgentData where
    arbitrary = AgentURI <$> arbitrary
    shrink = genericShrink

instance Arbitrary Data where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary Class where
    arbitrary = genericArbitrary
    shrink = genericShrink

instance Arbitrary Text where
    arbitrary = T.pack <$> (listOf1 (elements allowedChars) `suchThat` (\s -> length s >= 5))
    shrink text = filter (not . T.null) (T.pack <$> genericShrink (T.unpack text))

instance Arbitrary UTCTime where
    arbitrary = do
        year <- choose (1970, 2030)
        month <- choose (1, 12)
        day <- choose (1, 28) -- to avoid dealing with month length variations
        return $ mkUTCTime year month day
    shrink (UTCTime day _) =
        let (y, m, d) = toGregorian day
         in [mkUTCTime y' m' d' | (y', m', d') <- genericShrink (y, m, d), y' >= 1970, m' >= 1, m' <= 12, d' >= 1, d' <= 28]

instance Arbitrary TimeZone where
    arbitrary = hoursToTimeZone <$> choose (-12, 12)
    shrink tz =
        let hour = timeZoneMinutes tz `div` 60
         in fmap hoursToTimeZone (shrink hour)

allowedChars :: [Char]
allowedChars = ['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "-_."

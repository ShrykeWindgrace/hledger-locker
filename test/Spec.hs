import           Test.Hspec            (describe, hspec, it)
import           Test.Hspec.Megaparsec (shouldFailOn, shouldParse,
                                        shouldSucceedOn)

import           Data.Time.Calendar    (fromGregorian)
import           HLocker               (Locker (Locker), Verb (Close, Open),
                                        parseLocker)
import           Text.Megaparsec       (runParser)

main :: IO ()
main = hspec $ do
    describe "parse locker lines" $ do
        let parser = runParser parseLocker ""
        it "manual testing" $ do
            parser `shouldFailOn` ""
            parser `shouldFailOn` " "
            parser `shouldFailOn` ";close 2021-01-02 accountname"
            parser `shouldFailOn` "#close 2021-01-02 accountname"
            parser `shouldFailOn` "abracadabra"
            parser `shouldFailOn` "abracadabra"
            parser `shouldFailOn` "close accountname"
            parser `shouldFailOn` "close 2021-01-02"
            parser `shouldSucceedOn` "close 2021-01-02 accountname "
            parser `shouldSucceedOn` "Close 2021-1-2 accountname "
            parser "close 2021-01-02 accountname" `shouldParse` Locker Close (fromGregorian 2021 1 2) "accountname"
            parser "close 2021-1-2 accountname" `shouldParse` Locker Close (fromGregorian 2021 1 2) "accountname"
            parser "close 2021-01-02 accountname  ; comment" `shouldParse` Locker Close (fromGregorian 2021 1 2) "accountname"
            parser "close 2021-01-02 accountname  # comment" `shouldParse` Locker Close (fromGregorian 2021 1 2) "accountname"
        it "accepts the date before open or close" $ do
            parser "2024-02-29 open assets:bank:cash" `shouldParse` Locker Open (fromGregorian 2024 2 29) "assets:bank:cash"
            parser "2021/1/2\tClose  equity  ; comment" `shouldParse` Locker Close (fromGregorian 2021 1 2) "equity"
        it "requires a full date, a known verb and an account" $ do
            parser `shouldFailOn` "01/02 open equity"
            parser `shouldFailOn` "22-01-02 close equity"
            parser `shouldFailOn` "yesterday open equity"
            parser `shouldFailOn` "2021-02-29 open equity"
            parser `shouldFailOn` "2021-01-02 balance equity"
            parser `shouldFailOn` "2021-01-02 close"
            parser `shouldFailOn` "2021-01-02open equity"
            parser `shouldFailOn` "2021-01-02 closeequity"
        it "do not accept partial dates" $ do
            parser `shouldFailOn` "close 01/02 account"
            parser `shouldFailOn` "close 02 account"
        it "do not accept smart dates" $
            parser `shouldFailOn` "close yesterday account"
        it "do not accept partial years" $
            parser `shouldFailOn` "close 22-01-02 account"



module DomainSmoke exposing (tests)

import Domain
import Expect
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Domain stub"
        [ test "elm-test can import Domain" <|
            \_ ->
                Expect.equal "Jack U'Strazze Cammeise" Domain.brand
        ]

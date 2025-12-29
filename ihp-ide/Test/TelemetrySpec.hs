{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedStrings #-}
module Test.TelemetrySpec where

import Test.Hspec
import IHP.Prelude
import IHP.Telemetry
import qualified Data.Text as T

tests :: SpecWith ()
tests = do
    describe "IHP.Telemetry" do
        describe "getTelemetryInfo" do
            it "should return URL-safe OS name (no spaces or special characters)" do
                telemetryInfo <- getTelemetryInfo
                let osName = os telemetryInfo
                T.any (== ' ') osName `shouldBe` False
                T.any (== '(') osName `shouldBe` False
                T.any (== ')') osName `shouldBe` False

        describe "toPayload" do
            it "should convert TelemetryInfo to payload format" do
                let info = TelemetryInfo
                        { ihpVersion = "1.4.0"
                        , os = "linux-wsl"
                        , arch = "x86_64"
                        , projectId = "abc123"
                        }
                let payload = toPayload info
                payload `shouldBe`
                    [ ("ihpVersion", "1.4.0")
                    , ("os", "linux-wsl")
                    , ("arch", "x86_64")
                    , ("projectId", "abc123")
                    ]

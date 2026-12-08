module Workspaces.MountsSpec (spec) where

import Data.Either (isLeft)
import System.Directory (canonicalizePath, createDirectoryIfMissing, withCurrentDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Mounts
import Workspaces.Types

spec :: Spec
spec = do
  describe "parseMountSpec" $ do
    it "reads a bare path as read-write" $
      parseMountSpec "src" `shouldBe` Right (MountSpec "src" Nothing ReadWrite)

    it "reads a destination, a mode, or both" $ do
      parseMountSpec "src:code" `shouldBe` Right (MountSpec "src" (Just "code") ReadWrite)
      parseMountSpec "src:ro" `shouldBe` Right (MountSpec "src" Nothing ReadOnly)
      parseMountSpec "src:/opt/code:ro" `shouldBe` Right (MountSpec "src" (Just "/opt/code") ReadOnly)

    it "rejects malformed specs" $
      mapM_
        (\raw -> parseMountSpec raw `shouldSatisfy` isLeft)
        ["", ":dest", "src:", "src:a:b", "src:a:ro:x", "src:../up"]

  describe "mountDestination" $ do
    it "defaults to the source name under /workspace" $
      mountDestination "/home/me/assets" Nothing `shouldBe` "/workspace/assets"

    it "hangs relative destinations from /workspace and keeps absolute ones" $ do
      mountDestination "/x/assets" (Just "game/assets") `shouldBe` "/workspace/game/assets"
      mountDestination "/x/assets" (Just "/opt/assets") `shouldBe` "/opt/assets"

    it "normalises slashes and dots" $
      mountDestination "/x/assets" (Just "./game//assets/") `shouldBe` "/workspace/game/assets"

  describe "resolveMounts" $ do
    it "reports two paths that share a name" $
      inProject $ \_ ->
        resolveMounts ["src/assets", "game/assets"]
          `shouldReturn` Left (MountCollision "src/assets" "game/assets" "/workspace/assets")

    it "accepts them once a destination tells them apart" $
      inProject $ \root -> do
        resolveMounts ["src/assets", "game/assets:game-assets:ro"]
          `shouldReturn` Right
            [ Mount (root </> "src/assets") "/workspace/assets" ReadWrite,
              Mount (root </> "game/assets") "/workspace/game-assets" ReadOnly
            ]

    it "names the current directory after itself" $
      inProject $ \root ->
        withCurrentDirectory (root </> "src") $
          resolveMounts ["."] `shouldReturn` Right [Mount (root </> "src") "/workspace/src" ReadWrite]

    it "rejects a missing path" $
      inProject $ \_ ->
        resolveMounts ["nope"] `shouldReturn` Left (MountSourceMissing "nope")

  describe "mergeMounts" $ do
    let code = Mount "/a/code" "/workspace/code" ReadWrite
        docs = Mount "/a/docs" "/workspace/docs" ReadWrite
        other = Mount "/b/code" "/workspace/code" ReadOnly

    it "appends mounts with free destinations" $
      mergeMounts False [code] [docs] `shouldBe` Right [code, docs]

    it "refuses a taken destination without force" $
      mergeMounts False [code, docs] [other]
        `shouldBe` Left (MountTaken "/workspace/code" "/a/code")

    it "replaces it with force, keeping the rest" $
      mergeMounts True [code, docs] [other] `shouldBe` Right [docs, other]

-- | Directorio temporal con src/assets y game/assets, usado como directorio actual.
inProject :: (FilePath -> IO ()) -> IO ()
inProject action =
  withSystemTempDirectory "ws-mounts" $ \dir -> do
    root <- canonicalizePath dir
    createDirectoryIfMissing True (root </> "src/assets")
    createDirectoryIfMissing True (root </> "game/assets")
    withCurrentDirectory root (action root)

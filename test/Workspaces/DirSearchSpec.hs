module Workspaces.DirSearchSpec (spec) where

import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Workspaces.DirSearch

-- | Un árbol de prueba: dos proyectos, un subdirectorio, un archivo y carpetas ignoradas.
withTree :: (FilePath -> IO a) -> IO a
withTree action = withSystemTempDirectory "ws-dirs" $ \root -> do
  mapM_
    (createDirectoryIfMissing True . (root </>))
    ["p2/sub/deep/deeper", "p1", ".git/objects", "node_modules/left-pad"]
  writeFile (root </> "file.txt") ""
  action root

spec :: Spec
spec = do
  describe "isPathQuery" $
    it "is true for absolute and home paths only" $ do
      map isPathQuery ["/etc", "~", "~/src", "src", "", "./src"] `shouldBe` [True, True, True, False, False, False]

  describe "typedDir" $
    it "keeps the directory being typed" $ do
      typedDir "~" `shouldBe` "~/"
      typedDir "~/wor" `shouldBe` "~/"
      typedDir "/etc/ng" `shouldBe` "/etc/"
      typedDir "/etc/" `shouldBe` "/etc/"
      typedDir "/" `shouldBe` "/"

  describe "relativeDirs" $ do
    it "lists directories in order, each followed by its contents" $
      withTree $ \root ->
        relativeDirs 2 root `shouldReturn` ["./", "p1/", "p2/", "p2/sub/"]

    it "stops at the given depth" $
      withTree $ \root ->
        relativeDirs 4 root `shouldReturn` ["./", "p1/", "p2/", "p2/sub/", "p2/sub/deep/", "p2/sub/deep/deeper/"]

    it "skips files and ignored directories" $
      withTree $ \root -> do
        dirs <- relativeDirs 3 root
        dirs `shouldNotContain` ["file.txt/"]
        dirs `shouldNotContain` [".git/"]
        dirs `shouldNotContain` ["node_modules/"]

    it "gives only the root for a directory that does not exist" $
      relativeDirs 3 "/no/such/dir" `shouldReturn` ["./"]

  describe "absoluteDirs" $ do
    it "lists the directory being typed and its children, keeping ~" $
      withTree $ \root ->
        absoluteDirs root "~/p" `shouldReturn` ["~/", "~/p1/", "~/p2/"]

    it "follows a finished directory" $
      withTree $ \root ->
        absoluteDirs "/unused" (root ++ "/p2/") `shouldReturn` [root ++ "/p2/", root ++ "/p2/sub/"]

    it "is empty when the directory does not exist" $
      absoluteDirs "/unused" "/no/such/dir/x" `shouldReturn` []

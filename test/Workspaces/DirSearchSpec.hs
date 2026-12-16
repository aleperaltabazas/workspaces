module Workspaces.DirSearchSpec (spec) where

import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)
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

-- | Un repo de git con los archivos dados (sus carpetas se crean solas), sin commits.
-- Lo que git ignora lo deciden los @.gitignore@ que se incluyan en los archivos.
withRepo :: [(FilePath, String)] -> (FilePath -> IO a) -> IO a
withRepo files action = withSystemTempDirectory "ws-repo" $ \root -> do
  callProcess "git" ["-C", root, "init", "-q"]
  mapM_
    ( \(path, content) -> do
        createDirectoryIfMissing True $ takeDirectory $ root </> path
        writeFile (root </> path) content
    )
    files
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

  describe "relativeDirs inside a git repository" $ do
    it "leaves out what .gitignore ignores, and does not need a fixed list" $
      withRepo
        [ (".gitignore", "build/\nnode_modules/\n"),
          ("src/Main.hs", ""),
          ("src/sub/Util.hs", ""),
          ("docs/readme.md", ""),
          ("build/out.o", ""),
          ("node_modules/left-pad/index.js", "")
        ]
        $ \root -> relativeDirs 3 root `shouldReturn` ["./", "docs/", "src/", "src/sub/"]

    it "follows nested .gitignore files" $
      withRepo
        [ ("src/.gitignore", "generated/\n"),
          ("src/Main.hs", ""),
          ("src/generated/Gen.hs", "")
        ]
        $ \root -> relativeDirs 3 root `shouldReturn` ["./", "src/"]

    it "honours ! to re-include something, which a hand-written parser would have to reimplement" $
      withRepo
        [ (".gitignore", "logs/*\n!logs/keep/\n"),
          ("logs/keep/a.log", ""),
          ("logs/other/b.log", "")
        ]
        $ \root -> relativeDirs 3 root `shouldReturn` ["./", "logs/", "logs/keep/"]

    it "stops at the given depth" $
      withRepo [("a/b/c/d/file", "")] $ \root ->
        relativeDirs 2 root `shouldReturn` ["./", "a/", "a/b/"]

    it "lists a directory that has a repository of its own as a single entry" $
      withRepo [("top.txt", "")] $ \root -> do
        createDirectoryIfMissing True $ root </> "inner" </> "deep"
        writeFile (root </> "inner" </> "deep" </> "f") ""
        callProcess "git" ["-C", root </> "inner", "init", "-q"]
        relativeDirs 3 root `shouldReturn` ["./", "inner/"]

  describe "absoluteDirs" $ do
    it "lists the directory being typed and all its children, keeping ~" $
      withTree $ \root ->
        absoluteDirs root "~/p" `shouldReturn` ["~/", "~/.git/", "~/node_modules/", "~/p1/", "~/p2/"]

    it "follows a finished directory" $
      withTree $ \root ->
        absoluteDirs "/unused" (root ++ "/p2/") `shouldReturn` [root ++ "/p2/", root ++ "/p2/sub/"]

    it "is empty when the directory does not exist" $
      absoluteDirs "/unused" "/no/such/dir/x" `shouldReturn` []

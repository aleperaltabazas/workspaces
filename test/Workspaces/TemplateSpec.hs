module Workspaces.TemplateSpec (spec) where

import Test.Hspec
import Workspaces.Error (WorkspaceError (..))
import Workspaces.Template

spec :: Spec
spec = do
  describe "templateImage" $ do
    it "tags the image with the template name" $
      templateImage "java-21" `shouldBe` Right "ws-template:java-21"

    it "rejects invalid names" $
      templateImage "Java 21" `shouldBe` Left (InvalidTemplateName "Java 21")

  describe "templateDockerfile" $
    it "runs the script as root and goes back to the user" $
      lines (templateDockerfile "ws-base:x" "alice")
        `shouldBe` [ "FROM ws-base:x",
                     "ARG DEBIAN_FRONTEND=noninteractive",
                     "ARG WS_USER=alice",
                     "USER root",
                     "COPY setup.sh /tmp/ws-setup.sh",
                     "RUN cd /tmp && bash -e /tmp/ws-setup.sh && rm /tmp/ws-setup.sh",
                     "USER alice"
                   ]

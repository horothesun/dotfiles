local M = {}

local initialized = false

function M.setup()
  if initialized then return end
  initialized = true

  local ls    = require("luasnip")
  local s     = ls.snippet
  local t     = ls.text_node
  local i     = ls.insert_node
  local f     = ls.function_node
  local fmt   = require("luasnip.extras.fmt").fmt
  local rep   = require("luasnip.extras").rep

  local function module_name()
    local name = vim.fn.expand("%:r")
    name = name:gsub("^.*/src/", "")
    name = name:gsub("^.*/test/", "")
    name = name:gsub("^src/", "")
    name = name:gsub("^test/", "")
    name = name:gsub("/", ".")
    return name
  end

  local function is_source_file()
    local path = vim.fn.expand("%:p")
    -- "src" might appear in the absolute path before the project root folder
    return path:match("/src/") ~= nil and path:match("/test/") == nil
  end

  local function is_test_file()
    return vim.fn.expand("%:p"):match("/test/") ~= nil
  end

  ------------------------------------------------------------
  -- Module header for src/ files
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "module-src", name = "Haskell module header (src)" },
      {
        t("module "),
        f(module_name, {}),
        t({ " where", "", "" }),
        i(0),
      },
      {
        show_condition = is_source_file,
      }
    ),
  })

  ------------------------------------------------------------
  -- Test module header (imports + spec skeleton)
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "module-test", name = "Hspec test module (test)" },
      {
        t("module "),
        f(module_name, {}),
        t({ " where", "", "" }),
        t("import Test.Hspec"),
        t({ "", "import Test.Hspec.QuickCheck", "import Test.QuickCheck", "", "" }),

        t("spec :: Spec"),
        t({ "", "spec = do", "  " }),
        i(0),
      },
      { show_condition = is_test_file, }
    ),
  })

  ------------------------------------------------------------
  -- it-block
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "it", name = "Hspec it block" },
      {
        t("it \""), i(1, "description"), t("\" $"),
        t({ "", "  " }), i(2, "actual"),
        t(" `shouldBe` "), i(3, "expected"),
      },
      { show_condition = is_test_file, }
    ),
  })

  ------------------------------------------------------------
  -- QuickCheck prop-block
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "prop", name = "Hspec it block" },
      {
        t("prop \""), i(1, "description"), t("\" $"),
        t({ "", "  " }), i(2, "actual"),
        t(" `shouldBe` "), i(3, "expected"),
      },
      { show_condition = is_test_file, }
    ),
  })

  ------------------------------------------------------------
  -- newtype-based model definition
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "model-newtype", name = "newtype-based model definition" },
      fmt(
        [[
          newtype {} = {} {}
            deriving (Eq, Show)
        ]],
        {
          i(1, "Model"),
          rep(1),
          i(2, "Int"),
        }
      ),
      {}
    )
  })

  ------------------------------------------------------------
  -- data-based (enum) model definition
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "model-enum", name = "data-based (enum) model definition" },
      fmt(
        [[
          data {} =
              CaseA
            | CaseB
            deriving (Eq, Show, Enum, Bounded)

          encoded{} :: {} -> Text
          encoded{} CaseA = "case_a"
          encoded{} CaseB = "case_b"
        ]],
        {
          i(1, "Model"),
          rep(1),
          rep(1),
          rep(1),
          rep(1),
        }
      ),
      {}
    )
  })

  ------------------------------------------------------------
  -- record-based model definition
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "model-record", name = "record-based model definition" },
      fmt(
        [[
          data {} = {}
            {{ {} :: !Int
            , {} :: !Text
            }}
            deriving (Eq, Show)
        ]],
        {
          i(1, "Model"),
          rep(1),
          i(2, "fieldA"),
          i(3, "fieldB"),
        }
      ),
      {}
    )
  })

  ------------------------------------------------------------
  -- newtype-based DTO definition
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "dto-newtype", name = "newtype-based DTO definition" },
      fmt(
        [[
          newtype {} = {} {}
            deriving (Generic, Eq, Show)
            deriving (FromJSON) via {}
        ]],
        {
          i(1, "DTO"),
          rep(1),
          i(2, "Int"),
          rep(2),
        }
      ),
      {}
    )
  })

  ------------------------------------------------------------
  -- data-based (enum) DTO definition
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "dto-enum", name = "data-based (enum) DTO definition" },
      fmt(
        [[
          data {} =
              CaseA
            | CaseB
            deriving (Eq, Show, Enum, Bounded)

          instance FromJSON {} where
            parseJSON = withText "{}" $ \txt ->
              either (fail . ("Parsing {} failed: " ++) . errorBundlePretty) pure $ runParser {} "" txt

          instance ToJSON {} where
              toJSON = String . encoded{}

          encoded{} :: {} -> Text
          encoded{} CaseA = "case_a"
          encoded{} CaseB = "case_b"

          {} :: Parser {}
          {} =
            let auxP = fromEncoderP encoded{}
             in auxP CaseA <|> auxP CaseB

          fromEncoderP :: (a -> Text) -> a -> Parser a
          fromEncoderP encoder a = a <$ string (encoder a)
        ]],
        {
          i(1, "DTO"),
          rep(1),
          rep(1),
          rep(1),
          i(2, "dtoP"),
          rep(1),
          rep(1),
          rep(1),
          rep(1),
          rep(1),
          rep(1),
          rep(2),
          rep(1),
          rep(2),
          rep(1),
        }
      ),
      {}
    )
  })

  ------------------------------------------------------------
  -- record-based DTO definition
  ------------------------------------------------------------
  ls.add_snippets("haskell", {
    s(
      { trig = "dto-record", name = "record-based DTO definition" },
      fmt(
        [[
          data {} = {}
            {{ {} :: !Int
            , {} :: !Text
            }}
            deriving (Generic, Eq, Show)
            deriving anyclass (FromJSON)
        ]],
        {
          i(1, "DTO"),
          rep(1),
          i(2, "fieldA"),
          i(3, "fieldB"),
        }
      ),
      {}
    )
  })
end

return M

{-# LANGUAGE OverloadedStrings #-}

-- | The grouped main-menu structure and two-level navigation. Guards the
-- OUT-39 acceptance criteria: grouped sections render, navigation drills in
-- and comes back, and every pre-regrouping destination stays reachable.
module Output.TUI.MenuSpec (spec) where

import Test.Hspec
import Data.List (nub, sort)

import Output.TUI.Menu

spec :: Spec
spec = do
    describe "menuSections" $ do
        it "has exactly five sections in order" $
            map sectionName menuSections
                `shouldBe` ["Sessions", "Practice", "AI", "Library", "Stats"]

        it "covers every MenuAction exactly once" $
            sort (concatMap sectionActions menuSections)
                `shouldBe` sort [minBound .. maxBound :: MenuAction]

        it "has the expected item counts per section" $
            map (length . sectionActions) menuSections
                `shouldBe` [2, 5, 6, 2, 5]

        it "returns Nothing for out-of-range section lookups" $ do
            sectionNameAt (-1) `shouldBe` Nothing
            sectionNameAt sectionCount `shouldBe` Nothing
            sectionItemsAt 99 `shouldBe` []
            actionAt 0 (-1) `shouldBe` Nothing
            actionAt 0 99 `shouldBe` Nothing

    describe "navigation" $ do
        it "starts at the section list" $
            initialMenuCursor `shouldBe` CursorSections 0

        it "clamps cursorUp at the top of the section list" $
            cursorUp (CursorSections 0) `shouldBe` CursorSections 0

        it "clamps cursorDown at the bottom of the section list" $
            cursorDown (CursorSections (sectionCount - 1))
                `shouldBe` CursorSections (sectionCount - 1)

        it "clamps cursorDown at the bottom of a section" $ do
            let lastSec  = sectionCount - 1
                lastItem = itemCountAt lastSec - 1
            cursorDown (CursorItem lastSec lastItem)
                `shouldBe` CursorItem lastSec lastItem

        it "clamps cursorUp at the top of a section" $
            cursorUp (CursorItem 1 0) `shouldBe` CursorItem 1 0

        it "selecting a section drills into it" $
            cursorSelect (CursorSections 2) `shouldBe` Just (OpenSection 2)

        it "selecting an item chooses its action" $
            cursorSelect (CursorItem 0 0) `shouldBe` Just (ChooseAction ActTodaySession)

        it "going back from a section returns to the section list on that section" $
            cursorBack (CursorItem 3 1) `shouldBe` Just (CursorSections 3)

        it "going back from the section list is Nothing (the caller quits)" $
            cursorBack (CursorSections 0) `shouldBe` Nothing

    describe "reachability" $ do
        it "every action is selectable from its section position" $
            let selections =
                    [ cursorSelect (CursorItem sec item)
                    | (sec, actions) <- zip [0 ..] (map sectionActions menuSections)
                    , item <- [0 .. length actions - 1]
                    ]
            in all (\s -> case s of
                    Just (ChooseAction _) -> True
                    _                     -> False) selections
                `shouldBe` True

        it "the union of selectable actions is exactly all destinations" $
            sort (nub
                [ act
                | actions <- map sectionActions menuSections
                , act <- actions
                ])
                `shouldBe` sort [minBound .. maxBound :: MenuAction]
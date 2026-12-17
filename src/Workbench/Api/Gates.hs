{-# LANGUAGE OverloadedStrings #-}

-- | The governance endpoints: may this grid be marked Final, what happens
-- when a line changes after Final, and what an electronic carrier reply or
-- decline does to a line.
--
-- In insurance terms: this is the compliance desk. It never works out a
-- premium. It answers "may we?" and, when the answer is no, says every
-- reason at once so the broker can clear the whole checklist in one pass.
module Workbench.Api.Gates
  ( finalCheckHandler
  , changeAfterFinalHandler
  , apiReplyHandler
  ) where

import Data.Aeson (Value (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Workbench.Api.Json
import Workbench.Gates
import Workbench.Identifiers (MrcId (..))
import Workbench.Line
import Workbench.Money (mkPercent)
import Workbench.Permissions (User (..), UserId (..))
import Workbench.Sanctions
import Workbench.Signing (checkSignedToOrder)
import Workbench.Validation (ValidationError (..), explain)

-- ---------------------------------------------------------------------------
-- Reading

-- | One MRC of the grid: its layer, the order it is signed to, and its lines.
readGridMrc :: Day -> Value -> Parser GridMrc
readGridMrc today =
  withObject "mrc" $ \obj -> do
    identifier <- obj .: "id"
    layer <- obj .: "layer" >>= readLayer
    order <- optShareAt' obj
    marketLines <- requiredListAt obj "lines" (readLine today)
    pure (GridMrc (MrcId identifier) layer order marketLines)
  where
    optShareAt' obj = do
      found <- obj .:? "order"
      case found of
        Nothing -> pure Nothing
        Just points -> Just <$> refuse MoneyProblem (mkPercent points)

-- | The result of screening the parties, in the words a screen uses.
readScreening :: Day -> Text -> Parser ScreeningStatus
readScreening today word = do
  choice <-
    parseWords
      "screening status"
      [ ("notScreened", 0 :: Int)
      , ("noMatch", 1)
      , ("potentialMatch", 2)
      , ("matchCleared", 3)
      , ("matchConfirmed", 4)
      ]
      word
  let decision = Decision (UserId 0) today "recorded elsewhere"
  pure $
    case choice of
      0 -> NotScreened
      1 -> NoMatch
      2 -> PotentialMatch []
      3 -> MatchCleared [] decision
      _ -> MatchConfirmed [] decision

-- | What is said about the screening status in a reply.
screeningText :: ScreeningStatus -> Text
screeningText = statusLabel

-- ---------------------------------------------------------------------------
-- POST /api/placement/final-check

-- | May the grid be marked Final? Every reason it may not, at once.
finalCheckHandler :: Handler
finalCheckHandler request = do
  (user, today, screening, mrcs) <- readRequest readFinalCheck request
  case markGridFinal grantedGrid user today screening mrcs of
    Left blocks -> Left (map (explain . GateProblem) blocks)
    Right () ->
      Right
        ( okWith
            [ "readyToMarkFinal" .= True
            , "screening" .= screeningText screening
            , "sanctionsReviewTask" .= needsReviewTask screening
            , "mrcs"
                .= [ object
                       [ "id" .= mrcIdText (gridMrcId mrc)
                       , "orderCheck" .= fmap (\order -> orderCheckValue (checkSignedToOrder today order (gridMrcLines mrc))) (gridMrcOrder mrc)
                       ]
                   | mrc <- mrcs
                   ]
            ]
        )

readFinalCheck :: Value -> Parser (User, Day, ScreeningStatus, [GridMrc])
readFinalCheck =
  withObject "request" $ \obj -> do
    user <- obj .: "user" >>= readUser
    today <- obj .: "today"
    word <- fromMaybe "notScreened" <$> obj .:? "screening"
    screening <- readScreening today word
    mrcs <- requiredListAt obj "mrcs" (readGridMrc today)
    pure (user, today, screening, mrcs)

-- ---------------------------------------------------------------------------
-- POST /api/placement/change-after-final

-- | Change lines after Final, or clear the "changed after Final" flag.
changeAfterFinalHandler :: Handler
changeAfterFinalHandler request = do
  action <- readRequest (withObject "request" (\obj -> obj .:? "action")) request
  case fromMaybe ("change" :: Text) action of
    "clear" -> clearFlag request
    "change" -> changeLines request
    other -> Left ["'" <> other <> "' is not an action. Use 'change' or 'clear'."]

-- | Apply line changes to an MRC whose grid is Final.
changeLines :: Handler
changeLines request = do
  (user, context, reason, changes) <- readRequest readChange request
  case changeLinesAfterFinal grantedGrid user context reason changes of
    Left block -> Left [explain (GateProblem block)]
    Right changed ->
      let flag = changedMrcFlag changed
          record = changedMrcRecord changed
       in Right
            ( okWith
                [ "lines" .= map lineValue (changedMrcLines changed)
                , "flag"
                    .= object
                      [ "by" .= userIdNumber (changedFlagBy flag)
                      , "on" .= changedFlagOn flag
                      , "reason" .= changedFlagReason flag
                      ]
                , "orderCheck" .= fmap orderCheckValue (changedMrcOrderCheck changed)
                , "audit"
                    .= object
                      [ "mrc" .= mrcIdText (lineChangeMrc record)
                      , "by" .= userIdNumber (lineChangeBy record)
                      , "on" .= lineChangeOn record
                      , "reason" .= lineChangeReason record
                      , "conditions" .= map conditionValue (lineChangeConditions record)
                      , "entries" .= map entryValue (lineChangeEntries record)
                      ]
                ]
            )

readChange :: Value -> Parser (User, ChangeContext, Text, [LineChange])
readChange =
  withObject "request" $ \obj -> do
    user <- obj .: "user" >>= readUser
    today <- obj .: "today"
    inception <- obj .: "inception"
    gridFinal <- fromMaybe True <$> obj .:? "gridFinal"
    mrc <- obj .: "mrc" >>= readGridMrc today
    boundGiven <- obj .:? "bound"
    bound <- traverse (readBound today) boundGiven
    reason <- fromMaybe "" <$> obj .:? "reason"
    changes <- requiredListAt obj "changes" (readLineChange today)
    pure (user, ChangeContext today inception gridFinal mrc bound, reason, changes)

-- | A bound confirmation already on the MRC.
readBound :: Day -> Value -> Parser BoundConfirmation
readBound today =
  withObject "bound" $ \obj -> do
    by <- obj .: "by"
    at <- fromMaybe today <$> obj .:? "at"
    platformWord <- fromMaybe "other" <$> obj .:? "platform"
    platform <- parseWords "platform" [("ppl", PlatformPPL), ("whitespace", PlatformWhitespace), ("other", PlatformOther)] platformWord
    pure (BoundConfirmation (UserId by) at platform)

-- | One change to one line.
readLineChange :: Day -> Value -> Parser LineChange
readLineChange today =
  withObject "change" $ \obj -> do
    kindWord <- obj .: "type"
    kind <-
      parseWords
        "change type"
        [("edit", 0 :: Int), ("add", 1), ("replace", 2), ("insurerReply", 3), ("insurerDecline", 4)]
        kindWord
    case kind of
      0 -> do
        position <- obj .: "line"
        edit <- obj .: "edit" >>= readLineEdit
        pure (EditLine position edit)
      1 -> AddLine <$> (obj .: "newLine" >>= readLine today)
      2 -> do
        position <- obj .: "line"
        newLine <- obj .: "newLine" >>= readLine today
        pure (ReplaceLine position newLine)
      3 -> do
        position <- obj .: "line"
        reply <- obj .: "reply" >>= readReply
        pure (InsurerReply position reply)
      _ -> do
        position <- obj .: "line"
        reason <- obj .:? "reason"
        pure (InsurerDecline position reason)

-- | One edit to a line: exactly one field says what.
readLineEdit :: Value -> Parser LineEdit
readLineEdit =
  withObject "edit" $ \obj -> do
    written <- obj .:? "written"
    signed <- obj .:? "signed"
    firmnessWord <- obj .:? "firmness"
    notTakenUp <- obj .:? "notTakenUp"
    confirm <- obj .:? "confirmFirm"
    validUntilGiven <- obj .:? "validUntil"
    case (written, signed, firmnessWord, notTakenUp, confirm, validUntilGiven) of
      (Just points, Nothing, Nothing, Nothing, Nothing, Nothing) -> EditWritten <$> refuse MoneyProblem (mkPercent points)
      (Nothing, Just points, Nothing, Nothing, Nothing, Nothing) -> EditSigned <$> refuse MoneyProblem (mkPercent points)
      (Nothing, Nothing, Just word, Nothing, Nothing, Nothing) -> EditFirmness <$> parseFirmness word
      (Nothing, Nothing, Nothing, Just True, Nothing, Nothing) -> pure MarkNotTakenUp
      (Nothing, Nothing, Nothing, Nothing, Just note, Nothing) -> pure (ConfirmFirm note)
      (Nothing, Nothing, Nothing, Nothing, Nothing, Just (day :: Maybe Day)) -> pure (EditValidUntil day)
      _ -> fail "An edit changes exactly one thing: 'written', 'signed', 'firmness', 'notTakenUp', 'confirmFirm' or 'validUntil'."

-- | An insurer's electronic reply.
readReply :: Value -> Parser ApiInsurerReply
readReply =
  withObject "reply" $ \obj -> do
    written <- obj .: "written" >>= refuse MoneyProblem . mkPercent
    firmnessWord <- obj .: "firmness"
    firmness <- parseFirmness firmnessWord
    validUntil <- obj .: "validUntil"
    pure (ApiInsurerReply written firmness validUntil)

-- | A condition the change was made under.
conditionValue :: ChangeCondition -> Value
conditionValue condition =
  case condition of
    GridMarkedFinal -> object ["type" .= ("gridMarkedFinal" :: Text), "message" .= ("The grid had been marked Final." :: Text)]
    InceptionInPast inception ->
      object
        [ "type" .= ("inceptionInPast" :: Text)
        , "inception" .= inception
        , "message" .= ("The policy had already incepted on " <> T.pack (show inception) <> ".")
        ]

-- | One thing the change did, for the audit log.
entryValue :: ChangeEntry -> Value
entryValue entry =
  case entry of
    LineEdited position -> object ["type" .= ("edited" :: Text), "line" .= position]
    LineAdded position -> object ["type" .= ("added" :: Text), "line" .= position]
    LineReplaced old new day -> object ["type" .= ("replaced" :: Text), "line" .= old, "replacedBy" .= new, "on" .= day]
    LineReplyApplied position effects -> object ["type" .= ("insurerReply" :: Text), "line" .= position, "effects" .= map effectValue effects]
    LineDeclinedByInsurer position -> object ["type" .= ("insurerDecline" :: Text), "line" .= position]

-- | What a reply did to a signed share.
effectValue :: ReplyEffect -> Value
effectValue effect =
  case effect of
    SignedShareCleared was -> object ["type" .= ("signedShareCleared" :: Text), "was" .= percentValue was]
    SignedShareCapped from to -> object ["type" .= ("signedShareCapped" :: Text), "from" .= percentValue from, "to" .= percentValue to]

-- | Clear the flag after a second person has reviewed the change.
clearFlag :: Handler
clearFlag request = do
  (user, today, mrc, flag, note) <- readRequest readClear request
  case clearChangedAfterFinalFlag grantedGrid user today mrc flag note of
    Left block -> Left [explain (GateProblem block)]
    Right cleared ->
      let record = clearedMrcRecord cleared
       in Right
            ( okWith
                [ "flag" .= Null
                , "audit"
                    .= object
                      [ "mrc" .= mrcIdText (flagClearanceMrc record)
                      , "clearedBy" .= userIdNumber (flagClearedBy record)
                      , "clearedOn" .= flagClearedOn record
                      , "note" .= flagClearanceNote record
                      , "flagWas"
                          .= object
                            [ "by" .= userIdNumber (changedFlagBy (flagClearedFlag record))
                            , "on" .= changedFlagOn (flagClearedFlag record)
                            , "reason" .= changedFlagReason (flagClearedFlag record)
                            ]
                      ]
                ]
            )

readClear :: Value -> Parser (User, Day, GridMrc, ChangedAfterFinal, Text)
readClear =
  withObject "request" $ \obj -> do
    user <- obj .: "user" >>= readUser
    today <- obj .: "today"
    mrc <- obj .: "mrc" >>= readGridMrc today
    flag <- obj .: "flag" >>= readFlag
    note <- fromMaybe "" <$> obj .:? "note"
    pure (user, today, mrc, flag, note)

-- | The flag as it stands on the MRC.
readFlag :: Value -> Parser ChangedAfterFinal
readFlag =
  withObject "flag" $ \obj -> do
    by <- obj .: "by"
    on <- obj .: "on"
    reason <- fromMaybe "" <$> obj .:? "reason"
    pure (ChangedAfterFinal (UserId by) on reason)

-- ---------------------------------------------------------------------------
-- POST /api/placement/api-reply

-- | Apply an insurer's electronic reply, or record an electronic decline,
-- on one API line.
apiReplyHandler :: Handler
apiReplyHandler request = do
  (line, instruction) <- readRequest readApiReply request
  case instruction of
    Left reply ->
      case applyApiInsurerReply reply line of
        Left problem -> Left [explain (LineProblem problem)]
        Right result ->
          Right
            ( okWith
                [ "line" .= lineValue (replyResultLine result)
                , "effects" .= map effectValue (replyResultEffects result)
                , "needsSigningRecheck" .= replyNeedsSigningRecheck result
                ]
            )
    Right reason ->
      case recordApiDecline reason line of
        Left problem -> Left [explain (LineProblem problem)]
        Right declined ->
          Right
            ( okWith
                [ "line" .= lineValue declined
                , "effects" .= ([] :: [Value])
                , "needsSigningRecheck" .= True
                ]
            )

readApiReply :: Value -> Parser (Line, Either ApiInsurerReply (Maybe Text))
readApiReply =
  withObject "request" $ \obj -> do
    today <- obj .: "asOf"
    line <- obj .: "line" >>= readLine today
    replyGiven <- obj .:? "reply"
    declineGiven <- obj .:? "decline"
    case (replyGiven, declineGiven) of
      (Just reply, Nothing) -> do
        read' <- readReply reply
        pure (line, Left read')
      (Nothing, Just decline) -> do
        reason <- withObject "decline" (\declineObj -> declineObj .:? "reason") decline
        pure (line, Right reason)
      _ -> fail "Send either 'reply' (the carrier's answer) or 'decline', not both and not neither."

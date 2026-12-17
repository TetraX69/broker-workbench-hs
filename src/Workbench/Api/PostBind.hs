{-# LANGUAGE OverloadedStrings #-}

-- | The post-bind endpoint: endorsements and cancellations over HTTP.
--
-- In insurance terms: after a placement is bound, every change (a new
-- limit, a carrier joining, a cancellation) is an endorsement that has to be
-- raised, completed, peer reviewed and agreed. The server keeps no file, so
-- the client sends the bound MRCs and the history of steps taken so far;
-- the engine replays that history, step by step, through the same rules the
-- workbench uses, and answers with the record, the figures now in force and
-- the tasks that are waiting on someone.
--
-- The @mrcs@ in the reply are in the shape @POST /api/quote/from-inforce@
-- reads, so an endorsed policy can be quoted and invoiced straight away.
module Workbench.Api.PostBind
  ( endorseHandler
  ) where

import Data.Aeson (Object, Value (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Workbench.Api.Json
import Workbench.Currency (currencyCode)
import Workbench.Gates (BoundConfirmation (..), BoundPlatform (..), PeerReview (..))
import Workbench.Identifiers
import Workbench.Layer
import Workbench.Line
import Workbench.Permissions (Action (..), User (..), UserId (..), userMay)
import Workbench.PostBind
import Workbench.PostBind.InForce
import Workbench.Pricing
import Workbench.Sanctions
import Workbench.Signing (signedTotal)
import Workbench.Validation (ValidationError (..), explain)

-- ---------------------------------------------------------------------------
-- The request

-- | What the endorsement request holds.
data EndorseRequest = EndorseRequest
  { endorseRequestPlacement :: PlacementId
  , endorseRequestToday :: Day
  , endorseRequestInception :: Day
  , endorseRequestExpiry :: Day
  , endorseRequestUsers :: [User]
  , endorseRequestRemuneration :: Remuneration
  , endorseRequestScreening :: ScreeningStatus
  , endorseRequestFirmTypes :: [Text]
  , endorseRequestBound :: [BoundInput]
  , endorseRequestSteps :: [Step]
  }

-- | A bound MRC with the layer type it covers (the quote needs it).
data BoundInput = BoundInput
  { boundInputLayerType :: LayerType
  , boundInputMrc :: BoundMrc
  }

-- | One thing done to the record, in the order it was done.
data Step = Step
  { stepBy :: UserId
  , stepOn :: Maybe Day
  , stepAction :: StepAction
  }

-- | A way to point at an endorsement: by its id, or by the raise step that
-- created it and the MRC it is on.
data EndorsementRef
  = RefById EndorsementId
  | RefByRaise Int MrcId

-- | What a step does.
data StepAction
  = StepRaise ChangeRequest
  | StepEdit EndorsementRef EndorsementEdit
  | StepSubmit EndorsementRef
  | StepReview EndorsementRef
  | StepConfirm EndorsementRef BoundPlatform
  | StepUnconfirm EndorsementRef
  | StepDecline EndorsementRef Text
  | StepWithdraw EndorsementRef Text

-- | Read the whole request.
readEndorse :: Value -> Parser EndorseRequest
readEndorse =
  withObject "request" $ \obj -> do
    placement <- obj .: "placementId"
    today <- obj .: "today"
    inception <- obj .: "inception"
    expiry <- obj .: "expiry"
    users <- requiredListAt obj "users" readUser
    remunerationGiven <- obj .:? "remuneration"
    remuneration <- maybe (pure RemunerationBrokerage) readRemunerationWord remunerationGiven
    screeningWord <- fromMaybe "noMatch" <$> obj .:? "screening"
    screening <- readScreeningWord today screeningWord
    firmTypes <- fromMaybe [] <$> obj .:? "firmTypes"
    bound <- requiredListAt obj "bound" (readBoundInput today)
    steps <- listAt obj "steps" (readStep today)
    pure (EndorseRequest (PlacementId placement) today inception expiry users remuneration screening firmTypes bound steps)

-- | How the broker is paid: brokerage, or a fee in its place.
readRemunerationWord :: Value -> Parser Remuneration
readRemunerationWord =
  withObject "remuneration" $ \obj -> do
    kind <- fromMaybe "brokerage" <$> obj .:? "type"
    choice <- parseWords "remuneration type" [("brokerage", 'b'), ("capped", 'c'), ("fee", 'f')] kind
    case choice of
      'c' -> moneyAt obj "cap" >>= refuse PricingProblem . mkCappedBrokerage
      'f' -> moneyAt obj "fee" >>= refuse PricingProblem . mkFee
      _ -> pure RemunerationBrokerage

-- | The result of screening, in the words a screen uses.
readScreeningWord :: Day -> Text -> Parser ScreeningStatus
readScreeningWord today word = do
  choice <-
    parseWords
      "screening status"
      [("notScreened", 0 :: Int), ("noMatch", 1), ("potentialMatch", 2), ("matchCleared", 3), ("matchConfirmed", 4)]
      word
  let decision = Decision (UserId 0) today "recorded elsewhere"
  pure $
    case choice of
      0 -> NotScreened
      1 -> NoMatch
      2 -> PotentialMatch []
      3 -> MatchCleared [] decision
      _ -> MatchConfirmed [] decision

-- | One bound MRC: its layer, premium at 100%, brokerage and numbered lines.
readBoundInput :: Day -> Value -> Parser BoundInput
readBoundInput today =
  withObject "bound MRC" $ \obj -> do
    identifier <- obj .: "id"
    currency <- obj .: "currency" >>= parseCurrencyWord
    layer <- obj .: "layer" >>= readLayer
    premium <- moneyAt obj "premium"
    brokerage <- shareAt obj "brokeragePercent"
    terms <- refuse PricingProblem (mkMrcTerms premium brokerage)
    numbered <- requiredListAt obj "lines" (readNumberedLine today)
    orderGiven <- optShareAt obj "order"
    let order = fromMaybe (signedTotal (map snd numbered)) orderGiven
    pure (BoundInput (layerType layer) (boundMrcFrom (MrcId identifier) currency layer order terms numbered))

-- | A bound line with the id it carries through the endorsements.
readNumberedLine :: Day -> Value -> Parser (LineId, Line)
readNumberedLine today value = do
  identifier <- withObject "line" (\obj -> obj .: "id") value
  line <- readLine today value
  pure (LineId identifier, line)

-- | Read one step.
readStep :: Day -> Value -> Parser Step
readStep _ =
  withObject "step" $ \obj -> do
    by <- obj .: "by"
    on <- obj .:? "on"
    actionWord <- obj .: "action"
    choice <-
      parseWords
        "step action"
        [ ("raise", 0 :: Int)
        , ("edit", 1)
        , ("submit", 2)
        , ("review", 3)
        , ("confirm", 4)
        , ("unconfirm", 5)
        , ("decline", 6)
        , ("withdraw", 7)
        ]
        actionWord
    action <-
      case choice of
        0 -> StepRaise <$> readChangeRequest obj
        1 -> do
          ref <- readRef obj
          edit <- obj .: "edit" >>= readEdit
          pure (StepEdit ref edit)
        2 -> StepSubmit <$> readRef obj
        3 -> StepReview <$> readRef obj
        4 -> do
          ref <- readRef obj
          platformWord <- fromMaybe "other" <$> obj .:? "platform"
          platform <-
            parseWords
              "platform"
              [("ppl", PlatformPPL), ("whitespace", PlatformWhitespace), ("other", PlatformOther)]
              platformWord
          pure (StepConfirm ref platform)
        5 -> StepUnconfirm <$> readRef obj
        6 -> StepDecline <$> readRef obj <*> (fromMaybe "" <$> obj .:? "reason")
        _ -> StepWithdraw <$> readRef obj <*> (fromMaybe "" <$> obj .:? "reason")
    pure (Step (UserId by) on action)

-- | Point at an endorsement.
readRef :: Object -> Parser EndorsementRef
readRef obj = do
  explicit <- obj .:? "endorsement"
  raise <- obj .:? "raise"
  mrc <- obj .:? "mrc"
  case (explicit, raise, mrc) of
    (Just identifier, Nothing, _) -> pure (RefById (EndorsementId identifier))
    (Nothing, Just number, Just mrcText) -> pure (RefByRaise number (MrcId mrcText))
    _ -> fail "Name the endorsement with 'endorsement' (its id), or with 'raise' (the number of the raise step, from 0) and 'mrc'."

-- | A change to raise.
readChangeRequest :: Object -> Parser ChangeRequest
readChangeRequest obj = do
  typeWord <- obj .: "type"
  kind <- readEndorsementType typeWord
  description <- obj .: "description"
  reason <- obj .: "reason"
  effective <- obj .: "effective"
  detailGiven <- obj .:? "detail"
  detail <- maybe (pure ChangeNone) readChangeDetail detailGiven
  levelWord <- fromMaybe "oneMrc" <$> obj .:? "cancelLevel"
  level <- parseWords "cancel level" [("oneMrc", CancelOneMrc), ("wholePeriod", CancelWholePeriod)] levelWord
  mrcs <- fromMaybe [] <$> obj .:? "mrcs"
  pure (ChangeRequest kind description reason effective detail level (map MrcId mrcs))

-- | The type of endorsement, by its short word, or @firm:Name@ for one of the firm's own.
readEndorsementType :: Text -> Parser EndorsementType
readEndorsementType word =
  case T.stripPrefix "firm:" word of
    Just name -> pure (EndorseFirmType name)
    Nothing ->
      parseWords
        "endorsement type"
        [ ("parties", EndorseParties)
        , ("schedule", EndorseSchedule)
        , ("limits", EndorseLimits)
        , ("extension", EndorseExtension)
        , ("carrier", EndorseCarrier)
        , ("premium", EndorsePremium)
        , ("wording", EndorseWording)
        , ("cancellation", EndorseCancellation)
        , ("other", EndorseOther)
        ]
        word

-- | What a change carries: nothing, a schedule change, or new parties.
readChangeDetail :: Value -> Parser ChangeDetail
readChangeDetail =
  withObject "detail" $ \obj -> do
    schedule <- obj .:? "schedule"
    parties <- obj .:? "parties"
    case (schedule, parties) of
      (Nothing, Nothing) -> pure ChangeNone
      (Just scheduleValue, Nothing) ->
        flip (withObject "schedule") scheduleValue $ \scheduleObj -> do
          tiv <- moneyAt scheduleObj "tivInForce"
          added <- fromMaybe 0 <$> scheduleObj .:? "locationsAdded"
          removed <- fromMaybe 0 <$> scheduleObj .:? "locationsRemoved"
          pure (ChangeSchedule (ScheduleChange tiv added removed))
      (Nothing, Just partiesValue) -> ChangeParties <$> readClientParties partiesValue
      _ -> fail "A change carries a schedule or new parties, not both."

-- | The parties to a placement, for a parties endorsement.
readClientParties :: Value -> Parser ClientParties
readClientParties =
  withObject "parties" $ \obj -> do
    direct <- fromMaybe False <$> obj .:? "directClient"
    broker <- obj .: "broker" >>= readParty
    insured <- obj .: "insured" >>= readParty
    pure (ClientParties direct broker insured)

-- | One party's name and address.
readParty :: Value -> Parser Party
readParty =
  withObject "party" $ \obj -> do
    name <- fromMaybe "" <$> obj .:? "name"
    street <- fromMaybe "" <$> obj .:? "street"
    city <- fromMaybe "" <$> obj .:? "city"
    country <- fromMaybe "" <$> obj .:? "country"
    pure (Party name street city country)

-- | One edit to an open endorsement.
readEdit :: Value -> Parser EndorsementEdit
readEdit =
  withObject "edit" $ \obj -> do
    basis <- obj .:? "basis"
    tick <- obj .:? "tick"
    premium <- obj .:? "premium"
    detail <- obj .:? "detail"
    case (basis, tick, premium, detail) of
      (Just word, Nothing, Nothing, Nothing) ->
        SetBasis
          <$> parseWords
            "agreement basis"
            [("leaderOnly", LeaderOnly), ("leaderAndParties", LeaderAndParties), ("everyParticipant", EveryParticipant)]
            word
      (Nothing, Just line, Nothing, Nothing) -> do
        ticked <- fromMaybe True <$> obj .:? "ticked"
        pure (TickAgreementParty (LineId line) ticked)
      (Nothing, Nothing, Just premiumBody, Nothing) -> SetPremium <$> readEndorsementPremium premiumBody
      (Nothing, Nothing, Nothing, Just detailBody) -> SetDetail <$> readEndorsementDetail detailBody
      _ -> fail "An edit changes exactly one thing: 'basis', 'tick', 'premium' or 'detail'."

-- | The premium on an endorsement.
readEndorsementPremium :: Value -> Parser EndorsementPremium
readEndorsementPremium =
  withObject "premium" $ \obj -> do
    kindWord <- obj .: "type"
    kind <- parseWords "premium type" [("nil", 0 :: Int), ("additional", 1), ("return", 2), ("none", 3)] kindWord
    case kind of
      0 -> pure NilPremium
      3 -> pure NoPremiumYet
      1 -> moneyAt obj "amount" >>= refuse PostBindProblem . additionalPremium
      _ -> moneyAt obj "amount" >>= refuse PostBindProblem . returnPremium

-- | What an endorsement changes on its MRC.
readEndorsementDetail :: Value -> Parser EndorsementDetail
readEndorsementDetail =
  withObject "detail" $ \obj -> do
    limits <- obj .:? "limits"
    sliceShare <- optShareAt obj "sliceShare"
    extension <- obj .:? "extension"
    carrier <- obj .:? "carrier"
    case (limits, sliceShare, extension, carrier) of
      (Nothing, Nothing, Nothing, Nothing) -> pure DetailNone
      (Just limitsValue, Nothing, Nothing, Nothing) ->
        flip (withObject "limits") limitsValue $ \limitsObj -> do
          limit <- optMoneyAt limitsObj "limit"
          attachment <- optMoneyAt limitsObj "attachment"
          pure (DetailLimits limit attachment)
      (Nothing, Just share, Nothing, Nothing) -> pure (DetailSliceShare share)
      (Nothing, Nothing, Just day, Nothing) -> pure (DetailExtension day)
      (Nothing, Nothing, Nothing, Just carrierValue) -> DetailCarrier <$> readCarrierChange carrierValue
      _ -> fail "A detail changes one thing: 'limits', 'sliceShare', 'extension' or 'carrier'."

-- | A carrier change: lines leaving, lines changing share, markets joining.
readCarrierChange :: Value -> Parser CarrierChange
readCarrierChange =
  withObject "carrier" $ \obj -> do
    leaving <- fromMaybe [] <$> obj .:? "leaving"
    shareChanges <- listAt obj "shareChanges" readShareChange
    joining <- listAt obj "joining" readJoining
    pure (CarrierChange (map LineId leaving) shareChanges joining)

readShareChange :: Value -> Parser ShareChange
readShareChange =
  withObject "shareChange" $ \obj -> do
    line <- obj .: "line"
    share <- shareAt obj "newShare"
    newId <- obj .: "newLineId"
    pure (ShareChange (LineId line) share (LineId newId))

readJoining :: Value -> Parser JoiningLine
readJoining =
  withObject "joining" $ \obj -> do
    market <- obj .: "market"
    share <- shareAt obj "share"
    newId <- obj .: "lineId"
    pure (JoiningLine market share (LineId newId))

-- ---------------------------------------------------------------------------
-- Replaying the steps

-- | Where the replay has got to.
data Replay = Replay
  { replayRecord :: PostBindRecord
  , replayRaised :: [Change]
  -- ^ Every change raised so far, in order, so a later step can point at one.
  }

-- | Replay the history through the real engine, stopping at the first refusal.
replay :: EndorseRequest -> Either [Text] Replay
replay request = go (1 :: Int) (Replay (emptyPostBind (endorseRequestPlacement request)) []) (endorseRequestSteps request)
  where
    go :: Int -> Replay -> [Step] -> Either [Text] Replay
    go _ state [] = Right state
    go number state (step : rest) =
      case applyStep request state step of
        Left problem -> Left ["Step " <> T.pack (show number) <> ": " <> problem]
        Right next -> go (number + 1) next rest

-- | Apply one step as the user who took it.
applyStep :: EndorseRequest -> Replay -> Step -> Either Text Replay
applyStep request state step = do
  user <-
    case find (\candidate -> userId candidate == stepBy step) (endorseRequestUsers request) of
      Just found -> Right found
      Nothing -> Left ("There is no user number " <> T.pack (show (userIdNumber (stepBy step))) <> " in 'users'.")
  let day = fromMaybe (endorseRequestToday request) (stepOn step)
      record = replayRecord state
      refused :: Either PostBindError a -> Either Text a
      refused result = either (Left . explain . PostBindProblem) Right result
  case stepAction step of
    StepRaise changeRequest -> do
      let view = viewOf request day record
          context =
            RaiseContext
              { raiseToday = day
              , raisePeriodStatus = Just (periodViewStatus view)
              , raiseInception = endorseRequestInception request
              , raiseExpiryInForce = periodViewExpiry view
              , raiseBoundMrcs = map (boundMrcId . boundInputMrc) (endorseRequestBound request)
              , raiseFirmTypes = endorseRequestFirmTypes request
              }
      (raised, newRecord) <- refused (raiseChange grantedGrid user context changeRequest record)
      Right (Replay newRecord (replayRaised state ++ [raised]))
    StepEdit ref edit -> do
      identifier <- resolve state ref
      linesNow <- linesFor request day record identifier
      newRecord <- refused (editEndorsement grantedGrid user linesNow identifier edit record)
      Right state {replayRecord = newRecord}
    StepSubmit ref -> change state ref (\identifier -> submitEndorsement grantedGrid user day identifier)
    StepReview ref -> change state ref (\identifier -> reviewEndorsement grantedGrid user day identifier)
    StepConfirm ref platform ->
      change state ref (\identifier -> confirmEndorsement grantedGrid user day platform (endorseRequestScreening request) identifier)
    StepUnconfirm ref -> change state ref (\identifier -> unconfirmEndorsement grantedGrid user identifier)
    StepDecline ref reason -> change state ref (\identifier -> declineEndorsement grantedGrid user day reason identifier)
    StepWithdraw ref reason -> change state ref (\identifier -> withdrawEndorsement grantedGrid user day reason identifier)
  where
    change :: Replay -> EndorsementRef -> (EndorsementId -> PostBindRecord -> Either PostBindError PostBindRecord) -> Either Text Replay
    change current ref action = do
      identifier <- resolve current ref
      case action identifier (replayRecord current) of
        Left problem -> Left (explain (PostBindProblem problem))
        Right newRecord -> Right current {replayRecord = newRecord}

-- | Find the endorsement a step points at.
resolve :: Replay -> EndorsementRef -> Either Text EndorsementId
resolve _ (RefById identifier) = Right identifier
resolve state (RefByRaise number mrc) =
  case drop number (replayRaised state) of
    (raised : _) ->
      case [endorsementId endorsement | endorsement <- changeEndorsements raised, endorsementMrc endorsement == mrc] of
        (identifier : _) -> Right identifier
        [] -> Left ("Raise step " <> T.pack (show number) <> " has no endorsement on " <> mrcIdText mrc <> ".")
    [] -> Left ("There is no raise step number " <> T.pack (show number) <> " before this step.")

-- | The period as it stands after the changes so far.
viewOf :: EndorseRequest -> Day -> PostBindRecord -> PeriodView
viewOf request day record =
  periodView
    (endorseRequestRemuneration request)
    day
    (endorseRequestInception request)
    (endorseRequestExpiry request)
    (map boundInputMrc (endorseRequestBound request))
    (postBindChanges record)

-- | The lines in force on the MRC an endorsement is for.
linesFor :: EndorseRequest -> Day -> PostBindRecord -> EndorsementId -> Either Text [LineId]
linesFor request day record identifier =
  case findEndorsement identifier record of
    Nothing -> Left (explain (PostBindProblem (EndorsementNotFound identifier)))
    Just (_, endorsement) ->
      case [mrc | mrc <- periodViewMrcs (viewOf request day record), inForceMrc mrc == endorsementMrc endorsement] of
        (found : _) -> Right (currentLineIds found)
        [] -> Left (explain (PostBindProblem (UnknownMrc (endorsementMrc endorsement))))

-- ---------------------------------------------------------------------------
-- The handler

-- | Replay the history and answer with the record, the figures in force and
-- the tasks waiting.
endorseHandler :: Handler
endorseHandler value = do
  request <- readRequest readEndorse value
  state <- replay request
  let record = replayRecord state
      today = endorseRequestToday request
      view = viewOf request today record
      changes = postBindChanges record
      layerTypes = [(boundMrcId (boundInputMrc input), boundInputLayerType input) | input <- endorseRequestBound request]
  Right
    ( okWith
        [ "changes" .= map changeValue changes
        , "period" .= periodValue view
        , "mrcs"
            .= [ inForceValue (lookup (inForceMrc mrc) layerTypes) mrc
               | mrc <- periodViewMrcs view
               ]
        , "sliceShareHistory"
            .= [ object
                   [ "mrc" .= mrcIdText (boundMrcId bound)
                   , "history"
                       .= [ object
                              [ "endorsement" .= endorsementIdText (sliceChangeEndorsement entry)
                              , "effective" .= sliceChangeEffective entry
                              , "before" .= percentValue (sliceShareBefore entry)
                              , "after" .= percentValue (sliceShareAfter entry)
                              ]
                          | entry <- sliceShareHistory bound changes
                          ]
                   ]
               | bound <- map boundInputMrc (endorseRequestBound request)
               ]
        , "premiumSplits"
            .= [ object
                   [ "endorsement" .= endorsementIdText (endorsementId endorsement)
                   , "mrc" .= mrcIdText (endorsementMrc endorsement)
                   , "lines"
                       .= [ object ["line" .= lineIdText lineRef, "market" .= market, "amount" .= moneyValue amount]
                          | (lineRef, market, amount) <- endorsementPremiumSplit bound changes change endorsement
                          ]
                   ]
               | change <- changes
               , endorsement <- changeEndorsements change
               , endorsementStatus endorsement == Agreed
               , hasPremium (endorsementPremium endorsement)
               , bound <- [boundInputMrc input | input <- endorseRequestBound request, boundMrcId (boundInputMrc input) == endorsementMrc endorsement]
               ]
        , "tasks" .= taskSignals request view changes
        ]
    )
  where
    hasPremium :: EndorsementPremium -> Bool
    hasPremium premium =
      case premium of
        AdditionalPremium _ -> True
        ReturnPremium _ -> True
        _ -> False

-- ---------------------------------------------------------------------------
-- The reply

-- | A change and its endorsements.
changeValue :: Change -> Value
changeValue change =
  object
    [ "id" .= changeIdText (changeId change)
    , "type" .= endorsementTypeLabel (changeType change)
    , "description" .= changeDescription change
    , "reason" .= changeReason change
    , "effective" .= changeEffective change
    , "raisedBy" .= userIdNumber (changeRaisedBy change)
    , "raisedAt" .= changeRaisedAt change
    , "cancelLevel" .= fmap cancelLevelText (changeCancelLevel change)
    , "status" .= changeStatusValue (changeStatus change)
    , "endorsements" .= map endorsementValue (changeEndorsements change)
    ]

cancelLevelText :: CancelLevel -> Text
cancelLevelText level =
  case level of
    CancelOneMrc -> "oneMrc"
    CancelWholePeriod -> "wholePeriod"

changeStatusValue :: ChangeStatus -> Value
changeStatusValue status =
  case status of
    ChangeAgreed -> object ["status" .= ("agreed" :: Text)]
    ChangeClosed -> object ["status" .= ("closed" :: Text)]
    ChangeOpen -> object ["status" .= ("open" :: Text)]
    ChangePartAgreed outstanding ->
      object ["status" .= ("partAgreed" :: Text), "outstanding" .= map mrcIdText outstanding]

-- | One endorsement.
endorsementValue :: Endorsement -> Value
endorsementValue endorsement =
  object
    [ "id" .= endorsementIdText (endorsementId endorsement)
    , "mrc" .= mrcIdText (endorsementMrc endorsement)
    , "status" .= endorsementStatusLabel (endorsementStatus endorsement)
    , "agreementBasis" .= fmap agreementBasisLabel (endorsementBasis endorsement)
    , "agreementParties" .= map lineIdText (endorsementAgreementParties endorsement)
    , "premium" .= premiumValue (endorsementPremium endorsement)
    , "detail" .= detailValue (endorsementDetail endorsement)
    , "reviewedBy" .= fmap (userIdNumber . peerReviewBy) (endorsementReview endorsement)
    , "reviewedAt" .= fmap peerReviewAt (endorsementReview endorsement)
    , "confirmedBy" .= fmap (userIdNumber . boundBy) (endorsementConfirmation endorsement)
    , "confirmedAt" .= fmap boundAt (endorsementConfirmation endorsement)
    , "endedBy" .= fmap (userIdNumber . endNoteBy) (endorsementEnded endorsement)
    , "endedReason" .= fmap endNoteReason (endorsementEnded endorsement)
    ]

premiumValue :: EndorsementPremium -> Value
premiumValue premium =
  case premium of
    NoPremiumYet -> object ["type" .= ("none" :: Text)]
    NilPremium -> object ["type" .= ("nil" :: Text)]
    AdditionalPremium amount -> object ["type" .= ("additional" :: Text), "amount" .= moneyValue amount]
    ReturnPremium amount -> object ["type" .= ("return" :: Text), "amount" .= moneyValue amount]

detailValue :: EndorsementDetail -> Value
detailValue detail =
  case detail of
    DetailNone -> Null
    DetailLimits limit attachment -> object ["limits" .= object ["limit" .= maybeMoneyValue limit, "attachment" .= maybeMoneyValue attachment]]
    DetailSliceShare share -> object ["sliceShare" .= percentValue share]
    DetailExtension day -> object ["extension" .= day]
    DetailCarrier carrier ->
      object
        [ "carrier"
            .= object
              [ "leaving" .= map lineIdText (carrierLeaving carrier)
              , "shareChanges" .= [object ["line" .= lineIdText (shareChangeLine c), "newShare" .= percentValue (shareChangeNewShare c), "newLineId" .= lineIdText (shareChangeNewLineId c)] | c <- carrierShareChanges carrier]
              , "joining" .= [object ["market" .= joiningMarket j, "share" .= percentValue (joiningShare j), "lineId" .= lineIdText (joiningLineId j)] | j <- carrierJoining carrier]
              ]
        ]

-- | A programme total in one currency, or nothing when there is none to show.
totalValue :: ProgrammeTotal -> Value
totalValue total =
  case total of
    NoLayers -> Null
    InOneCurrency currency amount -> object ["currency" .= currencyCode currency, "amount" .= moneyValue amount]
    MixedNotConverted -> object ["mixedCurrencies" .= True]

-- | The period in force.
periodValue :: PeriodView -> Value
periodValue view =
  object
    [ "status" .= periodStatusLabel (periodViewStatus view)
    , "expiry" .= periodViewExpiry view
    , "premiumAsBound" .= totalValue (periodViewPremiumAsBound view)
    , "endorsementPremium" .= totalValue (periodViewEndorsementPremium view)
    , "premium" .= totalValue (periodViewPremium view)
    , "earningsAsBound" .= totalValue (periodViewEarningsAsBound view)
    , "earnings" .= totalValue (periodViewEarnings view)
    , "agreedEndorsements" .= periodViewAgreedCount view
    , "cancellationPartAgreed" .= periodViewCancellationPartAgreed view
    ]

-- | One MRC in force, in the shape @/api/quote/from-inforce@ reads, with a
-- few extra figures for the screen.
inForceValue :: Maybe LayerType -> MrcInForce -> Value
inForceValue kind mrc =
  object
    [ "id" .= mrcIdText (inForceMrc mrc)
    , "currency" .= currencyCode (inForceCurrency mrc)
    , "layerType" .= fmap layerTypeLabel kind
    , "limit" .= moneyValue (inForceLimit mrc)
    , "attachment" .= moneyValue (inForceAttachment mrc)
    , "sliceShare" .= percentValue (inForceSliceShare mrc)
    , "effectiveLimit" .= moneyValue (inForceEffectiveLimit mrc)
    , "premiumAtHundredAsBound" .= moneyValue (inForcePremiumAtHundredAsBound mrc)
    , "premiumAsBound" .= moneyValue (inForcePremiumAsBound mrc)
    , "endorsementPremium" .= moneyValue (inForceEndorsementPremium mrc)
    , "premium" .= moneyValue (inForcePremium mrc)
    , "earningsAsBound" .= moneyValue (inForceEarningsAsBound mrc)
    , "earnings" .= moneyValue (inForceEarnings mrc)
    , "expiry" .= inForceExpiry mrc
    , "cancelledFrom" .= inForceCancelledFrom mrc
    , "totalShare" .= percentValue (inForceTotalShare mrc)
    , "notFullyPlacedSince" .= inForceNotFullyPlacedSince mrc
    , "agreedEndorsements" .= inForceAgreedCount mrc
    , "lines"
        .= [ object
               [ "id" .= lineIdText (lineInForceId line)
               , "market" .= lineInForceMarket line
               , "role" .= roleText (lineInForceRole line)
               , "share" .= percentValue (lineInForceShare line)
               , "standing" .= standingText (lineInForceStanding line)
               , "from" .= lineInForceFrom line
               , "to" .= lineInForceTo line
               ]
           | line <- inForceLines mrc
           ]
    ]

standingText :: LineStanding -> Text
standingText standing =
  case standing of
    LineBound -> "bound"
    LineCancelled -> "cancelled"
    LineEnded -> "ended"

-- | The tasks waiting on someone: reviews to give, agreements to confirm,
-- drafts to finish.
taskSignals :: EndorseRequest -> PeriodView -> [Change] -> [Value]
taskSignals request view changes =
  concat
    [ taskFor change endorsement
    | change <- changes
    , endorsement <- changeEndorsements change
    ]
  where
    taskFor :: Change -> Endorsement -> [Value]
    taskFor change endorsement =
      case endorsementStatus endorsement of
        AwaitingPeerReview ->
          [ object
              [ "task" .= ("peerReview" :: Text)
              , "endorsement" .= endorsementIdText (endorsementId endorsement)
              , "mrc" .= mrcIdText (endorsementMrc endorsement)
              , "change" .= changeIdText (changeId change)
              , "reviewers"
                  .= [ userIdNumber (userId candidate)
                     | candidate <- endorseRequestUsers request
                     , userMay grantedGrid candidate GivePeerReview
                     , userIsActive candidate
                     , userId candidate /= changeRaisedBy change
                     ]
              ]
          ]
        AwaitingAgreement ->
          [ object
              [ "task" .= ("confirmAgreement" :: Text)
              , "endorsement" .= endorsementIdText (endorsementId endorsement)
              , "mrc" .= mrcIdText (endorsementMrc endorsement)
              , "change" .= changeIdText (changeId change)
              , "agreementBasis" .= fmap agreementBasisLabel (endorsementBasis endorsement)
              ]
          ]
        Draft ->
          case missingForSubmission change endorsement (periodViewExpiry view) of
            [] -> []
            missing ->
              [ object
                  [ "task" .= ("completeDraft" :: Text)
                  , "endorsement" .= endorsementIdText (endorsementId endorsement)
                  , "mrc" .= mrcIdText (endorsementMrc endorsement)
                  , "missing" .= [explain (PostBindProblem (StillNeeded [item])) | item <- missing]
                  ]
              ]
        _ -> []


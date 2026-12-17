{-# LANGUAGE OverloadedStrings #-}

-- | Layers of a placement: the tower of limits and attachment points.
--
-- Insurance view: a layer is one slice of the programme, for example
-- "$25m xs $25m" (a limit of 25 million attaching at 25 million). The broker
-- chooses the layer type; the workbench never works it out from the limit and
-- the attachment (the prototype did, and overwrote the broker's choice).
--
-- Layers that share a type, limit and attachment form a /layer group/: they
-- are alternatives for the same slice of cover, such as two competing Lead
-- quotes. Orders in one group must not total more than 100%.
--
-- __Slice share.__ A layer also says what share of the loss on its slice it
-- covers ('layerSliceShare', 100% unless the broker sets less). This is how a
-- vertical Quota Share runs alongside a stack of excess layers: a 20% Quota
-- Share across 50m xs 0 takes 20% of every loss in that band, and a Primary
-- 25m xs 0 and an Excess 25m xs 25m, each at 80%, take the other 80%. On any
-- slice the shares of the layers covering it must total no more than 100%
-- ('firstOversubscribedSlice'). The programme limit does not add the
-- Quota Share's band to the stack's: in that example it is 50m, not 100m.
module Workbench.Layer
  ( -- * Layers
    LayerType (..)
  , layerTypeLabel
  , parseLayerType
  , Layer
  , LayerError (..)
  , LayerWarning (..)
  , mkLayer
  , layerType
  , layerLimit
  , layerAttachment
  , layerCurrencySetting
  , layerTop
  , layerCurrency
  , setLayerCurrency
  , layerWarnings
  , towerWarnings
    -- * Slice share
  , layerSliceShare
  , effectiveLayerLimit
  , participatingLimit
  , setLayerSliceShare
  , sliceSegments
  , layerCoversSegment
  , firstOversubscribedSlice
    -- * Layer groups
  , LayerGroupKey (..)
  , layerGroupKey
  , groupByLayerGroup
    -- * The programme
  , programmeLimit
  , ProgrammeTotal (..)
  , programmeTotal
  ) where

import Data.List (nub, sort, sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import Workbench.Currency
import Workbench.Money

-- | The four layer types. The broker selects one; it is never calculated.
data LayerType
  = QuotaShare
  | Primary
  | ExcessOfLoss
  | DeductibleBuyDown
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name shown to the broker.
layerTypeLabel :: LayerType -> Text
layerTypeLabel layerKind =
  case layerKind of
    QuotaShare -> "Quota Share"
    Primary -> "Primary"
    ExcessOfLoss -> "Excess of Loss"
    DeductibleBuyDown -> "DBD (Deductible Buy Down)"

-- | Read a layer type from the names brokers use. Unknown names give Nothing.
parseLayerType :: Text -> Maybe LayerType
parseLayerType text =
  case T.toLower (T.strip text) of
    "quota share" -> Just QuotaShare
    "qs" -> Just QuotaShare
    "primary" -> Just Primary
    "excess of loss" -> Just ExcessOfLoss
    "xol" -> Just ExcessOfLoss
    "dbd" -> Just DeductibleBuyDown
    "deductible buy down" -> Just DeductibleBuyDown
    "dbd (deductible buy down)" -> Just DeductibleBuyDown
    _ -> Nothing

-- | One layer. The fields are private so that a layer can only be built
-- through 'mkLayer', which keeps the rules below.
data Layer = Layer
  { layerStoredType :: LayerType
  , layerStoredLimit :: Money
  , layerStoredAttachment :: Money
  , layerStoredCurrency :: CurrencySetting
  , layerStoredSliceShare :: Percent
  }
  deriving (Eq, Show)

-- | Why a layer was refused.
data LayerError
  = LimitMustBePositive Money
  | AttachmentCannotBeNegative Money
  | MustAttachAtZero LayerType Money
  | SliceShareOutOfRange Percent
  -- ^ A slice share must be more than 0% and at most 100%.
  deriving (Eq, Show)

-- | A layer that is allowed but worth a second look. Amber, never a refusal.
data LayerWarning
  = ExcessOfLossAttachesAtZero
  | SliceUnderSubscribed Money Money Percent
  -- ^ A covered band of the tower (from, to) where the layers covering it
  -- take less than 100% of the loss between them, and the total they take.
  -- The rest of the loss in that band stays with the insured.
  deriving (Eq, Show)

-- | Build a layer from the type the broker selected, the limit and the
-- attachment point. The layer follows the account currency until the broker
-- gives it its own ('setLayerCurrency').
--
-- Rules: the limit is more than zero; the attachment is not negative; a
-- Primary or Quota Share layer attaches at zero.
mkLayer :: LayerType -> Money -> Money -> Either LayerError Layer
mkLayer kind limit attachment
  | limit <= zeroMoney = Left (LimitMustBePositive limit)
  | attachment < zeroMoney = Left (AttachmentCannotBeNegative attachment)
  | attachesAtZero kind && attachment /= zeroMoney = Left (MustAttachAtZero kind attachment)
  | otherwise =
      Right
        Layer
          { layerStoredType = kind
          , layerStoredLimit = limit
          , layerStoredAttachment = attachment
          , layerStoredCurrency = InheritedCurrency
          , layerStoredSliceShare = Percent 100
          }
  where
    attachesAtZero :: LayerType -> Bool
    attachesAtZero layerKind = layerKind == Primary || layerKind == QuotaShare

-- | The layer type the broker selected.
layerType :: Layer -> LayerType
layerType = layerStoredType

-- | The limit of the layer: how much this layer pays.
layerLimit :: Layer -> Money
layerLimit = layerStoredLimit

-- | Where the layer starts to pay: the loss amount below which it pays nothing.
layerAttachment :: Layer -> Money
layerAttachment = layerStoredAttachment

-- | Whether the layer follows the account currency or has its own.
layerCurrencySetting :: Layer -> CurrencySetting
layerCurrencySetting = layerStoredCurrency

-- | The top of the layer: attachment plus limit. A "$25m xs $25m" layer
-- tops out at 50 million.
layerTop :: Layer -> Money
layerTop layer = addMoney (layerAttachment layer) (layerLimit layer)

-- | The currency in use, given the account currency.
layerCurrency :: Currency -> Layer -> Currency
layerCurrency accountCurrency layer =
  resolveCurrency accountCurrency (layerStoredCurrency layer)

-- | The broker picks a currency for the layer. Picking the account currency
-- clears the override. Nothing is converted.
setLayerCurrency :: Currency -> Currency -> Layer -> Layer
setLayerCurrency accountCurrency chosen layer =
  layer {layerStoredCurrency = chooseCurrency accountCurrency chosen}

-- | The share of the loss on this layer's slice that the layer covers. 100%
-- unless the broker has set less.
layerSliceShare :: Layer -> Percent
layerSliceShare = layerStoredSliceShare

-- | Set the share of the slice the layer covers: more than 0% and at most
-- 100%. Insurance view: "20% Quota Share" is a Quota Share layer with a slice
-- share of 20.
setLayerSliceShare :: Percent -> Layer -> Either LayerError Layer
setLayerSliceShare share layer
  | percentPoints share <= 0 || percentPoints share > 100 = Left (SliceShareOutOfRange share)
  | otherwise = Right (layer {layerStoredSliceShare = share})

-- | The limit the layer actually participates in: its limit times its slice
-- share, to the cent. A 20% Quota Share across 50,000,000 participates in
-- 10,000,000. A layer at 100% is unchanged. Rate on line is worked on this.
effectiveLayerLimit :: Layer -> Money
effectiveLayerLimit layer = participatingLimit (layerLimit layer) (layerSliceShare layer)

-- | A whole-band limit times a slice share, to the cent. The one place this
-- rule lives, for a layer as placed and for a layer in force after an
-- endorsement.
participatingLimit :: Money -> Percent -> Money
participatingLimit limit share = roundToCents (moneyTimesPercent limit share)

-- | The tower cut into slices at every attachment point and every top: each
-- pair is a band of the loss that no layer boundary crosses. Lowest first.
sliceSegments :: [Layer] -> [(Money, Money)]
sliceSegments layers =
  let edges = sort (nub (concat [[layerAttachment layer, layerTop layer] | layer <- layers]))
   in zip edges (drop 1 edges)

-- | Whether a layer covers the whole of a slice from 'sliceSegments'.
layerCoversSegment :: (Money, Money) -> Layer -> Bool
layerCoversSegment (from, to) layer = layerAttachment layer <= from && layerTop layer >= to

-- | The lowest slice where the layers covering it add up to more than 100% of
-- the loss, with that total. Nothing when every slice is within 100%. A slice
-- covered by less than 100% is allowed: the rest stays with the insured.
firstOversubscribedSlice :: [Layer] -> Maybe (Money, Money, Percent)
firstOversubscribedSlice layers =
  case [ (from, to, total)
       | segment@(from, to) <- sliceSegments layers
       , let total = sumPercent [layerSliceShare layer | layer <- layers, layerCoversSegment segment layer]
       , total > Percent 100
       ] of
    (first' : _) -> Just first'
    [] -> Nothing

-- | Amber notes about a layer. An Excess of Loss layer attaching at zero is
-- usually a mistake (it would be a primary), but the save is still allowed.
layerWarnings :: Layer -> [LayerWarning]
layerWarnings layer =
  if layerType layer == ExcessOfLoss && layerAttachment layer == zeroMoney
    then [ExcessOfLossAttachesAtZero]
    else []

-- | Layers with the same type, limit and attachment are one layer group.
data LayerGroupKey = LayerGroupKey
  { layerGroupType :: LayerType
  , layerGroupLimit :: Money
  , layerGroupAttachment :: Money
  }
  deriving (Eq, Ord, Show)

-- | Which layer group a layer belongs to.
layerGroupKey :: Layer -> LayerGroupKey
layerGroupKey layer =
  LayerGroupKey
    { layerGroupType = layerType layer
    , layerGroupLimit = layerLimit layer
    , layerGroupAttachment = layerAttachment layer
    }

-- | Collect anything that has a layer (an MRC, a signing row) into its layer
-- groups, in order of first appearance.
groupByLayerGroup :: forall a. (a -> Layer) -> [a] -> [(LayerGroupKey, [a])]
groupByLayerGroup layerOf items = foldl addItem [] items
  where
    addItem :: [(LayerGroupKey, [a])] -> a -> [(LayerGroupKey, [a])]
    addItem groups item =
      let key = layerGroupKey (layerOf item)
       in if any ((== key) . fst) groups
            then [(k, if k == key then members ++ [item] else members) | (k, members) <- groups]
            else groups ++ [(key, [item])]

-- | The programme limit: the most the whole tower can pay. Layers are taken
-- from the lowest attachment up. A layer that attaches at or above the
-- programme so far is a top-up and adds its limit (a 500m programme plus
-- 200m xs 500m is 700m); a layer that attaches inside extends the programme
-- to its own top. An empty tower is zero.
--
-- This adds the numbers as typed. Use 'programmeTotal' when the layers may be
-- in different currencies.
programmeLimit :: [Layer] -> Money
programmeLimit layers = foldl addLayer zeroMoney (sortOn layerAttachment layers)
  where
    addLayer :: Money -> Layer -> Money
    addLayer soFar layer
      | soFar > zeroMoney && layerAttachment layer >= soFar = addMoney soFar (layerLimit layer)
      | otherwise = max soFar (layerTop layer)

-- | What a programme total may honestly say.
data ProgrammeTotal
  = NoLayers
  | InOneCurrency Currency Money
  | MixedNotConverted
  -- ^ Layers are in different currencies, so no single total is shown.
  deriving (Eq, Show)

-- | The programme limit, labelled with its currency, or "mixed currencies,
-- not converted" when the layers are not all in one currency.
programmeTotal :: Currency -> [Layer] -> ProgrammeTotal
programmeTotal accountCurrency layers =
  case programmeCurrency (map (layerCurrency accountCurrency) layers) of
    NoCurrency -> NoLayers
    SingleCurrency currency -> InOneCurrency currency (programmeLimit layers)
    MixedCurrencies -> MixedNotConverted

-- | Amber notes about a whole tower: each covered band where the layers'
-- shares add up to less than 100%, for example a 20% Quota Share and a 70%
-- Primary on the same 25,000,000 (90%). The tower is still allowed; the
-- missing share stays with the insured. A gap with no layer at all is not
-- reported here, and neighbouring bands with the same total are one note.
towerWarnings :: [Layer] -> [LayerWarning]
towerWarnings layers = [SliceUnderSubscribed from to total | (from, to, total) <- mergeBands underBands]
  where
    underBands :: [(Money, Money, Percent)]
    underBands =
      [ (from, to, total)
      | segment@(from, to) <- sliceSegments layers
      , let covering = [layerSliceShare layer | layer <- layers, layerCoversSegment segment layer]
      , not (null covering)
      , let total = sumPercent covering
      , total < Percent 100
      ]

    mergeBands :: [(Money, Money, Percent)] -> [(Money, Money, Percent)]
    mergeBands ((from1, to1, total1) : (from2, to2, total2) : rest)
      | to1 == from2 && total1 == total2 = mergeBands ((from1, to2, total1) : rest)
      | otherwise = (from1, to1, total1) : mergeBands ((from2, to2, total2) : rest)
    mergeBands bands = bands

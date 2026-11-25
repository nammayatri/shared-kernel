{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
module Kernel.External.Payout.Interface
  ( module Reexport,
    module Kernel.External.Payout.Interface,
  )
where

import qualified Kernel.External.Payment.Interface as Payment
import qualified Kernel.External.Payout.HdfcCbx.Config as Fields
import qualified Kernel.External.Payout.Interface.HdfcCbx as HdfcCbx
import qualified Kernel.External.Payout.Interface.Juspay as Juspay
import qualified Kernel.External.Payout.Interface.Stripe as Stripe
import Kernel.External.Payout.Interface.Types as Reexport
import Kernel.External.Payout.Juspay.Config as Reexport (JuspayPayoutEncryptionConfig)
import Kernel.External.Payout.Types as Reexport
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error
import Kernel.Utils.Common

createPayoutOrder ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl]
  ) =>
  PayoutServiceConfig ->
  CreatePayoutOrderReq ->
  m CreatePayoutOrderResp
createPayoutOrder = createPayoutOrderWithEncryption Nothing

createPayoutOrderWithEncryption ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl]
  ) =>
  Maybe JuspayPayoutEncryptionConfig ->
  PayoutServiceConfig ->
  CreatePayoutOrderReq ->
  m CreatePayoutOrderResp
createPayoutOrderWithEncryption mbEncryptionConfig serviceConfig req = case serviceConfig of
  HdfcCbxConfig _ -> throwError $ InvalidRequest "HDFC CBX has no single-order API; use submitBulkPayout"
  JuspayConfig cfg -> Juspay.createPayoutOrder cfg mbEncryptionConfig req
  StripeConfig cfg -> do
    connectedAccountId <- req.mConnectedAccountId & fromMaybeM (PayoutNotSent "connectedAccountId required for Stripe payout")

    -- Check Fleet VA available balance and compute adjusted transfer amount if needed.
    -- If fleetAvail + transferAmount < payoutAmount, top up the transfer to cover the shortfall.
    let computeAdjustedTransfer = do
          fleetBalance <- Stripe.getBalance cfg (Just connectedAccountId)
          let fleetAvail = Stripe.getAvailableForCurrency req.currency fleetBalance
          if fleetAvail + req.transferAmount >= req.amount
            then pure (req.transferAmount, Nothing)
            else do
              let topUp = req.amount - fleetAvail - req.transferAmount
                  adjustedAmt = req.transferAmount + topUp
              -- Verify merchant (platform) VA can cover the increased transfer
              merchantBalance <- Stripe.getBalance cfg Nothing
              let merchantAvail = Stripe.getAvailableForCurrency req.currency merchantBalance
              when (merchantAvail < adjustedAmt) $
                throwError $
                  InvalidRequest $
                    "Merchant platform account has insufficient balance. Available: "
                      <> show merchantAvail
                      <> ", Required: "
                      <> show adjustedAmt
              logInfo $
                "Fleet VA balance insufficient (available: "
                  <> show fleetAvail
                  <> "). Topping up transfer by "
                  <> show topUp
                  <> " -> adjusted transfer: "
                  <> show adjustedAmt
              pure (adjustedAmt, Just topUp)

    (adjustedTransferAmount, merchantTopUpAmount) <-
      withTryCatch "computeAdjustedTransfer" computeAdjustedTransfer
        >>= either (throwError . PayoutNotSent . show) pure

    mCreateTransferResp <-
      if adjustedTransferAmount /= 0
        then
          withTryCatch "createTransfer" (Stripe.createTransfer cfg (mkTransferReq connectedAccountId adjustedTransferAmount req))
            >>= either rethrowTransferError (pure . Just)
        else pure Nothing
    -- In case if external payout api call failed, we still need to store transferId and transferStatus
    result <- withTryCatch "createExternalPayout" $ Stripe.createExternalPayout cfg req
    createExternalPayoutResp <- case result of
      Right resp -> pure resp
      Left e -> do
        let err = fromException @Payment.StripeError e
            errorCode = err <&> toErrorCode
            errorMessage = err >>= toMessage
        logError $ "Error while create external payout : " <> show err <> "error code : " <> show errorCode <> "error message : " <> show errorMessage <> " orderId: " <> req.orderId
        pure
          CreateExternalPayoutResp
            { orderId = req.orderId,
              status = FAILURE,
              orderType = Just req.orderType,
              idAssignedByServiceProvider = Nothing,
              amount = req.amount,
              customerId = Just req.customerId
            }
    pure $ mkCreatePayoutOrderResp merchantTopUpAmount mCreateTransferResp createExternalPayoutResp
  where
    rethrowTransferError e = case fromException @Payment.StripeError e of
      Just stripeErr | isRefusedByStripe stripeErr -> throwError $ PayoutNotSent (show stripeErr)
      _ -> throwM e

    isRefusedByStripe :: Payment.StripeError -> Bool
    isRefusedByStripe = \case
      Payment.InvalidRequestError _ -> True
      Payment.CardError _ -> True
      _ -> False

    mkTransferReq :: Text -> HighPrecMoney -> CreatePayoutOrderReq -> CreateTransferReq
    mkTransferReq connectedAccountId adjustedTransferAmount CreatePayoutOrderReq {..} =
      let (senderAccountId, destinationAccount)
            | adjustedTransferAmount > 0 = (TransferPlatformAccount, TransferConnectedAccount connectedAccountId)
            | otherwise = (TransferConnectedAccount connectedAccountId, TransferPlatformAccount)
       in CreateTransferReq
            { amount = abs adjustedTransferAmount,
              currency,
              senderAccountId,
              destinationAccount,
              description = Just remark
            }

    mkCreatePayoutOrderResp :: Maybe HighPrecMoney -> Maybe CreateTransferResp -> CreateExternalPayoutResp -> CreatePayoutOrderResp
    mkCreatePayoutOrderResp merchantTopUpAmount mTransferResp CreateExternalPayoutResp {..} =
      CreatePayoutOrderResp
        { orderId,
          status,
          transferStatus = (\CreateTransferResp {transferStatus} -> transferStatus) <$> mTransferResp,
          orderType,
          transferId = (\CreateTransferResp {transferId} -> transferId) <$> mTransferResp,
          idAssignedByServiceProvider,
          udf1 = Nothing,
          udf2 = Nothing,
          udf3 = Nothing,
          udf4 = Nothing,
          udf5 = Nothing,
          amount,
          refunds = Nothing,
          payments = Nothing,
          fulfillments = Nothing,
          customerId,
          merchantTopUpAmount
        }

payoutOrderStatus ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  PayoutServiceConfig ->
  PayoutOrderStatusReq ->
  m PayoutOrderStatusResp
payoutOrderStatus serviceConfig req = case serviceConfig of
  HdfcCbxConfig _ -> throwError $ InvalidRequest "HDFC CBX has no per-order status API; use checkBulkPayoutStatus"
  JuspayConfig cfg -> Juspay.payoutOrderStatus cfg req
  StripeConfig cfg -> do
    resp <- Stripe.externalPayoutOrderStatus cfg req
    pure $ mkPayoutOrderStatusResp resp
  where
    mkPayoutOrderStatusResp :: ExternalPayoutOrderStatusResp -> PayoutOrderStatusResp
    mkPayoutOrderStatusResp CreateExternalPayoutResp {..} =
      CreatePayoutOrderResp
        { orderId,
          status,
          transferStatus = req.transferStatus,
          orderType,
          transferId = req.transferId,
          idAssignedByServiceProvider,
          udf1 = Nothing,
          udf2 = Nothing,
          udf3 = Nothing,
          udf4 = Nothing,
          udf5 = Nothing,
          amount,
          refunds = Nothing,
          payments = Nothing,
          fulfillments = Nothing,
          customerId,
          merchantTopUpAmount = Nothing
        }

createTransfer ::
  ( CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  PayoutServiceConfig ->
  CreateTransferReq ->
  m CreateTransferResp
createTransfer config req = case config of
  -- Transfers move money between platform and connected accounts, which is a Stripe notion.
  HdfcCbxConfig _ -> throwError $ InvalidRequest "HDFC CBX has no transfer API"
  JuspayConfig _ -> throwError $ InternalError "Juspay Create Transfer not supported."
  StripeConfig cfg -> Stripe.createTransfer cfg req

--------------------------------------------------------------------------------
-- Bulk payouts
--
-- Partners that batch rather than paying one beneficiary per call. Dispatch is written out
-- with an explicit branch per partner rather than a catch-all: a wildcard here is how the
-- next partner silently does nothing.
--------------------------------------------------------------------------------

type BulkFlowCtx m r =
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  )

notABulkPartner :: (MonadFlow m) => Text -> m a
notABulkPartner name = throwError $ InvalidRequest (name <> " is not a bulk payout partner")

submitBulkPayout :: (BulkFlowCtx m r) => PayoutServiceConfig -> BulkPayoutReq -> m BulkPayoutResp
submitBulkPayout serviceConfig req = case serviceConfig of
  HdfcCbxConfig cfg -> HdfcCbx.submitBulkPayout cfg req
  JuspayConfig _ -> notABulkPartner "Juspay"
  StripeConfig _ -> notABulkPartner "Stripe"

checkBulkPayoutStatus :: (BulkFlowCtx m r) => PayoutServiceConfig -> BulkStatusCheckReq -> m BulkStatusCheckResp
checkBulkPayoutStatus serviceConfig req = case serviceConfig of
  HdfcCbxConfig cfg -> HdfcCbx.checkBulkPayoutStatus cfg req
  JuspayConfig _ -> notABulkPartner "Juspay"
  StripeConfig _ -> notABulkPartner "Stripe"

-- | The cadence to ask this partner about a submitted batch.
--
-- Total on purpose: callers schedule status checks without knowing which partner they are
-- talking to, so a partner that publishes no cadence yields the shared default rather than
-- an error. Sanitised here, at the single point every caller passes through, so no scheduler
-- has to defend against a hand-edited config value on its own.
bulkStatusCheckPlanOf :: PayoutServiceConfig -> BulkStatusCheckPlan
bulkStatusCheckPlanOf = \case
  HdfcCbxConfig cfg -> sanitizeBulkStatusCheckPlan (fromMaybe defaultBulkStatusCheckPlan cfg.bulkStatusCheckPlan)
  JuspayConfig _ -> defaultBulkStatusCheckPlan
  StripeConfig _ -> defaultBulkStatusCheckPlan

-- | What a bulk partner can do, or 'Nothing' when this partner has no bulk API at all.
--
-- Total on purpose, like 'bulkStatusCheckPlanOf': it is the single place that turns a partner's
-- own config into the partner-neutral capabilities every bulk stage works from, so adding a bulk
-- partner means adding one arm here and nothing in any caller.
bulkPartnerCapsOf :: PayoutServiceConfig -> Maybe BulkPartnerCaps
bulkPartnerCapsOf = \case
  config@(HdfcCbxConfig cfg) ->
    Just
      BulkPartnerCaps
        { partnerName = "HDFC_CBX",
          maxItemsPerBatch = cfg.maxItemsPerBatch,
          statusCheckPlan = bulkStatusCheckPlanOf config
        }
  JuspayConfig _ -> Nothing
  StripeConfig _ -> Nothing

-- | Recovers a partner batch reference after a submission timed out. Never resubmit in that
-- situation: the partner may well hold the batch already.
recoverBatchRef :: (BulkFlowCtx m r) => PayoutServiceConfig -> BatchRefRecoveryReq -> m BatchRefRecoveryResp
recoverBatchRef serviceConfig req = case serviceConfig of
  HdfcCbxConfig cfg -> HdfcCbx.recoverBatchRef cfg req
  JuspayConfig _ -> notABulkPartner "Juspay"
  StripeConfig _ -> notABulkPartner "Stripe"

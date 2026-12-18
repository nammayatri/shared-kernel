module Kernel.External.Payment.Interface.Stripe
  ( module Kernel.External.Payment.Interface.Stripe,
    module Reexport,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Kernel.External.Encryption
import qualified Kernel.External.Payment.Interface.Events.Types as Events
import Kernel.External.Payment.Interface.Types
import Kernel.External.Payment.Stripe.Config as Reexport
import qualified Kernel.External.Payment.Stripe.Flow as Stripe
import qualified Kernel.External.Payment.Stripe.Types as Stripe
import qualified Kernel.External.Payment.Stripe.Webhook as Stripe
import Kernel.Prelude
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Beckn.Ack
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Servant (RawByteString (..))
import Kernel.Utils.Common

createConnectAccount ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  ConnectAccountReq ->
  m ConnectAccountLinkResp
createConnectAccount config req = do
  when (req.businessType == Just Stripe.Company && isNothing req.companyDetails) $
    throwError $ InvalidRequest "Company business_type requires companyDetails"
  let url = config.url
  apiKey <- decrypt config.apiKey
  let (year', month, day) = toGregorian req.dateOfBirth
      dateOfBirth = Stripe.DateOfBirth {year = fromInteger year', ..}
  let accountReq = mkAccountReq dateOfBirth
  accountResp <- Stripe.createAccount url apiKey accountReq
  let accountId = accountResp.id
  let chargesEnabled = accountResp.charges_enabled
  let payoutsEnabled = accountResp.payouts_enabled
  let detailsSubmitted = accountResp.details_submitted
  when (req.businessType == Just Stripe.Company) $ do
    let personReq =
          Stripe.PersonReq
            { first_name = Just req.firstName,
              last_name = req.lastName,
              email = req.email,
              phone = Just req.mobileNumber,
              dob = Just dateOfBirth,
              address = req.address,
              id_number = req.idNumber
            }
    void $ Stripe.createPerson url apiKey accountId personReq
  let accountLinkReq = mkAccountLinkReq config req.returnUrlKey req.returnUrlHost accountId
  accountLinkResp <- Stripe.createAccountLink url apiKey accountLinkReq
  let accountUrl = accountLinkResp.url
  let accountUrlExpiry = posixSecondsToUTCTime accountLinkResp.expires_at
  let requirements = toRequirementsInfo <$> accountResp.requirements
  let futureRequirements = toRequirementsInfo <$> accountResp.future_requirements
  pure $ ConnectAccountLinkResp {..}
  where
    mkAccountReq :: Stripe.DateOfBirth -> Stripe.AccountsReq
    mkAccountReq dateOfBirth =
      let _type = Nothing
          country =
            case req.country of
              Context.India -> "IN"
              Context.USA -> "US"
              Context.France -> "FR"
              Context.Netherlands -> "NL"
              Context.Finland -> "FI"
              Context.Jordan -> "JO"
              Context.AnyCountry -> "US" -- fix later
          email = req.email
          controller =
            Just $
              Stripe.AccountController
                { fees = Just $ Stripe.AccountFees {payer = Stripe.AccountFeePayerAccount},
                  losses = Just $ Stripe.AccountLosses {payments = Stripe.AccountLossesPayerStripe},
                  requirement_collection = Just Stripe.AccountRquirementCollectorStripe,
                  stripe_dashboard = Just $ Stripe.AccountDashboard {_type = Stripe.AccountDashboardNone}
                }
          capabilities =
            Just $
              Stripe.AccountCapabilities
                { card_payments = Stripe.CardPayments {requested = True},
                  -- cashapp_payments = Stripe.CashAppPayments {requested = True}
                  transfers = Stripe.Transfers {requested = True}
                }
          settings =
            Just $
              Stripe.AccountSettings
                { payouts = Stripe.PayoutsSettings {debit_negative_balances = True, statement_descriptor = fromMaybe "Bridge Rideshare" config.statementDescriptor, schedule_interval = Just "manual"}
                }
          isCompany = req.businessType == Just Stripe.Company
          business_type = fromMaybe Stripe.Individual req.businessType
          individual =
            if isCompany
              then Nothing
              else
                Just $
                  Stripe.IndividualDetails
                    { first_name = req.firstName,
                      last_name = req.lastName,
                      dob = Just dateOfBirth,
                      address = req.address,
                      email = req.email,
                      id_number = req.idNumber,
                      phone = req.mobileNumber,
                      ssn_last_4 = req.ssnLast4
                    }
          company =
            if isCompany
              then
                req.companyDetails <&> \cd ->
                  Stripe.CompanyDetails
                    { name = cd.name,
                      tax_id = cd.taxId,
                      vat_id = cd.vatId,
                      address = cd.address
                    }
              else Nothing
          default_business_profile =
            Just $
              Stripe.BusinessProfile
                { mcc = Just "4121",
                  product_description = Just "Rideshare driver",
                  support_phone = Just "7605636815", -- dummy number
                  url = Just "https://bridge.cab",
                  support_address =
                    Just $
                      Stripe.BusinessSupportAddress
                        { city = Just "St. Louis Park",
                          country = Just "US",
                          line1 = Just "Suite 100, 1650, West End Blvd",
                          line2 = Nothing,
                          postal_code = Just "55416",
                          state = Just "MN"
                        }
                }
          business_profile = config.businessProfile <|> default_business_profile
       in Stripe.AccountsReq {..}

retryAccountLink ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  RetryAccountLinkReq ->
  m RetryAccountLink
retryAccountLink config req = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  let accountId = req.accountId
  let accountLinkReq = mkAccountLinkReq config req.returnUrlKey req.returnUrlHost accountId
  accountLinkResp <- Stripe.createAccountLink url apiKey accountLinkReq
  let accountUrlExpiry = posixSecondsToUTCTime accountLinkResp.expires_at
  let accountUrl = accountLinkResp.url
  pure $ RetryAccountLink {..}

getAccount ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  Stripe.AccountId ->
  m ConnectAccountStatusResp
getAccount config accountId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  accountResp <- Stripe.getAccount url apiKey accountId
  let chargesEnabled = accountResp.charges_enabled
  let payoutsEnabled = accountResp.payouts_enabled
  let detailsSubmitted = accountResp.details_submitted
  let requirements = toRequirementsInfo <$> accountResp.requirements
  let futureRequirements = toRequirementsInfo <$> accountResp.future_requirements
  let mbBankAccount = pickBankAccount accountResp.external_accounts
  let bankName = mbBankAccount >>= (.bank_name)
  let bankAccountLast4 = mbBankAccount >>= (.last4)
  pure $ ConnectAccountStatusResp {..}
  where
    pickBankAccount mbExternalAccounts = do
      externalAccounts <- mbExternalAccounts
      let bankAccounts = filter (\acc -> acc._object == "bank_account") externalAccounts._data
          defaultOnes = filter (\acc -> acc.default_for_currency == Just True) bankAccounts
      listToMaybe (defaultOnes <> bankAccounts)

toRequirementsInfo :: Stripe.Requirements -> RequirementsInfo
toRequirementsInfo Stripe.Requirements {..} =
  RequirementsInfo
    { currentlyDue = currently_due,
      pastDue = past_due,
      eventuallyDue = eventually_due,
      pendingVerification = pending_verification,
      requirementErrors = errors,
      disabledReason = disabled_reason,
      currentDeadline = posixSecondsToUTCTime <$> current_deadline,
      alternatives = fmap (map toRequirementAlternative) alternatives
    }

toRequirementAlternative :: Stripe.Alternative -> RequirementAlternative
toRequirementAlternative Stripe.Alternative {..} =
  RequirementAlternative
    { alternativeFieldsDue = alternative_fields_due,
      originalFieldsDue = original_fields_due
    }

createCustomer ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  CreateCustomerReq ->
  m CreateCustomerResp
createCustomer config req = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  let customerReq = mkCustomerReq req
  customerResp <- Stripe.createCustomer url apiKey customerReq
  let customerId = customerResp.id
  let clientAuthToken = Nothing
  let clientAuthTokenExpiry = Nothing
  return $ CreateCustomerResp {..}
  where
    mkCustomerReq :: CreateCustomerReq -> Stripe.CustomerReq
    mkCustomerReq CreateCustomerReq {..} = do
      Stripe.CustomerReq
        { email = fromMaybe "User@gmail.com" email,
          name = fromMaybe "User" name,
          payment_method = Nothing,
          source = Nothing,
          phone = Just phone
        }

getCustomer ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  CustomerId ->
  m CreateCustomerResp
getCustomer config customerId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  customerResp <- Stripe.getCustomer url apiKey customerId
  pure
    CreateCustomerResp
      { customerId = customerResp.id,
        clientAuthToken = Nothing,
        clientAuthTokenExpiry = Nothing
      }

createEphemeralKeys ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  CustomerId ->
  m Text
createEphemeralKeys config customerId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  let ephemeralKeysReq = Stripe.EphemeralKeysReq {customer = customerId}
  ephemeralKeysResp <- Stripe.createEphemeralKeys url apiKey ephemeralKeysReq
  return ephemeralKeysResp.secret

getCardList ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  CustomerId ->
  m CustomerCardListResp
getCardList config customerId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  paymentMethodListResp <- Stripe.getPaymentMethodList url apiKey customerId
  let cards = map mkCard paymentMethodListResp._data
  return cards
  where
    mkCard :: Stripe.PaymentMethod -> CustomerCard
    mkCard paymentMethod =
      CustomerCard
        { cardId = paymentMethod.id,
          expMonth = paymentMethod.card.exp_month,
          expYear = paymentMethod.card.exp_year,
          last4 = paymentMethod.card.last4,
          brand = paymentMethod.card.brand,
          country = paymentMethod.card.country,
          funding = paymentMethod.card.funding
        }

deleteCard ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  PaymentMethodId ->
  m ()
deleteCard config paymentMethodId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  void $ Stripe.detachPaymentMethod url apiKey paymentMethodId

-- | Resolve the routing actually used for a charge, folding the per-request choice together with the
--   service config. The config's @transferPaymentToConnectedAccount = Just False@ is the older,
--   merchant-wide way of asking for the same thing, so it still wins; otherwise the caller decides.
--
--   Everything downstream of charge creation (capture, increment, refund) must be driven by this
--   result rather than by either input on its own — that is why the value is persisted on the order.
effectiveChargeRouting :: StripeCfg -> Maybe ChargeRouting -> ChargeRouting
effectiveChargeRouting config requested = case config.chargeDestination of
  -- Direct charges are created on the connected account and always carry on_behalf_of and
  -- transfer_data, so platform-only has no meaning there and the request is deliberately ignored.
  -- Reporting DestinationCharge keeps the persisted value honest about what was actually sent.
  ConnectedAccount -> DestinationCharge
  Platform -> case (config.transferPaymentToConnectedAccount, requested) of
    (Just False, _) -> PlatformOnlyCharge
    (_, Just PlatformOnlyCharge) -> PlatformOnlyCharge
    _ -> DestinationCharge

createPaymentIntent ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  CreatePaymentIntentReq ->
  m CreatePaymentIntentResp
createPaymentIntent config req = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  case config.chargeDestination of
    -- Platform receives payment, transfers to driver (Destination Charges)
    Platform -> createPlatformCharge url apiKey req
    -- Driver receives payment directly (Direct Charges)
    ConnectedAccount -> createConnectedAccountCharge url apiKey req
  where
    -- Platform Charge: No cloning, no on_behalf_of
    createPlatformCharge url apiKey CreatePaymentIntentReq {amount = amountInUsd, ..} = do
      let paymentIntentReq = mkPlatformPaymentIntentReq
      paymentIntentResp <- createPaymentIntentWithIncrementalAuthFallback url apiKey paymentIntentReq
      let paymentIntentId = paymentIntentResp.id
      let clientSecret = paymentIntentResp.client_secret
      let status = paymentIntentResp.status
      return $ CreatePaymentIntentResp {..}
      where
        mkPlatformPaymentIntentReq :: Stripe.PaymentIntentReq
        mkPlatformPaymentIntentReq =
          let amountInCents = eurToCents amountInUsd
              payment_method = paymentMethod -- Use original payment method (NO cloning)
              receipt_email = receiptEmail
              on_behalf_of = Nothing -- OMIT for platform charges
              -- PlatformOnlyCharge omits both: Stripe rejects an application fee on an intent that
              -- has no transfer_data, so these two must be set and cleared together.
              (transfer_data, application_fee_amount) = case effectiveChargeRouting config chargeRouting of
                PlatformOnlyCharge -> (Nothing, Nothing)
                DestinationCharge -> (Just $ Stripe.TransferData {destination = driverAccountId}, Just $ eurToCents applicationFeeAmount)
              confirm = True
              description = Nothing
              setup_future_usage = Just Stripe.FutureUsageOffSession -- off_session: enables SCA exemption for saved cards
              capture_method = Stripe.ManualCaptureMethod
              confirmation_method = Stripe.AutomaticConfirmationMethod
              use_stripe_sdk = True
              return_url = showBaseUrl config.returnUrl
              metadata = Metadata {order_short_id = Just orderShortId, order_id = Nothing, refunds_id = Nothing}
              request_incremental_authorization = config.requestIncrementalAuthorization
           in Stripe.PaymentIntentReq {amount = amountInCents, ..}

    -- Connected Account Charge: Clone payment method, use on_behalf_of
    createConnectedAccountCharge url apiKey reqData = do
      -- Clone the payment method to the driver's connected account
      let clonePaymentMethodReq = Stripe.ClonePaymentMethodReq {payment_method = reqData.paymentMethod, customer = reqData.customer}
      clonedPMRes <- Stripe.clonePaymentMethod url apiKey reqData.driverAccountId clonePaymentMethodReq
      -- use cloned paymentMethodId to create paymentIntent
      let paymentIntentReq = mkPaymentIntentReq clonedPMRes.id reqData
      paymentIntentResp <- createPaymentIntentWithIncrementalAuthFallback url apiKey paymentIntentReq
      let paymentIntentId = paymentIntentResp.id
      let clientSecret = paymentIntentResp.client_secret
      let status = paymentIntentResp.status
      return $ CreatePaymentIntentResp {..}
      where
        mkPaymentIntentReq :: PaymentMethodId -> CreatePaymentIntentReq -> Stripe.PaymentIntentReq
        mkPaymentIntentReq clonedPaymentMethodId CreatePaymentIntentReq {amount = amountInUsd, ..} = do
          let application_fee_amount = Just $ usdToCents applicationFeeAmount
          let amountInCents = usdToCents amountInUsd
          let payment_method = clonedPaymentMethodId
          let receipt_email = receiptEmail
          let on_behalf_of = Just driverAccountId
          let transfer_data = Just $ Stripe.TransferData {destination = driverAccountId}
          let confirm = True
          let description = Nothing
          let setup_future_usage = Just Stripe.FutureUsageOffSession -- off_session: enables SCA exemption for saved cards
          let capture_method = Stripe.ManualCaptureMethod
          let confirmation_method = Stripe.AutomaticConfirmationMethod
          let use_stripe_sdk = True
          let return_url = showBaseUrl config.returnUrl
          let metadata = Metadata {order_short_id = Just orderShortId, order_id = Nothing, refunds_id = Nothing}
          let request_incremental_authorization = config.requestIncrementalAuthorization
          Stripe.PaymentIntentReq {amount = amountInCents, ..}

-- | Stripe rejects the intent when the account isn't enabled for incremental authorization
--   ("if_available" only covers the card), so retry once without it instead of failing the booking.
createPaymentIntentWithIncrementalAuthFallback ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  BaseUrl ->
  Text ->
  Stripe.PaymentIntentReq ->
  m Stripe.PaymentIntentObject
createPaymentIntentWithIncrementalAuthFallback url apiKey req
  | isNothing req.request_incremental_authorization = create req
  | otherwise =
    withTryCatch "createPaymentIntent" (create req) >>= \case
      Right resp -> pure resp
      Left err -> case fromException @Stripe.StripeError err of
        Just (Stripe.InvalidRequestError info) -> do
          logWarning $ "Retrying payment intent without incremental authorization (check requestIncrementalAuthorization in Stripe config): " <> show info
          create req {Stripe.request_incremental_authorization = Nothing}
        _ -> throwM err
  where
    create = Stripe.createPaymentIntent url apiKey

createSetupIntent ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  CustomerId ->
  m CreateSetupIntentResp
createSetupIntent config customerId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  let setupIntentReq = mkSetupIntentReq
  setupIntentResp <- Stripe.createSetupIntent url apiKey setupIntentReq
  let setupIntentId = setupIntentResp.id
  let clientSecret = setupIntentResp.client_secret
  let status = setupIntentResp.status
  return $ CreateSetupIntentResp {..}
  where
    mkSetupIntentReq :: Stripe.SetupIntentReq
    mkSetupIntentReq = do
      let automatic_payment_methods = Stripe.AutomaticPaymentMethods {enabled = True, allow_redirects = Stripe.NeverRedirect}
      let confirm = False
      let customer = customerId
      let description = Nothing
      let usage = Just Stripe.FutureUsageOffSession -- off_session: triggers 3DS upfront during card setup for future off-session payments
      let payment_method = Nothing
      let use_stripe_sdk = True
      Stripe.SetupIntentReq {..}

cancelPaymentIntent ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  PaymentIntentId ->
  m CreatePaymentIntentResp
cancelPaymentIntent config paymentIntentId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  paymentIntentResp <- Stripe.cancelPaymentIntent url apiKey paymentIntentId
  let clientSecret = paymentIntentResp.client_secret
  let status = paymentIntentResp.status
  return $ CreatePaymentIntentResp {..}

updatePaymentMethodInIntent ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  PaymentIntentId ->
  PaymentMethodId ->
  m ()
updatePaymentMethodInIntent config paymentIntentId paymentMethodId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  let confirmPaymentIntentReq = Stripe.ConfirmPaymentIntentReq {payment_method = paymentMethodId}
  void $ Stripe.confirmPaymentIntent url apiKey paymentIntentId confirmPaymentIntentReq

getCard ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  PaymentMethodId ->
  CustomerId ->
  m CustomerCard
getCard config paymentMethodId customerId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  cardObjectResp <- Stripe.getCard url apiKey customerId paymentMethodId
  let card = mkCard cardObjectResp
  return card
  where
    mkCard :: Stripe.CardObject -> CustomerCard
    mkCard cardObject =
      CustomerCard
        { cardId = cardObject.id,
          expMonth = cardObject.exp_month,
          expYear = cardObject.exp_year,
          last4 = cardObject.last4,
          brand = cardObject.brand,
          country = cardObject.country,
          funding = cardObject.funding
        }

getPaymentIntent ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  PaymentIntentId ->
  m CreatePaymentIntentResp
getPaymentIntent config paymentIntentId = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  paymentIntentResp <- Stripe.getPaymentIntent url apiKey paymentIntentId
  let clientSecret = paymentIntentResp.client_secret
  let status = paymentIntentResp.status
  return $ CreatePaymentIntentResp {..}

capturePaymentIntent ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  PaymentIntentId ->
  HighPrecMoney ->
  -- | 'Nothing' for an intent created without @transfer_data@ — see 'Stripe.CapturePaymentIntentReq'.
  Maybe HighPrecMoney ->
  m ()
capturePaymentIntent config paymentIntentId amount applicationFeeAmount = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  let amount_to_capture = usdToCents amount
  let application_fee_amount = usdToCents <$> applicationFeeAmount
  let req = Stripe.CapturePaymentIntentReq {..}
  void $ Stripe.capturePaymentIntent url apiKey paymentIntentId req

updateAmountInPaymentIntent ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  PaymentIntentId ->
  HighPrecMoney ->
  -- | 'Nothing' for an intent created without @transfer_data@ — see 'Stripe.CapturePaymentIntentReq'.
  Maybe HighPrecMoney ->
  m ()
updateAmountInPaymentIntent config paymentIntentId amount_ applicationFeeAmount = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  let amount = usdToCents amount_
  let application_fee_amount = usdToCents <$> applicationFeeAmount
  let req = Stripe.IncrementAuthorizationReq {..}
  void $ Stripe.incrementAuthorizationPaymentIntent url apiKey paymentIntentId req

resolveReturnUrl :: StripeCfg -> Maybe Text -> Maybe Text -> BaseUrl
resolveReturnUrl config mbKey mbHost =
  onCallerHost config mbHost $
    fromMaybe config.returnUrl $ do
      key <- mbKey
      urls <- config.returnUrls
      M.lookup key urls

-- | Moves a URL onto the caller's host only when that host already appears in the Stripe config, so no other site can be reached.
onCallerHost :: StripeCfg -> Maybe Text -> BaseUrl -> BaseUrl
onCallerHost config mbHost url =
  maybe url (\host -> url {baseUrlHost = host}) $ do
    callerHost <- mbHost
    find ((== T.toLower callerHost) . T.toLower . T.pack) configuredHosts
  where
    configuredHosts = baseUrlHost <$> (config.returnUrl : config.refreshUrl : maybe [] M.elems config.returnUrls)

mkAccountLinkReq :: StripeCfg -> Maybe Text -> Maybe Text -> Stripe.AccountId -> Stripe.AccountLinkReq
mkAccountLinkReq config mbReturnUrlKey mbReturnUrlHost accountId =
  let account = accountId
      refresh_url = showBaseUrl $ onCallerHost config mbReturnUrlHost config.refreshUrl
      return_url = showBaseUrl $ resolveReturnUrl config mbReturnUrlKey mbReturnUrlHost
      _type = Stripe.AccountOnboarding
      collection_options =
        Just $
          Stripe.CollectionOptions
            { fields = Stripe.CurrentlyDue,
              future_requirements = Stripe.Omit
            }
   in Stripe.AccountLinkReq {..}

-- TODO: Do it properly later for other currencies as well

-- | Convert USD to cents
usdToCents :: HighPrecMoney -> Int
usdToCents (HighPrecMoney money) = round $ money * 100

eurToCents :: HighPrecMoney -> Int
eurToCents (HighPrecMoney money) = round $ money * 100

-- | Convert cents to USD
centsToUsd :: Int -> HighPrecMoney
centsToUsd cents = HighPrecMoney $ (toRational cents / 100)

serviceEventWebhook ::
  ( EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  PaymentServiceConfig ->
  (Id Stripe.Event -> m Bool) ->
  (Events.ServiceEventResp -> Text -> m AckResponse) ->
  Maybe Text ->
  RawByteString ->
  m AckResponse
serviceEventWebhook paymentConfig checkDuplicatedEvent serviceEventHandler mbSigHeader rawBytes = do
  Stripe.serviceEventWebhook paymentConfig checkDuplicatedEvent (\resp respDump -> buildServiceEventResp resp >>= flip serviceEventHandler respDump) mbSigHeader rawBytes

buildServiceEventResp :: (MonadThrow m, Log m) => Stripe.WebhookReq -> m Events.ServiceEventResp
buildServiceEventResp Stripe.WebhookReq {..} = do
  eventData <- buildEventObject _type _data._object
  pure
    Events.ServiceEventResp
      { id,
        apiVersion = api_version,
        createdAt = posixSecondsToUTCTime created,
        eventData,
        livemode,
        pendingWebhooks = pending_webhooks,
        eventType = _type,
        ..
      }

buildEventObject :: (MonadThrow m, Log m) => Stripe.EventType -> Stripe.StripeObject -> m Events.EventObject
buildEventObject eventType stripeObject = case (eventType, stripeObject) of
  (Stripe.PaymentIntentSucceeded, Stripe.ObjectPaymentIntent obj) -> pure $ Events.PaymentIntentSucceededEvent $ mkPaymentIntentObject obj
  (Stripe.PaymentIntentPaymentFailed, Stripe.ObjectPaymentIntent obj) -> pure $ Events.PaymentIntentPaymentFailedEvent $ mkPaymentIntentObject obj
  (Stripe.PaymentIntentProcessing, Stripe.ObjectPaymentIntent obj) -> pure $ Events.PaymentIntentProcessingEvent $ mkPaymentIntentObject obj
  (Stripe.PaymentIntentCanceled, Stripe.ObjectPaymentIntent obj) -> pure $ Events.PaymentIntentCanceledEvent $ mkPaymentIntentObject obj
  (Stripe.PaymentIntentCreated, Stripe.ObjectPaymentIntent obj) -> pure $ Events.PaymentIntentCreatedEvent $ mkPaymentIntentObject obj
  (Stripe.PaymentIntentRequiresAction, Stripe.ObjectPaymentIntent obj) -> pure $ Events.PaymentIntentRequiresActionEvent $ mkPaymentIntentObject obj
  (Stripe.SetupIntentSucceeded, Stripe.ObjectSetupIntent obj) -> pure $ Events.SetupIntentSucceededEvent $ mkSetupIntentObject obj
  (Stripe.SetupIntentSetupFailed, Stripe.ObjectSetupIntent obj) -> pure $ Events.SetupIntentSetupFailedEvent $ mkSetupIntentObject obj
  (Stripe.SetupIntentCanceled, Stripe.ObjectSetupIntent obj) -> pure $ Events.SetupIntentCanceledEvent $ mkSetupIntentObject obj
  (Stripe.SetupIntentCreated, Stripe.ObjectSetupIntent obj) -> pure $ Events.SetupIntentCreatedEvent $ mkSetupIntentObject obj
  (Stripe.SetupIntentRequiresAction, Stripe.ObjectSetupIntent obj) -> pure $ Events.SetupIntentRequiresActionEvent $ mkSetupIntentObject obj
  (Stripe.ChargeSucceeded, Stripe.ObjectCharge obj) -> pure $ Events.ChargeSucceededEvent $ mkChargeObject obj
  (Stripe.ChargeFailed, Stripe.ObjectCharge obj) -> pure $ Events.ChargeFailedEvent $ mkChargeObject obj
  (Stripe.ChargeRefunded, Stripe.ObjectCharge obj) -> pure $ Events.ChargeRefundedEvent $ mkChargeObject obj
  (Stripe.ChargeDisputeCreated, Stripe.ObjectCharge obj) -> pure $ Events.ChargeDisputeCreatedEvent $ mkChargeObject obj
  (Stripe.ChargeDisputeClosed, Stripe.ObjectCharge obj) -> pure $ Events.ChargeDisputeClosedEvent $ mkChargeObject obj
  (Stripe.ChargeRefundUpdated, Stripe.ObjectRefund obj) -> pure $ Events.ChargeRefundUpdatedEvent $ mkGetRefundResp obj
  (Stripe.RefundCreated, Stripe.ObjectRefund obj) -> pure $ Events.RefundCreatedEvent $ mkGetRefundResp obj
  (Stripe.RefundUpdated, Stripe.ObjectRefund obj) -> pure $ Events.RefundUpdatedEvent $ mkGetRefundResp obj
  (Stripe.RefundFailed, Stripe.ObjectRefund obj) -> pure $ Events.RefundFailedEvent $ mkGetRefundResp obj
  (Stripe.CustomEvent eventName, Stripe.CustomObject _objectName _obj) -> pure $ Events.CustomEvent eventName
  (_, _) -> throwError (InvalidRequest $ "Invalid object: " <> Stripe.getObjectType stripeObject <> "found for event:" <> Stripe.eventTypeToText eventType)

mkPaymentIntentObject :: Stripe.PaymentIntent -> Events.PaymentIntent
mkPaymentIntentObject Stripe.PaymentIntent {..} =
  Events.PaymentIntent
    { paymentIntentId = id,
      orderShortId = metadata >>= (.order_short_id),
      amount = centsToUsd amount,
      amountCapturable = centsToUsd amount_capturable,
      amountReceived = centsToUsd amount_received,
      applicationFeeAmount = centsToUsd <$> application_fee_amount,
      automaticPaymentMethods = castAutomaticPaymentMethods <$> automatic_payment_methods,
      canceledAt = posixSecondsToUTCTime <$> canceled_at,
      cancellationReason = cancellation_reason,
      captureMethod = capture_method,
      clientSecret = client_secret,
      confirmationMethod = confirmation_method,
      createdAt = posixSecondsToUTCTime created,
      lastPaymentError = last_payment_error,
      latestCharge = latest_charge,
      nextAction = next_action,
      onBehalfOf = on_behalf_of,
      paymentMethod = payment_method,
      paymentMethodOptions = payment_method_options,
      paymentMethodTypes = payment_method_types,
      receiptEmail = receipt_email,
      setupFutureUsage = setup_future_usage,
      transferGroup = transfer_group,
      ..
    }

castAutomaticPaymentMethods :: Stripe.AutomaticPaymentMethods -> Events.AutomaticPaymentMethods
castAutomaticPaymentMethods Stripe.AutomaticPaymentMethods {..} =
  Events.AutomaticPaymentMethods
    { allowRedirects = allow_redirects,
      ..
    }

mkSetupIntentObject :: Stripe.SetupIntent -> Events.SetupIntent
mkSetupIntentObject Stripe.SetupIntent {..} =
  Events.SetupIntent
    { automaticPaymentMethods = castAutomaticPaymentMethods <$> automatic_payment_methods,
      cancellationReason = cancellation_reason,
      clientSecret = client_secret,
      createdAt = posixSecondsToUTCTime created,
      flowDirections = flow_directions,
      lastSetupError = last_setup_error,
      latestAttempt = latest_attempt,
      nextAction = next_action,
      onBehalfOf = on_behalf_of,
      paymentMethod = payment_method,
      paymentMethodOptions = castPaymentMethodOptions <$> payment_method_options,
      paymentMethodTypes = payment_method_types,
      singleUseMandate = single_use_mandate,
      ..
    }

castPaymentMethodOptions :: Stripe.PaymentMethodOptions -> Events.PaymentMethodOptions
castPaymentMethodOptions Stripe.PaymentMethodOptions {..} =
  Events.PaymentMethodOptions
    { acssDebit = castACSSDebit <$> acss_debit
    }

castACSSDebit :: Stripe.ACSSDebit -> Events.ACSSDebit
castACSSDebit Stripe.ACSSDebit {..} =
  Events.ACSSDebit
    { mandateOptions = castMandateOptions mandate_options,
      verificationMethod = verification_method,
      ..
    }

castMandateOptions :: Stripe.MandateOptions -> Events.MandateOptions
castMandateOptions Stripe.MandateOptions {..} =
  Events.MandateOptions
    { intervalDescription = interval_description,
      paymentSchedule = payment_schedule,
      transactionType = transaction_type
    }

mkChargeObject :: Stripe.Charge -> Events.Charge
mkChargeObject Stripe.Charge {..} =
  Events.Charge
    { chargeId = id,
      orderShortId = metadata >>= (.order_short_id),
      amount = centsToUsd amount,
      amountCaptured = centsToUsd amount_captured,
      amountRefunded = centsToUsd amount_refunded,
      applicationFeeAmount = centsToUsd <$> application_fee_amount,
      balanceTransaction = balance_transaction,
      calculatedStatementDescriptor = calculated_statement_descriptor,
      createdAt = posixSecondsToUTCTime created,
      failureCode = failure_code,
      failureMessage = failure_message,
      fraudDetails = fraud_details,
      paymentIntentId = payment_intent,
      paymentMethod = payment_method,
      networkTransactionId = payment_method_details >>= (.card) >>= (.network_transaction_id),
      receiptEmail = receipt_email,
      receiptUrl = receipt_url,
      ..
    }

createRefund ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  CreateRefundReq ->
  m CreateRefundResp
createRefund config req = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  case config.chargeDestination of
    -- Platform receives payment, transfers to driver (Destination Charges)
    Platform -> createPlatformRefund url apiKey
    -- Driver receives payment directly (Direct Charges)
    ConnectedAccount -> createConnectedAccountRefund url apiKey
  where
    -- Platform Charge: never reverse the transfer. When the driver bears a refund, the
    -- caller settles it against the driver's future payout via its own ledger; a Stripe
    -- reverse_transfer on top would claw the same money back twice.
    --
    -- A platform-only charge has no transfer and no application fee, so both parameters must be
    -- omitted entirely rather than sent as False — Stripe rejects them outright on such a charge.
    createPlatformRefund url apiKey = do
      let reverseTransfer = case req.chargeRouting of
            Just PlatformOnlyCharge -> Nothing
            _ -> Just False
          refundReq = mkRefundReq req reverseTransfer
      mkRefundResp <$> Stripe.createRefund url apiKey Nothing refundReq

    -- Connected Account Charge: Need to send driver account id in header
    createConnectedAccountRefund url apiKey = do
      let reverseTransfer = Nothing
          refundReq = mkRefundReq req reverseTransfer
      mkRefundResp <$> Stripe.createRefund url apiKey (Just req.driverAccountId) refundReq

    mkRefundReq :: CreateRefundReq -> Maybe Bool -> Stripe.RefundReq
    mkRefundReq CreateRefundReq {amount = amountInUsd, ..} reverse_transfer =
      let charge = Nothing
          payment_intent = Just req.paymentIntentId
          amountInCents = eurToCents <$> amountInUsd
          metadata = Metadata {order_short_id = Just orderShortId, order_id = Just orderId, refunds_id = Just refundsId}
          refund_application_fee = req.refundApplicationFee
          instructions_email = req.email
       in Stripe.RefundReq {amount = amountInCents, reason = Just Stripe.REQUESTED_BY_CUSTOMER, ..}

    mkRefundResp :: Stripe.RefundObject -> CreateRefundResp
    mkRefundResp Stripe.RefundObject {..} =
      CreateRefundResp {status = castRefundStatus status, amount = centsToUsd amount, errorCode = failure_reason, reference = destination_details >>= (.reference), referenceType = destination_details >>= (.reference_type), ..}

castRefundStatus :: Stripe.RefundStatus -> RefundStatus
castRefundStatus = \case
  Stripe.REFUND_SUCCEEDED -> REFUND_SUCCESS
  Stripe.REFUND_PENDING -> REFUND_PENDING
  Stripe.REFUND_FAILED -> REFUND_FAILURE
  Stripe.REFUND_CANCELED -> REFUND_CANCELED
  Stripe.REFUND_REQUIRES_ACTION -> REFUND_REQUIRES_ACTION

getRefund ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  GetRefundReq ->
  m GetRefundResp
getRefund config req = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  case config.chargeDestination of
    Platform -> mkGetRefundResp <$> Stripe.getRefund url apiKey Nothing req.id
    ConnectedAccount -> mkGetRefundResp <$> Stripe.getRefund url apiKey (Just req.driverAccountId) req.id

cancelRefund ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  StripeCfg ->
  CancelRefundReq ->
  m CancelRefundResp
cancelRefund config req = do
  let url = config.url
  apiKey <- decrypt config.apiKey
  case config.chargeDestination of
    Platform -> mkGetRefundResp <$> Stripe.cancelRefund url apiKey Nothing req.id
    ConnectedAccount -> mkGetRefundResp <$> Stripe.cancelRefund url apiKey (Just req.driverAccountId) req.id

mkGetRefundResp :: Stripe.RefundObject -> GetRefundResp
mkGetRefundResp Stripe.RefundObject {..} =
  GetRefundResp
    { id,
      orderShortId = metadata >>= (.order_short_id),
      orderId = metadata >>= (.order_id),
      refundsId = metadata >>= (.refunds_id),
      paymentIntentId = payment_intent,
      amount = centsToUsd amount,
      currency = readMaybe . T.unpack $ T.toUpper currency,
      status = castRefundStatus status,
      errorCode = failure_reason,
      reference = destination_details >>= (.reference),
      referenceType = destination_details >>= (.reference_type)
    }

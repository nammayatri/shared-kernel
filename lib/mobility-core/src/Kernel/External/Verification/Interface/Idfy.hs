{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.External.Verification.Interface.Idfy
  ( module Reexport,
    verifyDLAsync,
    verifyRCAsync,
    verifyPanAsync,
    verifyGstAsync,
    verifyBankAccountAsync,
    verifyPanAadhaarLinkAsync,
    verifyUdyamAadhaarAsync,
    verifyCRCAsync,
    validateImage,
    extractRCImage,
    extractUdyogAadhaarAsync,
    extractDLImage,
    extractPanImage,
    extractGSTImage,
    extractAadhaarImage,
    getTask,
    convertDLOutputToDLVerificationOutput,
    convertRCOutputToRCVerificationResponse,
    nameCompare,
    faceCompare,
    convertPanOutputToPanVerification,
    convertGstOutputToGstVerification,
    convertBankAccountOutputToBankAccountVerification,
    convertPanAadhaarLinkOutputToPanAadhaarLinkVerification,
    convertUdyamAadhaarOutputToUdyamAadhaarVerification,
    convertUdyogAadhaarOutputToUdyogAadhaarVerification,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Text as T
import Data.Time.Format
import Kernel.External.Encryption
import Kernel.External.Verification.Idfy.Auth as Reexport
import qualified Kernel.External.Verification.Idfy.Client as Idfy
import Kernel.External.Verification.Idfy.Config as Reexport
import Kernel.External.Verification.Idfy.Flow as Reexport
import Kernel.External.Verification.Idfy.Types as Reexport
import qualified Kernel.External.Verification.Idfy.Types.Request as Idfy
import qualified Kernel.External.Verification.Idfy.Types.Response as Idfy
import Kernel.External.Verification.Interface.Types
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Common
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Utils.Error.Throwing
import Kernel.Utils.Servant.Client

buildIdfyRequest :: MonadGuid m => Text -> a -> m (Idfy.IdfyRequest a)
buildIdfyRequest driverId a = do
  task_id <- generateGUID
  let group_id = driverId
  pure
    Idfy.IdfyRequest
      { _data = a,
        ..
      }

verifyDLAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  VerifyDLReq ->
  m VerifyDLResp
verifyDLAsync cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let dobDay = T.pack $ formatTime defaultTimeLocale "%F" req.dateOfBirth
  let reqData =
        Idfy.DLVerificationData
          { id_number = req.dlNumber,
            date_of_birth = dobDay
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  idfySuccess <- Idfy.verifyDLAsync apiKey accountId url idfyReq
  pure $ AsyncDLResp $ VerifyAsyncResp {requestId = idfySuccess.request_id, requestor = VT.Idfy, transactionId = Nothing}

verifyPanAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  VerifyPanAsyncReq ->
  m VerifyPanAsyncResp
verifyPanAsync cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let dobDay = T.pack $ formatTime defaultTimeLocale "%F" req.dateOfBirth
  let reqData =
        Idfy.PanVerificationData
          { id_number = req.panNumber,
            full_name = req.fullName,
            dob = dobDay
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  idfySuccess <- Idfy.verifyPanAsync apiKey accountId url idfyReq
  pure $ VerifyAsyncResp {requestId = idfySuccess.request_id, requestor = VT.Idfy, transactionId = Nothing}

verifyGstAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  VerifyGstAsyncReq ->
  m VerifyGstAsyncResp
verifyGstAsync cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.GstVerificationData
          { gstin = req.gstNumber,
            filing_details = req.filingDetails,
            e_invoice_details = req.eInvoiceDetails
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  idfySuccess <- Idfy.verifyGstAsync apiKey accountId url idfyReq
  pure $ VerifyAsyncResp {requestId = idfySuccess.request_id, requestor = VT.Idfy, transactionId = Nothing}

verifyBankAccountAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  VerifyBankAccountAsyncReq ->
  m VerifyBankAccountAsyncResp
verifyBankAccountAsync cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.BankAccountVerificationData
          { bank_account_no = req.bankAccountNo,
            bank_ifsc_code = req.bankIfscCode,
            nf_verification = req.nfVerification
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  idfySuccess <- Idfy.verifyBankAccountAsync apiKey accountId url idfyReq
  pure $ VerifyAsyncResp {requestId = idfySuccess.request_id, requestor = VT.Idfy, transactionId = Nothing}

verifyPanAadhaarLinkAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  VerifyPanAadhaarLinkAsyncReq ->
  m VerifyPanAadhaarLinkAsyncResp
verifyPanAadhaarLinkAsync cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.PanAadhaarLinkData
          { pan_number = req.panNumber,
            aadhaar_number = req.aadhaarNumber
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  idfySuccess <- Idfy.verifyPanAadhaarLinkAsync apiKey accountId url idfyReq
  pure $ VerifyAsyncResp {requestId = idfySuccess.request_id, requestor = VT.Idfy, transactionId = Nothing}

verifyUdyamAadhaarAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  VerifyUdyamAadhaarAsyncReq ->
  m VerifyUdyamAadhaarAsyncResp
verifyUdyamAadhaarAsync cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.UdyamAadhaarData
          { uam_number = req.uamNumber
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  idfySuccess <- Idfy.verifyUdyamAadhaarAsync apiKey accountId url idfyReq
  pure $ VerifyAsyncResp {requestId = idfySuccess.request_id, requestor = VT.Idfy, transactionId = Nothing}

verifyCRCAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  VerifyCRCReq ->
  m VerifyCRCAsyncResp
verifyCRCAsync cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.CRCVerificationData
          { entity_type = VT.crcEntityTypeToText req.entityType,
            entity_type_details =
              Idfy.CRCEntityDetails
                { name = req.name,
                  father_name = req.fatherName,
                  dob = req.dob,
                  address = req.address,
                  pan_number = req.panNumber
                }
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  idfySuccess <- Idfy.verifyCRCAsync apiKey accountId url idfyReq
  pure $ VerifyAsyncResp {requestId = idfySuccess.request_id, requestor = VT.Idfy, transactionId = Nothing}

verifyRCAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  VerifyRCReq ->
  m VerifyRCResp
verifyRCAsync cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.RCVerificationData
          { rc_number = req.rcNumber,
            _a = Nothing
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  idfySuccess <- Idfy.verifyRCAsync apiKey accountId url idfyReq
  pure $ AsyncResp VerifyAsyncResp {requestId = idfySuccess.request_id, requestor = VT.Idfy, transactionId = Nothing}

validateImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  ValidateImageReq ->
  m ValidateImageResp
validateImage cfg req = do
  -- skipping validation for rc as validation not available in idfy
  case req.imageType of
    DriverLicense -> do
      let url = cfg.url
      apiKey <- decrypt cfg.apiKey
      accountId <- decrypt cfg.accountId
      let reqData =
            Idfy.ValidateRequest
              { document1 = req.image,
                doc_type = getDocType req.imageType
              }
      idfyReq <- buildIdfyRequest req.driverId reqData
      resp <- Idfy.validateImage apiKey accountId url idfyReq
      pure $ mkValidateImageResp resp
    VehicleRegistrationCertificate -> return validationNotAvailable
    VehiclePUC -> return validationNotAvailable
    VehiclePermit -> return validationNotAvailable
    VehicleInsurance -> return validationNotAvailable
    VehicleFitnessCertificate -> return validationNotAvailable
    VehicleNOC -> return validationNotAvailable
    PanCard -> return validationNotAvailable
    Face -> return validationNotAvailable
  where
    validationNotAvailable =
      ValidateImageResp
        { validationAvailable = False,
          detectedImage = Nothing
        }

mkValidateImageResp :: Idfy.IdfyResponse Idfy.ValidateResponse -> ValidateImageResp
mkValidateImageResp resp = do
  let detectedImage =
        resp.result <&> \result ->
          DetectedImage
            { imageType = getImageType result.detected_doc_type,
              isReadable = result.is_readable,
              confidence = result.readability.confidence
            }
  ValidateImageResp
    { validationAvailable = True,
      detectedImage
    }

getDocType :: ImageType -> Text
getDocType DriverLicense = "ind_driving_license"
getDocType VehicleRegistrationCertificate = "ind_rc"
getDocType VehiclePUC = "ind_puc" -- fix these
getDocType VehiclePermit = "ind_permit"
getDocType VehicleInsurance = "ind_insurance"
getDocType VehicleFitnessCertificate = "ind_fitness_certificate"
getDocType VehicleNOC = "ind_vehicle_noc"
getDocType PanCard = "ind_pan"
getDocType Face = "ind_face"

getImageType :: Text -> ImageType
getImageType "ind_driving_license" = DriverLicense
getImageType "ind_rc" = VehicleRegistrationCertificate
getImageType "ind_puc" = VehiclePUC
getImageType "ind_permit" = VehiclePermit
getImageType "ind_insurance" = VehicleInsurance
getImageType "ind_fitness_certificate" = VehicleFitnessCertificate
getImageType "ind_vehicle_noc" = VehicleNOC
getImageType _ = VehicleRegistrationCertificate

extractRCImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  ExtractRCImageReq ->
  m ExtractRCImageResp
extractRCImage cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.ExtractRequest
          { document1 = req.image1,
            document2 = req.image2
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  resp <- Idfy.extractRCImage apiKey accountId url idfyReq
  pure
    ExtractRCImageResp
      { extractedRC =
          resp.result <&> \result ->
            let eo = result.extraction_output
             in ExtractedRC
                  { rcNumber = eo.registration_number,
                    vehicleClass = eo._class,
                    manufacturer = eo.manufacturer,
                    model = eo.model,
                    fuelType = eo.fuel,
                    colour = eo.colour,
                    chassisNumber = eo.chassis_number,
                    engineNumber = eo.engine_number,
                    registrationDate = eo.registration_date,
                    ownerName = eo.owner_name,
                    manufacturingDate = eo.manufacturing_date,
                    bodyType = eo.body,
                    errorMessage = Nothing
                  },
        provider = Just VT.Idfy
      }

extractUdyogAadhaarAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  ExtractUdyogAadhaarReq ->
  m VerifyAsyncResp
extractUdyogAadhaarAsync cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.UdyogAadhaarExtractionData
          { document1 = req.image1
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  idfySuccess <- Idfy.extractUdyogAadhaarAsync apiKey accountId url idfyReq
  pure $ VerifyAsyncResp {requestId = idfySuccess.request_id, requestor = VT.Idfy, transactionId = Nothing}

extractDLImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  ExtractDLImageReq ->
  m ExtractDLImageResp
extractDLImage cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.ExtractRequest
          { document1 = req.image1,
            document2 = req.image2
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  resp <- Idfy.extractDLImage apiKey accountId url idfyReq
  pure
    ExtractDLImageResp
      { extractedDL =
          resp.result <&> \result -> do
            ExtractedDL
              { dlNumber = result.extraction_output.id_number,
                nameOnCard = result.extraction_output.name_on_card,
                dateOfBirth = result.extraction_output.date_of_birth,
                errorMessage = Nothing,
                photoUrl = Nothing
              },
        provider = Just VT.Idfy
      }

extractPanImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  ExtractPanImage ->
  m ExtractedPanImageResp
extractPanImage cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.ExtractRequest
          { document1 = req.image1,
            document2 = req.image2
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  resp <- Idfy.extractPanImage apiKey accountId url idfyReq
  pure
    ExtractedPanImageResp
      { extractedPan = resp.result >>= (\x -> pure x.extraction_output),
        provider = Just VT.Idfy
      }

extractGSTImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  ExtractGSTImage ->
  m ExtractedGSTImageResp
extractGSTImage cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.ExtractRequest
          { document1 = req.image1,
            document2 = req.image2
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  resp <- Idfy.extractGSTImage apiKey accountId url idfyReq
  pure
    ExtractedGSTImageResp
      { extractedGST = resp.result >>= (\x -> pure x.extraction_output)
      }

extractAadhaarImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  ExtractAadhaarImageReq ->
  m ExtractAadhaarImageRes
extractAadhaarImage cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.AadharVerificationData
          { document1 = req.image1,
            document2 = req.image2,
            consent = req.consent
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  resp <- Idfy.extractAadhaarImage apiKey accountId url idfyReq
  pure
    ExtractAadhaarImageRes
      { extractedAadhaar = resp.result
      }

nameCompare ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  NameCompareReq ->
  m NameCompareResp
nameCompare cfg req = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.NameCompareRequestBody
          { name1 = req.extractedName,
            name2 = req.verifiedName,
            percentage = req.percentage
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  resp <- Idfy.nameCompare apiKey accountId url idfyReq
  pure
    NameCompareResp
      { nameComparedData = resp.result
      }

faceCompare ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  FaceCompareReq ->
  m FaceCompareResp
faceCompare cfg req = do
  let url = cfg.url
      retryLimit = fromMaybe 1 cfg.faceCompareRetryLimit
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  let reqData =
        Idfy.FaceCompareRequestBody
          { document1 = req.documentImage1,
            document2 = req.documentImage2
          }
  idfyReq <- buildIdfyRequest req.driverId reqData
  let callWithRetry attemptsLeft = do
        resp <- Idfy.faceCompare apiKey accountId url idfyReq
        case resp.result of
          Just result -> pure FaceCompareResp {faceComparedData = Just result}
          Nothing
            | attemptsLeft > 0 -> callWithRetry (attemptsLeft - 1)
            | otherwise -> throwError $ InternalError "Please contact customer support, as face match cannot be done."
  callWithRetry retryLimit

getTask ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  IdfyCfg ->
  GetTaskReq ->
  (Text -> Maybe Text -> Text -> m ()) ->
  m GetTaskResp
getTask cfg req updateResp = do
  let url = cfg.url
  apiKey <- decrypt cfg.apiKey
  accountId <- decrypt cfg.accountId
  (VerificationResponse resp, respDump) <- Idfy.getTask apiKey accountId url req.requestId
  updateResp resp.status (Just respDump) req.requestId
  result <- resp.result & fromMaybeM (InternalError ("Missing result in getTask response: " <> show resp))
  pure $ case result of
    DLResult (SourceOutput out) -> DLResp $ convertDLOutputToDLVerificationOutput out
    RCResult (ExtractionOutput out) -> RCResp $ convertRCOutputToRCVerificationResponse out
    PanResult (SourceOutput out) -> PanResp $ convertPanOutputToPanVerification out
    GstResult (SourceOutput out) -> GstResp $ convertGstOutputToGstVerification out
    BankAccountResult out -> BankAccountResp $ convertBankAccountOutputToBankAccountVerification out
    PanAadhaarLinkResult (SourceOutput out) -> PanAadhaarLinkResp $ convertPanAadhaarLinkOutputToPanAadhaarLinkVerification out
    UdyamAadhaarResult (SourceOutput out) -> UdyamAadhaarResp $ convertUdyamAadhaarOutputToUdyamAadhaarVerification out
    UdyogAadhaarResult (SourceOutput out) -> UdyogAadhaarResp $ convertUdyogAadhaarOutputToUdyogAadhaarVerification out
    CRCResult (SourceOutput out) -> CRCResp out

convertDLOutputToDLVerificationOutput :: DLVerificationOutput -> DLVerificationOutputInterface
convertDLOutputToDLVerificationOutput DLVerificationOutput {..} =
  DLVerificationOutputInterface
    { driverName = name,
      licenseNumber = id_number,
      covs = cov_details,
      dateOfIssue = date_of_issue,
      message = Nothing,
      ..
    }

convertRCOutputToRCVerificationResponse :: RCVerificationOutput -> VT.RCVerificationResponse
convertRCOutputToRCVerificationResponse RCVerificationOutput {..} =
  VT.RCVerificationResponse
    { registrationDate = registration_date,
      registrationNumber = registration_number,
      fitnessUpto = fitness_upto,
      insuranceValidity = insurance_validity,
      vehicleClass = vehicle_class,
      vehicleCategory = vehicle_category,
      seatingCapacity = seating_capacity,
      manufacturer = manufacturer,
      permitValidityFrom = permit_validity_from,
      permitValidityUpto = permit_validity_upto,
      pucValidityUpto = puc_valid_upto <|> puc_validity_upto,
      manufacturerModel = manufacturer_model,
      mYManufacturing = m_y_manufacturing,
      color = color <|> colour,
      fuelType = fuel_type,
      bodyType = body_type,
      status = status,
      grossVehicleWeight = gross_vehicle_weight >>= convertValueToFloat,
      unladdenWeight = unladden_weight >>= convertValueToFloat,
      rcVehicleType = Nothing
    }

convertPanOutputToPanVerification :: PanVerificationOutput -> VT.PanVerificationResponse
convertPanOutputToPanVerification PanVerificationOutput {..} =
  VT.PanVerificationResponse
    { aadhaarSeedingStatus = aadhaar_seeding_status,
      panStatus = pan_status,
      nameMatch = name_match,
      dobMatch = dob_match,
      inputDetails = convertPanInputDetaills <$> input_details,
      status = status
    }

convertPanInputDetaills :: PanInputDetails -> VT.PanInputDetails
convertPanInputDetaills PanInputDetails {..} =
  VT.PanInputDetails
    { inputPanNumber = input_pan_number,
      inputName = input_name,
      inputDob = input_dob
    }

convertGstOutputToGstVerification :: GstVerificationOutput -> VT.GstVerificationResponse
convertGstOutputToGstVerification GstVerificationOutput {..} =
  VT.GstVerificationResponse
    { additionalPlaceOfBusinessFields = additional_place_of_business_fields,
      centreJurisdiction = centre_jurisdiction,
      centreJurisdictionCode = centre_jurisdiction_code,
      constitutionOfBusiness = constitution_of_business,
      dateOfCancellation = date_of_cancellation,
      dateOfRegistration = date_of_registration,
      gstin = gstin,
      gstinStatus = gstin_status,
      lastUpdatedDate = last_updated_date,
      legalName = legal_name,
      natureOfBusinessActivity = nature_of_business_activity,
      principalPlaceOfBusinessFields = convertPrincipalPlaceAddress =<< principal_place_of_business_fields,
      source = source,
      stateJurisdictionCode = state_jurisdiction_code,
      status = status,
      taxpayerType = taxpayer_type,
      tradeName = trade_name,
      einvoiceStatus = e_invoice_status,
      statusDetails = status_details,
      isSez = is_sez,
      filingDetails = filing_details
    }

convertPrincipalPlaceAddress :: PrincipalPlaceOfBusinessFields -> Maybe VT.PrincipalPlaceOfBusinessAddress
convertPrincipalPlaceAddress fields =
  case fields.principal_place_of_business_address of
    Just addr ->
      Just
        VT.PrincipalPlaceOfBusinessAddress
          { buildingName = addr.building_name,
            city = addr.city,
            doorNumber = addr.door_number,
            dst = addr.dst,
            floorNumber = addr.floor_number,
            latitude = addr.latitude,
            location = addr.location,
            longitude = addr.longitude,
            pincode = addr.pincode,
            stateName = addr.state_name,
            street = addr.street
          }
    Nothing -> Nothing

convertBankAccountOutputToBankAccountVerification :: BankAccountVerificationOutput -> VT.BankAccountVerificationResponse
convertBankAccountOutputToBankAccountVerification BankAccountVerificationOutput {..} =
  VT.BankAccountVerificationResponse
    { accountExists = case account_exists of
        Just "YES" -> True
        Just "NO" -> False
        Just _ -> False
        Nothing -> False,
      amountDeposited = amount_deposited,
      bankAccountNumber = bank_account_number,
      ifscCode = ifsc_code,
      message = message,
      nameAtBank = name_at_bank,
      status = status
    }

convertPanAadhaarLinkOutputToPanAadhaarLinkVerification :: PanAadhaarLinkOutput -> VT.PanAadhaarLinkResponse
convertPanAadhaarLinkOutputToPanAadhaarLinkVerification PanAadhaarLinkOutput {..} =
  VT.PanAadhaarLinkResponse
    { isLinked = is_linked,
      message = message,
      status = status
    }

convertUdyamAadhaarOutputToUdyamAadhaarVerification :: UdyamAadhaarOutput -> VT.UdyamAadhaarVerificationResponse
convertUdyamAadhaarOutputToUdyamAadhaarVerification UdyamAadhaarOutput {..} =
  VT.UdyamAadhaarVerificationResponse
    { udyamAadhaarNumber = Nothing,
      enterpriseName = general_details >>= (.enterprise_name),
      enterpriseType = general_details >>= (.enterprise_type),
      majorActivity = general_details >>= (.major_activity),
      socialCategory = general_details >>= (.social_category),
      commencementDate = general_details >>= (.commencement_date),
      dicName = general_details >>= (.dic_name),
      state = general_details >>= (.state),
      appliedDate = general_details >>= (.applied_date),
      dateOfInc = general_details >>= (.date_of_inc),
      msmeDi = general_details >>= (.msme_di),
      organizationType = general_details >>= (.organization_type),
      address = official_address <&> formatOfficialAddress,
      email = official_address >>= (.email),
      mobile = official_address >>= (.mobile)
    }
  where
    formatOfficialAddress addr =
      T.intercalate
        ", "
        $ catMaybes
          [ addr.door,
            addr.name_of_premises,
            addr.block,
            addr.road,
            addr.town,
            addr.city,
            addr.district,
            addr.state,
            addr.pin
          ]

convertUdyogAadhaarOutputToUdyogAadhaarVerification :: UdyogAadhaarOutput -> VT.UdyogAadhaarVerificationResponse
convertUdyogAadhaarOutputToUdyogAadhaarVerification UdyogAadhaarOutput {..} =
  VT.UdyogAadhaarVerificationResponse
    { udyogAadhaarNumber = Nothing, -- Not in provided JSON
      enterpriseName = general_details >>= (.enterprise_name),
      enterpriseType = general_details >>= (.enterprise_type),
      majorActivity = general_details >>= (.major_activity),
      socialCategory = general_details >>= (.social_category),
      commencementDate = general_details >>= (.commencement_date),
      dicName = general_details >>= (.dic_name),
      state = general_details >>= (.state),
      appliedDate = general_details >>= (.applied_date),
      expiryDate = general_details >>= (.expiry_date),
      address = address_details >>= listToMaybe >>= (.address_1) <&> formatAddress
    }
  where
    formatAddress addr =
      T.intercalate
        ", "
        $ catMaybes
          [ addr.door,
            addr.name_of_premises,
            addr.road,
            addr.area,
            addr.city,
            addr.district,
            addr.state,
            addr.pin
          ]

convertValueToFloat :: A.Value -> Maybe Float
convertValueToFloat (A.String val) = readMaybe (T.unpack val)
convertValueToFloat _ = Nothing

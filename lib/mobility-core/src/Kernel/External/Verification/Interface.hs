{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.External.Verification.Interface
  ( module Reexport,
    verifyDL,
    verifyDL',
    verifyPanAsync,
    verifyGstAsync,
    verifyBankAccountAsync,
    verifyCRCAsync,
    verifyPanAadhaarLinkAsync,
    verifyUdyamAadhaarAsync,
    verifyRC,
    validateImage,
    extractRCImage,
    extractDLImage,
    extractPanImage,
    extractPanImageMulti,
    extractAadhaarImage,
    extractDLPhoto,
    isDLPhotoEnabled,
    extractGSTImage,
    extractUdyogAadhaarAsync,
    validateFaceImage,
    searchAgent,
    verifySdkResp,
    getTask,
    nameCompare,
    faceCompare,
    fetchAndExtractVerifiedDL,
    getFile,
    pullDrivingLicense,
    fetchAndExtractVerifiedPan,
    fetchAndExtractVerifiedAadhaar,
    getVerifiedAadhaarXML,
    verifyRCMorth,
    verifyDLMorth,
    prepareMorthHttpManager,
    verifyRCMorthV2,
    verifyDLMorthV2,
    submitOCR,
    getOCRResultRC,
    getOCRResultDL,
    detectImage,
    getFaceDetectionResult,
  )
where

import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text as T
import EulerHS.Prelude
import Kernel.Beam.Lib.UtilsTH
import qualified Kernel.External.Verification.Digilocker.Types as DigiTypes
import qualified Kernel.External.Verification.GovtData.Client as GovtData
import Kernel.External.Verification.GovtData.Storage.Beam as BeamGRC
import Kernel.External.Verification.GovtData.Types as Reexport
import Kernel.External.Verification.HyperVerge.Types as Reexport
import Kernel.External.Verification.Idfy.Config as Reexport
import qualified Kernel.External.Verification.Interface.Digilocker as DigiLocker
import qualified Kernel.External.Verification.Interface.Ekatra as Ekatra
import qualified Kernel.External.Verification.Interface.HyperVerge as HyperVerge
import qualified Kernel.External.Verification.Interface.Idfy as Idfy
import qualified Kernel.External.Verification.Interface.InternalScripts as IS
import qualified Kernel.External.Verification.Interface.Morth as Morth
import qualified Kernel.External.Verification.Interface.MorthV2 as MorthV2
import qualified Kernel.External.Verification.Interface.SafetyPortal as SafetyPortal
import qualified Kernel.External.Verification.Interface.Tten as Tten
import Kernel.External.Verification.Interface.Types as Reexport
import Kernel.External.Verification.InternalScripts.Types
import Kernel.External.Verification.Morth.Config (prepareMorthHttpManager)
import Kernel.External.Verification.SafetyPortal.Types
import Kernel.External.Verification.Types as Reexport
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics.Types
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Utils.Common
import Kernel.Utils.Forkable (runWithFallbackAndTimeout)

verifyDL ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m,
    Redis.HedisFlow m r,
    TryException m
  ) =>
  (VerificationService -> m VerificationServiceConfig) ->
  [VerificationService] ->
  VerifyDLReq ->
  m DLRespWithRemPriorityList
verifyDL getServiceConfig verificationProvidersPriorityList req = do
  when (null verificationProvidersPriorityList) $ throwError $ InternalError "No verification service provider configured or exhausted all service providers !!!!"
  verifyDLWithFallback verificationProvidersPriorityList
  where
    verifyDLWithFallback [] = throwError $ InternalError "Not able to verify the DL with all the configured providers !!!!!"
    verifyDLWithFallback (preferredProvider : restProviders) = do
      logDebug $ "Calling verifyDL for provider : " <> show preferredProvider
      result <- withTryCatch "verifyDL" $ getServiceConfig preferredProvider >>= flip verifyDL' req
      case result of
        Left _ -> verifyDLWithFallback restProviders
        Right res -> return $ DLRespWithRemPriorityList res restProviders

verifyDL' ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m,
    Redis.HedisFlow m r,
    TryException m
  ) =>
  VerificationServiceConfig ->
  VerifyDLReq ->
  m VerifyDLResp
verifyDL' serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.verifyDLAsync cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL cfg -> HyperVerge.verifyDLAsync cfg req
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig cfg -> Morth.verifyDL cfg req
  MorthV2Config cfg -> MorthV2.verifyDL cfg req
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

verifyPanAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  VerifyPanAsyncReq ->
  m VerifyPanAsyncResp
verifyPanAsync serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.verifyPanAsync cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

verifyGstAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  VerifyGstAsyncReq ->
  m VerifyGstAsyncResp
verifyGstAsync serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.verifyGstAsync cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

verifyBankAccountAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  VerifyBankAccountAsyncReq ->
  m VerifyAsyncResp
verifyBankAccountAsync serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.verifyBankAccountAsync cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

verifyCRCAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  VerifyCRCReq ->
  m VerifyCRCAsyncResp
verifyCRCAsync serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.verifyCRCAsync cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

verifyPanAadhaarLinkAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  VerifyPanAadhaarLinkAsyncReq ->
  m VerifyPanAadhaarLinkAsyncResp
verifyPanAadhaarLinkAsync serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.verifyPanAadhaarLinkAsync cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

verifyUdyamAadhaarAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  VerifyUdyamAadhaarAsyncReq ->
  m VerifyUdyamAadhaarAsyncResp
verifyUdyamAadhaarAsync serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.verifyUdyamAadhaarAsync cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

verifyRC ::
  ( EncFlow m r,
    CoreMetrics m,
    HasSchemaName BeamGRC.GovtDataRCT,
    MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    HasRequestId r,
    MonadReader r m,
    Redis.HedisFlow m r,
    TryException m
  ) =>
  (VerificationService -> m VerificationServiceConfig) ->
  [VerificationService] ->
  VerifyRCReq ->
  m RCRespWithRemPriorityList
verifyRC getServiceConfig verificationProvidersPriorityList req = do
  when (null verificationProvidersPriorityList) $ throwError $ InternalError "No verification service provider configured or exhausted all service providers !!!!"
  verifyRCWithFallback verificationProvidersPriorityList
  where
    verifyRCWithFallback [] = throwError $ InternalError "Not able to verify the RC with all the configured providers !!!!!"
    verifyRCWithFallback (preferredProvider : restProviders) = do
      -- Morth requires engineNumber; skip to next provider if missing, Case case is when UI is not 100% released
      let skipMorth = preferredProvider == Morth && isNothing req.engineNumber
      if skipMorth
        then verifyRCWithFallback restProviders
        else do
          logDebug $ "Calling verifyRC for provider : " <> show preferredProvider
          result <- withTryCatch "verifyRC" $ getServiceConfig preferredProvider >>= flip verifyRC' req
          case result of
            Left _ -> verifyRCWithFallback restProviders
            Right res -> return $ RCRespWithRemPriorityList res restProviders

verifyRC' ::
  ( EncFlow m r,
    CoreMetrics m,
    HasSchemaName BeamGRC.GovtDataRCT,
    MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    HasRequestId r,
    MonadReader r m,
    Redis.HedisFlow m r,
    TryException m
  ) =>
  VerificationServiceConfig ->
  VerifyRCReq ->
  m VerifyRCResp
verifyRC' serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.verifyRCAsync cfg req
  GovtDataConfig -> GovtData.verifyRC req
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL cfg -> HyperVerge.verifyRCAsync cfg req
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig cfg -> Tten.verifyTten cfg req
  MorthConfig cfg -> Morth.verifyRCAsync cfg req
  MorthV2Config cfg -> MorthV2.verifyRCAsync cfg req
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

validateImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  ValidateImageReq ->
  m ValidateImageResp
validateImage serviceConfig req = case serviceConfig of
  EkatraConfig cfg -> Ekatra.validateImage cfg req
  IdfyConfig cfg -> Idfy.validateImage cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig cfg -> IS.validateImage cfg req
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

validateFaceImage ::
  ( CoreMetrics m,
    MonadFlow m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  FaceValidationReq ->
  m FaceValidationRes
validateFaceImage serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig _ -> throwError $ InternalError "Not Implemented!"
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig cfg -> IS.validateFace cfg req
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

extractRCImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m,
    Forkable m
  ) =>
  ImageExtractionHandler m ->
  ExtractRCImageReq ->
  m ExtractRCImageResp
extractRCImage ImageExtractionHandler {..} req = do
  providers <- getProvidersPriorityList
  timeoutInSec <- getProviderTimeout
  when (null providers) $
    throwError (InternalError "extractRCImage: No image extraction provider configured in the priority list")
  runWithFallbackAndTimeout "extractRCImage" providers timeoutInSec (isJust . (.extractedRC)) $ \provider -> do
    serviceConfig <- getProviderConfig provider
    case serviceConfig of
      EkatraConfig cfg -> Ekatra.extractRCImage cfg req
      IdfyConfig cfg -> Idfy.extractRCImage cfg req
      GovtDataConfig -> throwError $ InternalError "Not Implemented!"
      FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
      HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
      HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
      DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
      TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
      MorthConfig _ -> throwError $ InternalError "Not Implemented!"
      MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
      InternalOCRConfig cfg -> IS.extractRCImageOCR cfg req
      InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

extractDLImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m,
    Forkable m
  ) =>
  ImageExtractionHandler m ->
  ExtractDLImageReq ->
  m ExtractDLImageResp
extractDLImage ImageExtractionHandler {..} req = do
  providers <- getProvidersPriorityList
  timeoutInSec <- getProviderTimeout
  when (null providers) $
    throwError (InternalError "extractDLImage: No image extraction provider configured in the priority list")
  runWithFallbackAndTimeout "extractDLImage" providers timeoutInSec (isJust . (.extractedDL)) $ \provider -> do
    serviceConfig <- getProviderConfig provider
    case serviceConfig of
      EkatraConfig cfg -> Ekatra.extractDLImage cfg req
      IdfyConfig cfg -> Idfy.extractDLImage cfg req
      GovtDataConfig -> throwError $ InternalError "Not Implemented!"
      FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
      HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
      HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
      DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
      TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
      MorthConfig _ -> throwError $ InternalError "Not Implemented!"
      MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
      InternalOCRConfig cfg -> IS.extractDLImageOCR cfg req
      InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

extractPanImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  ExtractPanImage ->
  m ExtractedPanImageResp
extractPanImage serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.extractPanImage cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig cfg -> IS.extractPANImageOCR cfg req
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

extractPanImageMulti ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m,
    Forkable m
  ) =>
  ImageExtractionHandler m ->
  ExtractPanImage ->
  m ExtractedPanImageResp
extractPanImageMulti ImageExtractionHandler {..} req = do
  providers <- getProvidersPriorityList
  timeoutInSec <- getProviderTimeout
  when (null providers) $
    throwError (InternalError "extractPanImageMulti: No image extraction provider configured in the priority list")
  runWithFallbackAndTimeout "extractPanImageMulti" providers timeoutInSec (isJust . (.extractedPan)) $ \provider -> do
    serviceConfig <- getProviderConfig provider
    case serviceConfig of
      EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
      IdfyConfig cfg -> Idfy.extractPanImage cfg req
      GovtDataConfig -> throwError $ InternalError "Not Implemented!"
      FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
      HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
      HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
      DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
      TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
      MorthConfig _ -> throwError $ InternalError "Not Implemented!"
      MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
      InternalOCRConfig cfg -> IS.extractPANImageOCR cfg req
      InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

extractGSTImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  ExtractGSTImage ->
  m ExtractedGSTImageResp
extractGSTImage serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.extractGSTImage cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

extractUdyogAadhaarAsync ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  ExtractUdyogAadhaarReq ->
  m VerifyAsyncResp
extractUdyogAadhaarAsync serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.extractUdyogAadhaarAsync cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

-- | The driver's photo cropped from a DL image, as a short-lived URL. Only Ekatra provides it (and only
-- when its config enables returnPhoto); every other provider gives Nothing, as the photo is optional.
extractDLPhoto ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  ExtractDLImageReq ->
  m (Maybe Text)
extractDLPhoto serviceConfig req = case serviceConfig of
  EkatraConfig cfg -> Ekatra.extractDLPhoto cfg req
  _ -> pure Nothing

-- | Whether 'extractDLPhoto' can give a photo with this config.
isDLPhotoEnabled :: VerificationServiceConfig -> Bool
isDLPhotoEnabled = \case
  EkatraConfig cfg -> Ekatra.isDLPhotoEnabled cfg
  _ -> False

extractAadhaarImage ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  ExtractAadhaarImageReq ->
  m ExtractAadhaarImageRes
extractAadhaarImage serviceConfig req = case serviceConfig of
  EkatraConfig cfg -> Ekatra.extractAadhaarImage cfg req
  IdfyConfig cfg -> Idfy.extractAadhaarImage cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

nameCompare ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  NameCompareReq ->
  m NameCompareResp
nameCompare serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.nameCompare cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

faceCompare ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  FaceCompareReq ->
  m FaceCompareResp
faceCompare serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.faceCompare cfg req
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

searchAgent ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  DriverBackgroundVerificationServiceConfig ->
  Agent ->
  m SearchAgentResponse
searchAgent serviceConfig req = case serviceConfig of
  SafetyPortalConfig cfg -> SafetyPortal.searchAgent cfg req

verifySdkResp ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  VerifySdkDataReq ->
  m VerifySdkDataResp
verifySdkResp serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig _ -> throwError $ InternalError "Not Implemented!"
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig cfg -> HyperVerge.verifySdkResp cfg req
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

getTask ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  GetTaskReq ->
  (Text -> Maybe Text -> Text -> m ()) ->
  m GetTaskResp
getTask serviceConfig req updateResp = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig cfg -> Idfy.getTask cfg req updateResp
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL cfg -> HyperVerge.getVerificationStatus cfg req updateResp
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig _ -> throwError $ InternalError "Not Implemented!"

fetchAndExtractVerifiedDL ::
  ( EncFlow m r,
    CoreMetrics m,
    MonadReader r m,
    HasRequestId r
  ) =>
  VerificationServiceConfig ->
  DigiTypes.DigiLockerExtractDLReq ->
  m ExtractedDigiLockerDLResp
fetchAndExtractVerifiedDL serviceConfig req = case serviceConfig of
  DigiLockerConfig cfg -> DigiLocker.fetchAndExtractVerifiedDL cfg req.accessToken req.uri
  _ -> throwError $ InternalError "Not Implemented!"

getFile ::
  ( EncFlow m r,
    CoreMetrics m,
    Log m,
    MonadReader r m,
    HasRequestId r
  ) =>
  VerificationServiceConfig ->
  DigiTypes.DigiLockerGetFileReq ->
  m BSL.ByteString
getFile serviceConfig req = do
  logInfo $
    "Interface.getFile -> forwarding to DigiLocker | uri="
      <> req.uri
      <> ", accessTokenPresent="
      <> show (not $ T.null req.accessToken)
  case serviceConfig of
    DigiLockerConfig cfg -> DigiLocker.getFile cfg req.accessToken req.uri
    _ -> throwError $ InternalError "Not Implemented!"

pullDrivingLicense ::
  ( EncFlow m r,
    CoreMetrics m,
    MonadReader r m,
    HasRequestId r
  ) =>
  VerificationServiceConfig ->
  DigiTypes.DigiLockerPullDrivingLicenseReq ->
  m DigiTypes.DigiLockerPullDocumentResponse
pullDrivingLicense serviceConfig req = case serviceConfig of
  DigiLockerConfig cfg -> do
    let pullReq =
          DigiTypes.DigiLockerPullDrivingLicenseRequest
            { orgid = req.orgid,
              doctype = req.doctype,
              consent = req.consent,
              dlno = req.dlno
            }
    DigiLocker.pullDrivingLicense cfg req.accessToken pullReq
  _ -> throwError $ InternalError "Not Implemented!"

fetchAndExtractVerifiedPan ::
  ( EncFlow m r,
    CoreMetrics m,
    MonadReader r m,
    HasRequestId r
  ) =>
  VerificationServiceConfig ->
  DigiTypes.DigiLockerExtractPanReq ->
  m ExtractedDigiLockerPanResp
fetchAndExtractVerifiedPan serviceConfig req = case serviceConfig of
  DigiLockerConfig cfg -> DigiLocker.fetchAndExtractVerifiedPan cfg req.accessToken req.uri
  _ -> throwError $ InternalError "Not Implemented!"

fetchAndExtractVerifiedAadhaar ::
  ( EncFlow m r,
    CoreMetrics m,
    Log m,
    MonadReader r m,
    HasField "requestId" r (Maybe Text)
  ) =>
  VerificationServiceConfig ->
  DigiTypes.DigiLockerExtractAadhaarReq ->
  m ExtractedDigiLockerAadhaarResp
fetchAndExtractVerifiedAadhaar serviceConfig req = do
  logInfo "Interface.fetchAndExtractVerifiedAadhaar -> delegating to DigiLocker"
  case serviceConfig of
    DigiLockerConfig cfg -> DigiLocker.fetchAndExtractVerifiedAadhaar cfg req.accessToken
    _ -> throwError $ InternalError "Not Implemented!"

getVerifiedAadhaarXML ::
  ( EncFlow m r,
    CoreMetrics m,
    MonadReader r m,
    HasRequestId r
  ) =>
  VerificationServiceConfig ->
  DigiTypes.DigiLockerExtractAadhaarReq ->
  m Text
getVerifiedAadhaarXML serviceConfig req = case serviceConfig of
  DigiLockerConfig cfg -> DigiLocker.getVerifiedAadhaarXML cfg req.accessToken
  _ -> throwError $ InternalError "Not Implemented!"

-- | Dedicated entry-point for the MoRTH vehicle-RC validity check.
-- Unlike the generic 'verifyRC' / 'verifyRC'' dispatch this function accepts
-- a 'MorthConfig' directly so callers do not need to wire it through the
-- priority-list mechanism.
verifyRCMorth ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  VerifyRCReq ->
  m VerifyRCResp
verifyRCMorth serviceConfig req = case serviceConfig of
  MorthConfig cfg -> Morth.verifyRCAsync cfg req
  _ -> throwError $ InternalError "verifyRCMorth: MorthConfig expected but a different provider was supplied"

-- | Dedicated entry-point for the MoRTH Driving License validity check.
-- Accepts a 'MorthConfig' directly so callers do not need to wire it through
-- the generic verifyDLAsync dispatch.
verifyDLMorth ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  VerifyDLReq ->
  m VerifyDLResp
verifyDLMorth serviceConfig req = case serviceConfig of
  MorthConfig cfg -> Morth.verifyDL cfg req
  _ -> throwError $ InternalError "verifyDLMorth: MorthConfig expected but a different provider was supplied"

-- | Dedicated entry-point for the MoRTH v2.1 vehicle-RC check.
verifyRCMorthV2 ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m,
    Redis.HedisFlow m r,
    TryException m
  ) =>
  VerificationServiceConfig ->
  VerifyRCReq ->
  m VerifyRCResp
verifyRCMorthV2 serviceConfig req = case serviceConfig of
  MorthV2Config cfg -> MorthV2.verifyRCAsync cfg req
  _ -> throwError $ InternalError "verifyRCMorthV2: MorthV2Config expected but a different provider was supplied"

-- | Dedicated entry-point for the MoRTH v2.1 Driving License check.
verifyDLMorthV2 ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m,
    Redis.HedisFlow m r,
    TryException m
  ) =>
  VerificationServiceConfig ->
  VerifyDLReq ->
  m VerifyDLResp
verifyDLMorthV2 serviceConfig req = case serviceConfig of
  MorthV2Config cfg -> MorthV2.verifyDL cfg req
  _ -> throwError $ InternalError "verifyDLMorthV2: MorthV2Config expected but a different provider was supplied"

submitOCR ::
  ( CoreMetrics m,
    MonadFlow m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  OCRRequest ->
  m OCRAccepted
submitOCR serviceConfig req = case serviceConfig of
  InternalOCRConfig cfg -> IS.submitOCR cfg req
  _ -> throwError $ InternalError "submitOCR: InternalOCRConfig expected but a different provider was supplied"

detectImage ::
  ( CoreMetrics m,
    MonadFlow m,
    HasRequestId r,
    MonadReader r m
  ) =>
  VerificationServiceConfig ->
  OCRRequest ->
  m FaceDetectionSummary
detectImage serviceConfig req = case serviceConfig of
  EkatraConfig _ -> throwError $ InternalError "Not Implemented!"
  IdfyConfig _ -> throwError $ InternalError "Not Implemented!"
  GovtDataConfig -> throwError $ InternalError "Not Implemented!"
  FaceVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  HyperVergeVerificationConfigRCDL _ -> throwError $ InternalError "Not Implemented!"
  DigiLockerConfig _ -> throwError $ InternalError "Not Implemented!"
  TtenVerificationConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthConfig _ -> throwError $ InternalError "Not Implemented!"
  MorthV2Config _ -> throwError $ InternalError "Not Implemented!"
  InternalOCRConfig _ -> throwError $ InternalError "Not Implemented!"
  InternalImageDetectionConfig cfg -> IS.detectImage cfg req

getOCRResultRC ::
  CacheFlow m r =>
  Text ->
  m (Maybe ExtractedRC)
getOCRResultRC = IS.getOCRResultRC

getOCRResultDL ::
  CacheFlow m r =>
  Text ->
  m (Maybe ExtractedDL)
getOCRResultDL = IS.getOCRResultDL

getFaceDetectionResult ::
  CacheFlow m r =>
  Text ->
  m (Maybe FaceDetectionSummary)
getFaceDetectionResult = IS.getFaceDetectionResult

module Kernel.External.SocialSecurity.Interface
  ( module Reexport,
    module Kernel.External.SocialSecurity.Interface,
  )
where

import qualified Kernel.External.SocialSecurity.Interface.EShram as EShram
import Kernel.External.SocialSecurity.Interface.Types as Reexport
import Kernel.External.SocialSecurity.Types as Reexport
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Utils.Common

generateAuthToken ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r
  ) =>
  SocialSecurityConfig ->
  m AuthTokenResp
generateAuthToken serviceConfig = case serviceConfig of
  EShramSocialSecurityConfig cfg -> EShram.generateAuthToken cfg

-- | Prepare the redirect that takes a worker to the provider to log in and generate a UAN.
buildWorkerRegistration ::
  (EncFlow m r) =>
  SocialSecurityConfig ->
  WorkerRegistrationReq ->
  m WorkerRegistrationResp
buildWorkerRegistration serviceConfig req = case serviceConfig of
  EShramSocialSecurityConfig cfg -> EShram.buildWorkerRegistration cfg req

-- | Decrypt and verify the encrypted result the provider sends back after registration.
verifyWorkerRegistrationResult ::
  (EncFlow m r) =>
  SocialSecurityConfig ->
  Text ->
  m WorkerRegistrationResult
verifyWorkerRegistrationResult serviceConfig resultJwe = case serviceConfig of
  EShramSocialSecurityConfig cfg -> EShram.verifyWorkerRegistrationResult cfg resultJwe

insertMonthlyUtilization ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r
  ) =>
  SocialSecurityConfig ->
  Text ->
  [WorkerMonthlyUtilization] ->
  m MonthlyUtilizationResp
insertMonthlyUtilization serviceConfig authToken utilizations = case serviceConfig of
  EShramSocialSecurityConfig cfg -> EShram.insertMonthlyUtilization cfg authToken utilizations

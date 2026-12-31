module Kernel.External.NPS.Interface
  ( module Reexport,
    module Kernel.External.NPS.Interface,
  )
where

import qualified Kernel.External.NPS.Interface.KFin as KFin
import Kernel.External.NPS.Interface.Types as Reexport
import Kernel.External.NPS.Types as Reexport
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Utils.Common

generatePran ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadFlow m
  ) =>
  NPSServiceConfig ->
  GeneratePranReq ->
  m GeneratePranResp
generatePran serviceConfig req = case serviceConfig of
  KFinConfig cfg -> KFin.generatePran cfg req

getPortfolio ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadFlow m
  ) =>
  NPSServiceConfig ->
  GetPortfolioReq ->
  m GetPortfolioResp
getPortfolio serviceConfig req = case serviceConfig of
  KFinConfig cfg -> KFin.getPortfolio cfg req

getContributionStatus ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadFlow m
  ) =>
  NPSServiceConfig ->
  GetContributionStatusReq ->
  m GetContributionStatusResp
getContributionStatus serviceConfig req = case serviceConfig of
  KFinConfig cfg -> KFin.getContributionStatus cfg req

-- | Store the receipt number before calling 'saveContributions'; 'getContributionStatus' needs it.
mkContributionReceiptNumber :: NPSServiceConfig -> Int -> Either Text Text
mkContributionReceiptNumber serviceConfig receiptSequence = case serviceConfig of
  KFinConfig cfg -> KFin.mkReceiptNumber KFin.ContributionReceipt cfg receiptSequence

saveContributions ::
  ( EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    MonadFlow m
  ) =>
  NPSServiceConfig ->
  SaveContributionsReq ->
  m SaveContributionsResp
saveContributions serviceConfig req = case serviceConfig of
  KFinConfig cfg -> KFin.saveContributions cfg req

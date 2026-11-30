module Driver.Variable
  ( ResolvedDeclarations (..)
  , resolveDeclarations
  , resolveServiceVars
  , resolveCIDRVars
  , resolveCIDRVar
  ) where

import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Void
import Effectful
import Effectful.Error.Static (Error)
import Effectful.Error.Static qualified as Error

import CLI.Error
import Core.Model.CIDRSet
import Core.Model.Inventory.Aggregated
import Core.Model.Inventory.Aggregated qualified as Inventory
import Core.Model.InventoryVariable
import Core.Model.Service
import Core.Variable (Var (..))

-- | Look a variable up in the aggregated inventory, throwing a 'CLIError'
-- when it is undefined.
--
-- A variable that is declared but absent (`value #null`) is returned with
-- 'Nothing' as its value: it is not an error.
resolveVar
  :: Error (NonEmpty CLIError) :> es
  => AggregatedInventory
  -> VariableName
  -> Eff es InventoryVariable
resolveVar inventory variable =
  case Inventory.lookup inventory variable of
    Just result -> pure result
    Nothing -> Error.throwError (NE.singleton $ variableNotFound variable)

-- | Services and cidr-sets after variable resolution.
--
-- Declarations that resolved to nothing (see 'resolveServiceVars' and
-- 'resolveCIDRVars') are removed, together with every `depends-on` and
-- `connect` that pointed to them.
data ResolvedDeclarations = ResolvedDeclarations
  { services :: List (Service Void)
  , cidrs :: List (CIDRSet Void)
  , warnings :: List Text
  -- ^ One line per removed declaration and per removed edge.
  }
  deriving stock (Eq, Show)

resolveDeclarations
  :: Error (NonEmpty CLIError) :> es
  => AggregatedInventory
  -> List (Service Var)
  -> List (CIDRSet Var)
  -> Eff es ResolvedDeclarations
resolveDeclarations inventory declaredServices declaredCidrs = do
  serviceResults <- traverse (\s -> (s.serviceName,) <$> resolveServiceVars inventory s) declaredServices
  cidrResults <- traverse (\c -> (c.setName,) <$> resolveCIDRVars inventory c) declaredCidrs
  let absentServices = absentNames serviceResults
  let absentCidrs = absentNames cidrResults
  let pruneService service =
        let (droppedDependsOn, keptDependsOn) = List.partition (\c -> Set.member c.connectionWith absentServices) service.serviceConnections
            (droppedConnects, keptConnects) = List.partition (\c -> Set.member c.connectTarget absentCidrs) service.cidrConnections
            dropped what target = "Dropping " <> what <> " " <> target <> " from service " <> display service.serviceName <> "."
        in ( service {serviceConnections = keptDependsOn, cidrConnections = keptConnects}
           , map (\c -> dropped "depends-on" (display c.connectionWith)) droppedDependsOn
           , map (\c -> dropped "connect" c.connectTarget) droppedConnects
           )
  let (services, dependsOnWarnings, connectWarnings) =
        serviceResults
          & mapMaybe snd
          & map pruneService
          & unzip3
  let notDeployed kind name variables = kind <> " " <> name <> " is not deployed here: all its " <> variables <> " variables are #null."
  pure
    ResolvedDeclarations
      { services
      , cidrs = mapMaybe snd cidrResults
      , warnings =
          map (\name -> notDeployed "Service" (display name) "fqdn and cidr") (Set.toList absentServices)
            <> map (\name -> notDeployed "cidr-set" name "cidr") (Set.toList absentCidrs)
            <> concat dependsOnWarnings
            <> concat connectWarnings
      }
  where
    absentNames :: Ord name => List (Tuple2 name (Maybe a)) -> Set name
    absentNames results =
      results
        & filter (isNothing . snd)
        & map fst
        & Set.fromList

-- | Resolve the variables of a service.
--
-- Returns 'Nothing' when the service does not exist in the selected
-- inventory: it uses at least one variable for its fqdn or cidrs, every such
-- variable is absent, and no literal fqdn or cidr is left. Its context does
-- not keep it: an absent address means that the service is not deployed.
resolveServiceVars
  :: Error (NonEmpty CLIError) :> es
  => AggregatedInventory
  -> Service Var
  -> Eff es (Maybe (Service Void))
resolveServiceVars inventory service = do
  let serviceInfo = service.serviceInfo
  resolvedFqdn <- fmap join . forM serviceInfo.serviceFqdn $ \case
    Left (Var variable) -> fmap Right . (.value) <$> resolveVar inventory variable
    Right value -> pure (Just (Right value))
  resolvedCidrs <- catMaybes <$> traverse (resolveCIDRVar inventory) serviceInfo.serviceCidrs
  let usesVariables =
        maybe False isLeft serviceInfo.serviceFqdn
          || any isLeft serviceInfo.serviceCidrs
  let absent =
        usesVariables
          && isNothing resolvedFqdn
          && null resolvedCidrs
  pure $
    if absent
      then Nothing
      else Just $ service {serviceInfo = serviceInfo {serviceFqdn = resolvedFqdn, serviceCidrs = resolvedCidrs}}

-- | Resolve the variables of a cidr-set.
--
-- A `cidr-rule` whose `cidr` is absent is dropped, and so is an absent
-- `except`. Returns 'Nothing' when no rule is left.
resolveCIDRVars
  :: Error (NonEmpty CLIError) :> es
  => AggregatedInventory
  -> CIDRSet Var
  -> Eff es (Maybe (CIDRSet Void))
resolveCIDRVars inventory cidrSet = do
  resolvedRules <- traverse (resolveCidrRuleNodeVars inventory) cidrSet.cidrRules
  pure $
    resolvedRules
      & NE.toList
      & catMaybes
      & nonEmpty
      & fmap (\rules -> cidrSet {cidrRules = rules})

resolveCidrRuleNodeVars
  :: Error (NonEmpty CLIError) :> es
  => AggregatedInventory
  -> CidrRuleNode Var
  -> Eff es (Maybe (CidrRuleNode Void))
resolveCidrRuleNodeVars inventory ruleNode = do
  resolvedCidr <- resolveCIDRVar inventory ruleNode.cidr
  resolvedExcepts <- catMaybes <$> traverse (resolveCIDRVar inventory) ruleNode.excepts
  pure $ (\cidr -> ruleNode {cidr, excepts = resolvedExcepts}) <$> resolvedCidr

-- | Resolve one cidr entry. 'Nothing' when its variable is absent.
resolveCIDRVar
  :: Error (NonEmpty CLIError) :> es
  => AggregatedInventory
  -> CidrEntry Var
  -> Eff es (Maybe (CidrEntry Void))
resolveCIDRVar inventory cidrVar = case cidrVar of
  Right value -> pure $ Just (Right value)
  Left (Var variable) -> do
    result <- resolveVar inventory variable
    pure $ (\value -> Right (value, result.description)) <$> result.value

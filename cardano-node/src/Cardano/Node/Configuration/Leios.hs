{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Cardano.Node.Configuration.Leios
  ( LeiosAdaptiveEndorsements (..)
  ) where

import           Data.Aeson (FromJSON (parseJSON), ToJSON (toJSON), object, withObject, (.!=),
                   (.:?), (.=))

import           Ouroboros.Consensus.Leios.AdaptiveEndorsements (LeiosAdaptiveEbConfig (..),
                   defaultLeiosAdaptiveEbConfig)

-- | Whether, and how, this node scales the endorser blocks it forges down
-- when announcements miss their quorum. Experimental.
--
-- Absent from the configuration, or with @Enabled: false@, the node forges
-- endorser blocks at the capacity the protocol allows. Every other field is
-- optional and defaults to 'defaultLeiosAdaptiveEbConfig':
--
-- > LeiosAdaptiveEndorsements:
-- >   Enabled: true
-- >   Decrease: 0.8
-- >   Increase: 0.02
-- >   MinScale: 0.1
newtype LeiosAdaptiveEndorsements = LeiosAdaptiveEndorsements
  { unLeiosAdaptiveEndorsements :: Maybe LeiosAdaptiveEbConfig }
  deriving (Eq, Show)

instance FromJSON LeiosAdaptiveEndorsements where
  parseJSON = withObject "LeiosAdaptiveEndorsements" $ \o -> do
    enabled <- o .:? "Enabled" .!= True
    aebDecrease <- o .:? "Decrease" .!= aebDecrease defaults
    aebIncrease <- o .:? "Increase" .!= aebIncrease defaults
    aebMinScale <- o .:? "MinScale" .!= aebMinScale defaults
    pure . LeiosAdaptiveEndorsements $
      if enabled then Just MkLeiosAdaptiveEbConfig{..} else Nothing
   where
    defaults = defaultLeiosAdaptiveEbConfig

instance ToJSON LeiosAdaptiveEndorsements where
  toJSON (LeiosAdaptiveEndorsements Nothing) = object ["Enabled" .= False]
  toJSON (LeiosAdaptiveEndorsements (Just cfg)) =
    object
      [ "Enabled" .= True
      , "Decrease" .= aebDecrease cfg
      , "Increase" .= aebIncrease cfg
      , "MinScale" .= aebMinScale cfg
      ]

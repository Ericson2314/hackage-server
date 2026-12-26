module Distribution.Server.Features.Upload.Types (
    ClaimResult(..)
  ) where

-- | The outcome of claiming the maintainers group of a package.
data ClaimResult
  = Claimed
    -- ^ The group was empty, and the user is now its first member.
  | AlreadyMaintainer
    -- ^ The user was already in the group.
  | HeldByOthers
    -- ^ The group has members, and the user is not one of them.
  deriving (Eq, Show)

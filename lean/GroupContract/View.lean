import KelGroups.Sovereign.Membership
import GroupContract.Types

/-!
# The read-only view of a roster

Money and vote rules read who is a member and who is an admin through this view
and through nothing else. It is computed from the roster kelgroups derives from
the admitted chain; nothing stores it.
-/

namespace KelGroups

open KelGroups.Sovereign (Ident Roster)

/-- Member keys and the keys listed as admins. -/
structure GroupView where
  members : List Key
  adminKeys : List Key
deriving DecidableEq, BEq, Repr

namespace GroupView

/-- Is `key` a current member? -/
def isMember (key : Key) (view : GroupView) : Bool := view.members.contains key

/-- Is `key` a current admin: listed as one, and a member. This is the one
notion of "responsabile" every consumer reads. -/
def isAdmin (key : Key) (view : GroupView) : Bool :=
  view.adminKeys.contains key && isMember key view

/-- The franchise: the keys currently holding admin. -/
def admins (view : GroupView) : List Key :=
  view.adminKeys.filter (fun key => isMember key view)

/-- Size of the franchise; the argument a threshold policy is read at. -/
def adminCount (view : GroupView) : Nat := (admins view).length

end GroupView

/-- The view of a roster, each identity under the key the application names it
with. -/
def rosterView (name : Ident → Key) (roster : Roster) : GroupView :=
  { members := roster.members.map name, adminKeys := roster.admins.map name }

end KelGroups

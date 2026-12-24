import KelGroups.Sovereign.Membership
import GroupContract.Types

/-!
# The read-only view of a group

Money and vote rules read who is a member, who holds the admin status and who
is present through this view and through nothing else. It is computed from the
group kelgroups replays from the admitted chain; nothing stores it.

Two facts are kept apart. The *admin status* is what the roster says, and money
follows it: a silent admin holds cash and purchases like any other. A *present
admin* is one who has not gone silent, and only present admins vote and act.
-/

namespace KelGroups

open KelGroups.Sovereign (Ident)

/-- Member keys, the keys listed as admins, and the keys present. -/
structure GroupView where
  members : List Key
  adminKeys : List Key
  presentKeys : List Key
deriving DecidableEq, BEq, Repr

namespace GroupView

/-- Is `key` a current member? -/
def isMember (key : Key) (view : GroupView) : Bool := view.members.contains key

/-- Does `key` hold the admin status, silent or not? -/
def hasAdmin (key : Key) (view : GroupView) : Bool :=
  view.adminKeys.contains key && isMember key view

/-- Is `key` a present admin? This is the notion of "responsabile" that acts
and votes. -/
def isAdmin (key : Key) (view : GroupView) : Bool :=
  view.presentKeys.contains key && hasAdmin key view

/-- The franchise: the present admins. -/
def admins (view : GroupView) : List Key :=
  view.adminKeys.filter (fun key => isMember key view && view.presentKeys.contains key)

/-- The admins who went silent. -/
def silentAdmins (view : GroupView) : List Key :=
  view.adminKeys.filter (fun key => isMember key view && !view.presentKeys.contains key)

/-- Size of the franchise; the argument a threshold policy is read at. -/
def adminCount (view : GroupView) : Nat := (admins view).length

end GroupView

/-- A kelgroups view, each identity under the key the application names it
with. -/
def keyedView (name : Ident → Key) (view : KelGroups.Sovereign.View) : GroupView :=
  { members := view.members.map name
    adminKeys := view.admins.map name
    presentKeys := view.present.map name }

end KelGroups

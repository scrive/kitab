# Revision history for kitab

## Unreleased

* Inventory variables can be absent with `value #null`. Services and cidr-sets that only use absent
  variables are removed, with the `depends-on` and `connect` nodes towards them. A warning is printed for each removal.
* A `service` can have `cidr` children, for targets without a DNS name. Cilium renders them as a `toCIDRSet` rule.
* Two services or two cidr-sets with the same name are now a graph validation error (KITAB-241).
  Before, one of them was silently ignored.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.

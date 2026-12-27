# Decision at the start of a transaction

Should a transaction for a link always start with the decision of the policy, instead of a check that returns a sealed request?

- Yes: a transaction takes the operation to decide about, and a function that only runs after the policy has allowed it.
- No: each of the nine operations has a check of its own, which returns the values in a type that only the same transaction can execute.

Assumption: no, because the [approved decisions](../config.yaml) ask for the sealed requests.
The recommendation is yes, because then nobody can leave out the check, and about 400 lines disappear.
In return, a review and no type ensures that the executed values are the checked ones, which stand in the same small function.

Changing it later costs a merge of the pull request that contains it.

Relied on by: the storage of collections, and [protected-operations](../specs/protected-operations/spec.md).

-- Root of the `TodoDomain` library: the pure domain model.
-- `TaskList` (aggregate) transitively brings in `TaskItem` (entity) and `TaskTitle` (value object).
import TodoDomain.TaskList

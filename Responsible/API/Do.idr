||| Import publicly when other modules derive handlers from the route block.
module Responsible.API.Do

import Responsible.API

||| Combine sibling routes in declaration order inside a `do` block.
public export
(>>) : API -> API -> API
(>>) = (++)

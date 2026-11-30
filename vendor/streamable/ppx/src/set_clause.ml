open! Ppx_helpers.Base_lite
open! Import

include Keyed_container_clause.Make (struct
    module Submodule_form = struct
      let name = "Set"
      let arity = 0
      let value_types ~type_parameters:_ = []
    end

    module Parameterized_form = struct
      let name = "Set"
      let arity = 2
      let key_type ~type_parameters = Some (List.nth type_parameters 0)
      let value_types ~type_parameters:_ = []
    end

    module M_module_form = struct
      let name = "Set"
      let arity = 0
      let value_types ~type_parameters:_ = []
    end
  end)

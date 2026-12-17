package reflection is
    type value_mirror_pt;
    type subtype_mirror_pt;
    type integer_value_mirror_pt;
    type enumeration_value_mirror_pt;
    type floating_value_mirror_pt;
    type physical_value_mirror_pt;
    type array_value_mirror_pt;
    type record_value_mirror_pt;
    type access_value_mirror_pt;
    type array_subtype_mirror_pt;
    type record_subtype_mirror_pt;
    type access_subtype_mirror_pt;

    type value_mirror is access value_mirror_pt;
    type subtype_mirror is access subtype_mirror_pt;
    type integer_value_mirror is access integer_value_mirror_pt;
    type enumeration_value_mirror is access enumeration_value_mirror_pt;
    type floating_value_mirror is access floating_value_mirror_pt;
    type physical_value_mirror is access physical_value_mirror_pt;
    type array_value_mirror is access array_value_mirror_pt;
    type record_value_mirror is access record_value_mirror_pt;
    type access_value_mirror is access access_value_mirror_pt;
    type array_subtype_mirror is access array_subtype_mirror_pt;
    type record_subtype_mirror is access record_subtype_mirror_pt;
    type access_subtype_mirror is access access_subtype_mirror_pt;

    subtype index is integer;

    type value_class is (
        class_enumeration,
        class_integer,
        class_floating,
        class_physical,
        class_array,
        class_record,
        class_access,
        class_file,
        class_protected
    );

    type value_mirror_pt is protected
        impure function get_simple_name return string;
        impure function get_value_string return string;
        impure function get_subtype return subtype_mirror;
        impure function get_subtype_mirror return subtype_mirror;
        impure function to_integer return integer_value_mirror;
        impure function to_enumeration return enumeration_value_mirror;
        impure function to_floating return floating_value_mirror;
        impure function to_physical return physical_value_mirror;
        impure function to_array return array_value_mirror;
        impure function to_record return record_value_mirror;
        impure function to_access return access_value_mirror;
        impure function get_value_class return value_class;
    end protected value_mirror_pt;

    type subtype_mirror_pt is protected
        impure function get_simple_name return string;
        impure function get_image(val: value_mirror) return string;
        impure function value_of(img: string) return value_mirror;
    end protected subtype_mirror_pt;

    type integer_value_mirror_pt is protected
        impure function value return integer;
    end protected integer_value_mirror_pt;

    type enumeration_value_mirror_pt is protected
        impure function pos return integer;
        impure function image return string;
    end protected enumeration_value_mirror_pt;

    type floating_value_mirror_pt is protected
        impure function value return real;
    end protected floating_value_mirror_pt;

    type physical_value_mirror_pt is protected
        impure function image return string;
    end protected physical_value_mirror_pt;

    type array_value_mirror_pt is protected
        impure function length(idx: positive := 1) return integer;
        impure function element(idx: integer) return value_mirror;
        impure function get(idx: integer) return value_mirror;
        impure function get_subtype_mirror return array_subtype_mirror;
    end protected array_value_mirror_pt;

    type record_value_mirror_pt is protected
        impure function field_count return integer;
        impure function field_name(idx: positive) return string;
        impure function field_value(idx: positive) return value_mirror;
        impure function get(idx: index) return value_mirror;
        impure function get_subtype_mirror return record_subtype_mirror;
    end protected record_value_mirror_pt;

    type access_value_mirror_pt is protected
        impure function get_subtype_mirror return access_subtype_mirror;
    end protected access_value_mirror_pt;

    type array_subtype_mirror_pt is protected
        impure function left return integer;
        impure function ascending return boolean;
        impure function length(idx: positive := 1) return integer;
        impure function dimensions return integer;
    end protected array_subtype_mirror_pt;

    type record_subtype_mirror_pt is protected
        impure function length return integer;
        impure function element_name(idx: index) return string;
    end protected record_subtype_mirror_pt;

    type access_subtype_mirror_pt is protected
        impure function simple_name return string;
    end protected access_subtype_mirror_pt;
end package reflection;

package body reflection is
    type value_mirror_pt is protected body
        impure function get_simple_name return string is begin return ""; end;
        impure function get_value_string return string is begin return ""; end;
        impure function get_subtype return subtype_mirror is begin return null; end;
        impure function get_subtype_mirror return subtype_mirror is begin return null; end;
        impure function to_integer return integer_value_mirror is begin return null; end;
        impure function to_enumeration return enumeration_value_mirror is begin return null; end;
        impure function to_floating return floating_value_mirror is begin return null; end;
        impure function to_physical return physical_value_mirror is begin return null; end;
        impure function to_array return array_value_mirror is begin return null; end;
        impure function to_record return record_value_mirror is begin return null; end;
        impure function to_access return access_value_mirror is begin return null; end;
        impure function get_value_class return value_class is begin return class_enumeration; end;
    end protected body value_mirror_pt;

    type subtype_mirror_pt is protected body
        impure function get_simple_name return string is begin return ""; end;
        impure function get_image(val: value_mirror) return string is begin return ""; end;
        impure function value_of(img: string) return value_mirror is begin return null; end;
    end protected body subtype_mirror_pt;

    type integer_value_mirror_pt is protected body
        impure function value return integer is begin return 0; end;
    end protected body integer_value_mirror_pt;

    type enumeration_value_mirror_pt is protected body
        impure function pos return integer is begin return 0; end;
        impure function image return string is begin return ""; end;
    end protected body enumeration_value_mirror_pt;

    type floating_value_mirror_pt is protected body
        impure function value return real is begin return 0.0; end;
    end protected body floating_value_mirror_pt;

    type physical_value_mirror_pt is protected body
        impure function image return string is begin return ""; end;
    end protected body physical_value_mirror_pt;

    type array_value_mirror_pt is protected body
        impure function length(idx: positive := 1) return integer is begin return 0; end;
        impure function element(idx: integer) return value_mirror is begin return null; end;
        impure function get(idx: integer) return value_mirror is begin return null; end;
        impure function get_subtype_mirror return array_subtype_mirror is begin return null; end;
    end protected body array_value_mirror_pt;

    type record_value_mirror_pt is protected body
        impure function field_count return integer is begin return 0; end;
        impure function field_name(idx: positive) return string is begin return ""; end;
        impure function field_value(idx: positive) return value_mirror is begin return null; end;
        impure function get(idx: index) return value_mirror is begin return null; end;
        impure function get_subtype_mirror return record_subtype_mirror is begin return null; end;
    end protected body record_value_mirror_pt;

    type access_value_mirror_pt is protected body
        impure function get_subtype_mirror return access_subtype_mirror is begin return null; end;
    end protected body access_value_mirror_pt;

    type array_subtype_mirror_pt is protected body
        impure function left return integer is begin return 0; end;
        impure function ascending return boolean is begin return true; end;
        impure function length(idx: positive := 1) return integer is begin return 0; end;
        impure function dimensions return integer is begin return 1; end;
    end protected body array_subtype_mirror_pt;

    type record_subtype_mirror_pt is protected body
        impure function length return integer is begin return 0; end;
        impure function element_name(idx: index) return string is begin return ""; end;
    end protected body record_subtype_mirror_pt;

    type access_subtype_mirror_pt is protected body
        impure function simple_name return string is begin return ""; end;
    end protected body access_subtype_mirror_pt;
end package body reflection;

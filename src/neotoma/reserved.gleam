pub const string_entry_fun_name = "string"

pub const file_entry_fun_name = "file"

pub const advance_fun_name = "advance_position___"

pub fn is_reserved_name(name: String) -> Bool {
  case name {
    s if s == string_entry_fun_name -> True
    f if f == file_entry_fun_name -> True
    a if a == advance_fun_name -> True
    _ -> False
  }
}

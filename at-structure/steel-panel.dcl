steel_panel : dialog {
  label = "型材选型 @lisp";
  : popup_list { key = "cat"; label = "类别"; width = 26; }
  : list_box { key = "items"; label = "型号"; height = 14; width = 40; }
  : row {
    : button { key = "ins"; label = "插入"; is_default = true; }
    : button { key = "cancel"; label = "取消"; is_cancel = true; }
  }
}

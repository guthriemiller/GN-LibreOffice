#!/usr/bin/env bash
set -uo pipefail
cd -- "$(dirname -- "$0")"

# Required beside this script: GNtest.for, writeup.pdf, about.txt
# Native Linux and Windows cross-builds are attempted by default on Linux.
# Override with GN_TARGETS, FC_LINUX, FC_WINDOWS, or FC_MACOS as needed.
# GN_SKIP_COMPILE=1 packages drivers already supplied under drivers/.
python3 -c "from pathlib import Path; import sys; p=Path(sys.argv[1]).read_text(encoding='utf-8'); exec(p[p.rindex('# PYTHON CODE'):])" "$0"
status=$?
echo
if [ "$status" -ne 0 ]; then
    echo "Build failed with status $status."
fi
if [ -t 0 ]; then
    read -r -p "Press Enter to close this window..." _
fi
exit "$status"

# PYTHON CODE
import os
import re
import shutil
import subprocess
import sys
import zipfile
from pathlib import Path

DRIVER_TEMPLATE = "program gn_driver\n  use iso_fortran_env, only: input_unit, error_unit\n  use GN_MOD\n  implicit none\n  integer :: m, n, info, ios, i, j, parameter_count\n  real*8 :: f0\n  real*8, allocatable :: x0(:)\n  character(len=4096) :: input_file, output_file, log_file\n  character(len=256) :: tag, line, name, value\n  external fcn\n\n  if (command_argument_count() /= 3) then\n     write(error_unit,'(A)') 'GN_DRIVER_ERROR usage: gn_driver input output log'\n     stop 2\n  endif\n  call get_command_argument(1, input_file)\n  call get_command_argument(2, output_file)\n  call get_command_argument(3, log_file)\n\n  open(20, file=trim(input_file), status='old', action='read', iostat=ios)\n  if (ios /= 0) then\n     write(error_unit,'(A)') 'GN_DRIVER_ERROR cannot open input file'\n     stop 2\n  endif\n  read(20, *, iostat=ios) m, n\n  if (ios /= 0 .or. m < 1 .or. n < 1) then\n     write(error_unit,'(A)') 'GN_DRIVER_ERROR invalid m or n'\n     stop 2\n  endif\n  allocate(x0(n))\n  do i = 1, n\n     read(20, *, iostat=ios) x0(i)\n     if (ios /= 0) then\n        write(error_unit,'(A)') 'GN_DRIVER_ERROR invalid initial x'\n        stop 2\n     endif\n  enddo\n\n  ! Optional GNin values follow x0. They change runtime module variables;\n  ! no GN source edit or recompilation is needed.\n  read(20, '(A)', iostat=ios) tag\n  if (ios == 0) then\n     if (trim(tag) /= 'GNPARAMS') then\n        write(error_unit,'(A)') 'GN_DRIVER_ERROR invalid GNin block'\n        stop 2\n     endif\n     read(20, *, iostat=ios) parameter_count\n     if (ios /= 0 .or. parameter_count < 0) then\n        write(error_unit,'(A)') 'GN_DRIVER_ERROR invalid GNin count'\n        stop 2\n     endif\n     do j = 1, parameter_count\n        read(20, '(A)', iostat=ios) line\n        if (ios /= 0) then\n           write(error_unit,'(A)') 'GN_DRIVER_ERROR incomplete GNin block'\n           stop 2\n        endif\n        read(line, *, iostat=ios) name, value\n        if (ios == 0) call apply_gnin(trim(name), trim(value), ios)\n        if (ios /= 0) then\n           write(error_unit,'(A)') 'GN_DRIVER_ERROR invalid GNin parameter: '//trim(name)\n           stop 2\n        endif\n     enddo\n  endif\n  close(20)\n\n  ! GNunit is normally 6. Reconnect exactly that unit to a private file.\n  ! Protocol records use error_unit, so they can never contaminate GNout.\n  open(GNunit, file=trim(log_file), status='replace', action='write', iostat=ios)\n  if (ios /= 0) then\n     write(error_unit,'(A)') 'GN_DRIVER_ERROR cannot open GNunit log'\n     stop 2\n  endif\n\n  call GN(fcn, m, n, info, x0, f0)\n  close(GNunit)\n\n  open(21, file=trim(output_file), status='replace', action='write', iostat=ios)\n  if (ios /= 0) then\n     write(error_unit,'(A)') 'GN_DRIVER_ERROR cannot open output file'\n     stop 2\n  endif\n  write(21, '(3I12)') info, iter, nfcn\n  write(21, '(ES25.16E3)') f0\n  do i = 1, n\n     write(21, '(ES25.16E3)') x0(i)\n  enddo\n  close(21)\n\ncontains\n\n  subroutine apply_gnin(parameter_name, parameter_value, status)\n    character(len=*), intent(in) :: parameter_name, parameter_value\n    integer, intent(out) :: status\n    character(len=256) :: key\n    integer :: last\n    key = upper(trim(parameter_name))\n    ! External GNin names omit the Fortran trailing underscore. Accept the\n    ! older underscore spelling too so existing GNin sheets keep working.\n    last = len_trim(key)\n    if (last > 0) then\n       if (key(last:last) == '_') key(last:last) = ' '\n    endif\n    status = 0\n    select case(trim(key))\n@GN_APPLY@\n    case default\n       status = -1\n    end select\n  end subroutine apply_gnin\n\n  function upper(text) result(converted)\n    character(len=*), intent(in) :: text\n    character(len=len(text)) :: converted\n    integer :: k, code\n    do k = 1, len(text)\n       code = iachar(text(k:k))\n       if (code >= iachar('a') .and. code <= iachar('z')) then\n          converted(k:k) = achar(code - 32)\n       else\n          converted(k:k) = text(k:k)\n       endif\n    enddo\n  end function upper\n\nend program gn_driver\n\nsubroutine fcn(m, n, x, r)\n  use iso_fortran_env, only: input_unit, error_unit\n  implicit none\n  integer, intent(in) :: m, n\n  real*8, intent(in) :: x(n)\n  real*8, intent(out) :: r(m)\n  integer :: i, ios\n\n  write(error_unit, '(A)') 'GN_EVAL'\n  do i = 1, n\n     write(error_unit, '(ES25.16E3)') x(i)\n  enddo\n  flush(error_unit)\n\n  read(input_unit, *, iostat=ios) r\n  if (ios /= 0) then\n     write(error_unit, '(A)') 'GN_DRIVER_ERROR could not read residuals'\n     stop 3\n  endif\nend subroutine fcn"
MACRO_TEMPLATE = 'import math\nimport os\nimport re\nimport shutil\nimport subprocess\nimport tempfile\n\nimport uno\nimport unohelper\nfrom com.sun.star.awt import XActionListener, XTopWindowListener\nfrom com.sun.star.view import XSelectionChangeListener\n\nEXT_ID = "org.guthriemiller.GN"\nDRIVER_NAME = "gn_driver.exe" if os.name == "nt" else "gn_driver"\n_MAIN = None\n_MAIN_POSITION = None\n_PICK = None\n_PICK_WATCH = None\n_PICK_CONTROLLER = None\n_LISTENERS = []\n\n\ndef _ctx():\n    return XSCRIPTCONTEXT.getComponentContext()\n\n\ndef _doc():\n    doc = XSCRIPTCONTEXT.getDocument()\n    if doc is None or not hasattr(doc, "Sheets"):\n        desktop = _ctx().ServiceManager.createInstanceWithContext(\n            "com.sun.star.frame.Desktop", _ctx())\n        doc = desktop.CurrentComponent\n    if doc is None or not hasattr(doc, "Sheets"):\n        raise RuntimeError("Open a LibreOffice Calc document first.")\n    return doc\n\n\ndef _message(text, error=True):\n    try:\n        doc = _doc()\n        parent = doc.CurrentController.Frame.ContainerWindow\n    except Exception:\n        parent = None\n    kind = "ERRORBOX" if error else "INFOBOX"\n    toolkit = _ctx().ServiceManager.createInstanceWithContext(\n        "com.sun.star.awt.Toolkit", _ctx())\n    box = toolkit.createMessageBox(\n        parent, uno.Enum("com.sun.star.awt.MessageBoxType", kind),\n        1, "GN", str(text))\n    box.execute()\n\n\ndef _package_file(name):\n    provider = _ctx().getValueByName(\n        "/singletons/com.sun.star.deployment.PackageInformationProvider")\n    location = provider.getPackageLocation(EXT_ID)\n    return os.path.join(uno.fileUrlToSystemPath(location), name)\n\n\ndef _open_resource(name):\n    path = _package_file(name)\n    if not os.path.isfile(path):\n        _message("Cannot find bundled resource: " + name)\n        return\n    try:\n        shell = _ctx().ServiceManager.createInstanceWithContext(\n            "com.sun.star.system.SystemShellExecute", _ctx())\n        shell.execute(uno.systemPathToFileUrl(path), "", 0)\n    except Exception:\n        try:\n            if os.name == "nt":\n                os.startfile(path)\n            else:\n                subprocess.Popen(["xdg-open", path])\n        except Exception as exc:\n            _message("Cannot open " + name + ": " + str(exc))\n\n\nclass _Action(unohelper.Base, XActionListener):\n    def __init__(self, callback):\n        self.callback = callback\n\n    def actionPerformed(self, event):\n        self.callback()\n\n    def disposing(self, event):\n        pass\n\n\nclass _SelectionWatch(unohelper.Base, XSelectionChangeListener):\n    def __init__(self, callback):\n        self.callback = callback\n\n    def selectionChanged(self, event):\n        self.callback()\n\n    def disposing(self, event):\n        pass\n\n\nclass _WindowWatch(unohelper.Base, XTopWindowListener):\n    def __init__(self, closing):\n        self.closing = closing\n\n    def windowClosing(self, event):\n        self.closing()\n\n    def windowOpened(self, event): pass\n    def windowActivated(self, event): pass\n    def windowDeactivated(self, event): pass\n    def windowIconified(self, event): pass\n    def windowDeiconified(self, event): pass\n    def windowClosed(self, event): pass\n    def disposing(self, event): pass\n\n\ndef _new_dialog(title, width, height, x=120, y=120):\n    smgr = _ctx().ServiceManager\n    dlg = smgr.createInstanceWithContext("com.sun.star.awt.UnoControlDialog", _ctx())\n    model = smgr.createInstanceWithContext("com.sun.star.awt.UnoControlDialogModel", _ctx())\n    # Fixed-size dialogs cannot be shrunk until their action buttons disappear.\n    try:\n        model.setPropertyValue("Sizeable", False)\n        model.setPropertyValue("Closeable", True)\n        model.setPropertyValue("Width", width)\n        model.setPropertyValue("Height", height)\n    except Exception:\n        pass\n    dlg.setModel(model)\n    dlg.Title = title\n    toolkit = smgr.createInstanceWithContext("com.sun.star.awt.Toolkit", _ctx())\n    dlg.createPeer(toolkit, None)\n    dlg.setPosSize(x, y, width, height, 15)\n    return dlg\n\n\ndef _button(dlg, name, label, x, y, w, h, callback, default=False):\n    model = dlg.getModel().createInstance("com.sun.star.awt.UnoControlButtonModel")\n    model.Name = name\n    model.Label = label\n    model.setPropertyValue("DefaultButton", bool(default))\n    dlg.getModel().insertByName(name, model)\n    control = dlg.getControl(name)\n    control.setPosSize(x, y, w, h, 15)\n    listener = _Action(callback)\n    control.addActionListener(listener)\n    _LISTENERS.append(listener)\n    return control\n\n\ndef _show_resources(control):\n    popup = _ctx().ServiceManager.createInstanceWithContext(\n        "com.sun.star.awt.PopupMenu", _ctx())\n    popup.insertItem(1, "GN about", 0, 0)\n    popup.insertItem(2, "GN writeup", 0, 1)\n    popup.insertItem(3, "GNtest.for (Fortran source)", 0, 2)\n    where = uno.createUnoStruct("com.sun.star.awt.Rectangle")\n    where.Y = control.getPosSize().Height\n    selected = popup.execute(control.getPeer(), where, 0)\n    if selected == 1:\n        _open_resource("about.txt")\n    elif selected == 2:\n        _open_resource("writeup.pdf")\n    elif selected == 3:\n        _open_resource("GNtest.for")\n\n\ndef _label(dlg, name, text, x, y, w, h, bold=False):\n    model = dlg.getModel().createInstance("com.sun.star.awt.UnoControlFixedTextModel")\n    model.Name = name\n    model.Label = text\n    if bold:\n        font = model.FontDescriptor\n        font.Weight = 150.0\n        model.FontDescriptor = font\n    dlg.getModel().insertByName(name, model)\n    dlg.getControl(name).setPosSize(x, y, w, h, 15)\n\n\ndef _dispose_main():\n    global _MAIN, _MAIN_POSITION\n    if _MAIN is not None:\n        try:\n            position = _MAIN.getPosSize()\n            _MAIN_POSITION = (position.X, position.Y)\n        except Exception:\n            pass\n        try:\n            _MAIN.dispose()\n        except Exception:\n            pass\n        _MAIN = None\n\n\ndef _show_dialog(doc):\n    global _MAIN\n    if _MAIN is not None:\n        try:\n            _MAIN.getPeer().toFront()\n            return\n        except Exception:\n            _dispose_main()\n\n    if _MAIN_POSITION is None:\n        x, y = 120, 120\n    else:\n        x, y = _MAIN_POSITION\n    dlg = _new_dialog("GN Solver", 144, 77, x=x, y=y)\n    _MAIN = dlg\n    _button(dlg, "xcells", "x cells", 5, 5, 134, 18,\n            lambda: _show_pick(doc, "x"))\n    _button(dlg, "ycells", "y cells", 5, 28, 134, 18,\n            lambda: _show_pick(doc, "y"))\n    _button(dlg, "resources", "☰", 5, 51, 20, 21,\n            lambda: _show_resources(dlg.getControl("resources")))\n    _button(dlg, "solve", "Solve y(x)=0", 28, 51, 111, 21,\n            lambda: _solve(doc), default=True)\n    watcher = _WindowWatch(_dispose_main)\n    dlg.addTopWindowListener(watcher)\n    _LISTENERS.append(watcher)\n    dlg.setVisible(True)\n    dlg.getPeer().toFront()\n\n\ndef GN_Dialog():\n    try:\n        _show_dialog(_doc())\n    except Exception as exc:\n        _message(str(exc))\n\n\ndef GN_About():\n    _open_resource("about.txt")\n\n\ndef GN_Writeup():\n    _open_resource("writeup.pdf")\n\n\n_CELL_RE = re.compile(\n    r"^\\$?([A-Za-z]{1,3})\\$?([0-9]+)(?::\\$?([A-Za-z]{1,3})\\$?([0-9]+))?$")\n\n\ndef _column(text):\n    value = 0\n    for char in text.upper():\n        value = value * 26 + ord(char) - ord("A") + 1\n    return value - 1\n\n\ndef _active_sheet_index(doc):\n    sheet = doc.CurrentController.ActiveSheet\n    return sheet.getCellByPosition(0, 0).CellAddress.Sheet\n\n\ndef _parse_ref(doc, text):\n    text = text.strip()\n    sheet_name = None\n    cells = text\n\n    # AbsoluteName uses $\'quoted sheet\'.$A$1, including doubled apostrophes.\n    quoted = re.match(r"^\\$?\'((?:[^\']|\'\')+)\'\\.\\s*(.+)$", text)\n    plain = re.match(r"^\\$?([^\\.$]+)\\.\\s*(.+)$", text)\n    if quoted:\n        sheet_name = quoted.group(1).replace("\'\'", "\'")\n        cells = quoted.group(2).strip()\n    elif plain:\n        sheet_name = plain.group(1)\n        cells = plain.group(2).strip()\n\n    if sheet_name is None:\n        sheet_idx = _active_sheet_index(doc)\n    else:\n        sheets = doc.Sheets\n        if not sheets.hasByName(sheet_name):\n            raise ValueError("Cannot find sheet: " + sheet_name)\n        sheet = sheets.getByName(sheet_name)\n        sheet_idx = sheet.getCellByPosition(0, 0).CellAddress.Sheet\n\n    match = _CELL_RE.match(cells)\n    if not match:\n        raise ValueError("Cannot understand the reference: " + text)\n    c1 = _column(match.group(1))\n    r1 = int(match.group(2)) - 1\n    c2 = _column(match.group(3)) if match.group(3) else c1\n    r2 = int(match.group(4)) - 1 if match.group(4) else r1\n    if c2 < c1:\n        c1, c2 = c2, c1\n    if r2 < r1:\n        r1, r2 = r2, r1\n    if c1 != c2 and r1 != r2:\n        raise ValueError("An x or y block must be one row or one column.")\n\n    sheet = doc.Sheets.getByIndex(sheet_idx)\n    horizontal = r1 == r2 and c2 > c1\n    count = c2 - c1 + 1 if horizontal else r2 - r1 + 1\n    block = sheet.getCellRangeByPosition(c1, r1, c2, r2)\n    return {\n        "sheet_idx": sheet_idx,\n        "col": c1,\n        "row": r1,\n        "count": count,\n        "horizontal": horizontal,\n        "content": block.AbsoluteName,\n    }\n\n\ndef _cell(doc, block, index):\n    sheet = doc.Sheets.getByIndex(block["sheet_idx"])\n    if block["horizontal"]:\n        return sheet.getCellByPosition(block["col"] + index, block["row"])\n    return sheet.getCellByPosition(block["col"], block["row"] + index)\n\n\ndef _validate_block(doc, block, kind):\n    for index in range(block["count"]):\n        cell = _cell(doc, block, index)\n        if kind == "x":\n            if cell.getType().value != "VALUE":\n                raise ValueError("x cell %s is not numeric." % cell.AbsoluteName)\n        else:\n            if not cell.getFormula().startswith("="):\n                raise ValueError("y cell %s is not a formula." % cell.AbsoluteName)\n\n\ndef _mark_block(doc, block, kind):\n    _validate_block(doc, block, kind)\n    name = "GN_Parameters" if kind == "x" else "GN_Residuals"\n    named = doc.NamedRanges\n    if named.hasByName(name):\n        named.removeByName(name)\n    sheet = doc.Sheets.getByIndex(block["sheet_idx"])\n    origin = sheet.getCellByPosition(block["col"], block["row"]).CellAddress\n    named.addNewByName(name, block["content"], origin, 0)\n\n\ndef _named_block(doc, name):\n    named = doc.NamedRanges\n    if not named.hasByName(name):\n        return None\n    content = named.getByName(name).Content\n    try:\n        return _parse_ref(doc, content)\n    except ValueError:\n        # Deleting cells or sheets can leave GN_Residuals or GN_Parameters\n        # as #REF!. Treat that broken name as absent so the picker can replace it.\n        return None\n\n\ndef _selection_ref(doc):\n    try:\n        selection = doc.CurrentController.getSelection()\n    except Exception:\n        try:\n            selection = doc.CurrentSelection\n        except Exception:\n            return ""\n    if selection is None:\n        return ""\n\n    try:\n        reference = selection.AbsoluteName\n        if reference:\n            return reference\n    except Exception:\n        pass\n\n    # Some Calc selections expose only addresses, particularly when a range\n    # is selected while a non-modal dialog has focus.\n    addresses = None\n    try:\n        addresses = [selection.getRangeAddress()]\n    except Exception:\n        try:\n            addresses = [selection.RangeAddress]\n        except Exception:\n            try:\n                addresses = list(selection.getRangeAddresses())\n            except Exception:\n                try:\n                    cell = selection.getCellAddress()\n                    sheet = doc.Sheets.getByIndex(cell.Sheet)\n                    return sheet.getCellByPosition(\n                        cell.Column, cell.Row).AbsoluteName\n                except Exception:\n                    return ""\n\n    if len(addresses) != 1:\n        return ""\n    try:\n        address = addresses[0]\n        sheet = doc.Sheets.getByIndex(address.Sheet)\n        block = sheet.getCellRangeByPosition(\n            address.StartColumn, address.StartRow,\n            address.EndColumn, address.EndRow)\n        return block.AbsoluteName\n    except Exception:\n        return ""\n\n\ndef _remove_pick_watch():\n    global _PICK_WATCH, _PICK_CONTROLLER\n    if _PICK_WATCH is not None:\n        try:\n            _PICK_CONTROLLER.removeSelectionChangeListener(_PICK_WATCH)\n        except Exception:\n            pass\n    _PICK_WATCH = None\n    _PICK_CONTROLLER = None\n\n\ndef _close_pick(doc):\n    global _PICK\n    _remove_pick_watch()\n    if _PICK is not None:\n        try:\n            _PICK.dispose()\n        except Exception:\n            pass\n        _PICK = None\n    _show_dialog(doc)\n\n\ndef _show_pick(doc, kind):\n    global _PICK, _PICK_WATCH, _PICK_CONTROLLER\n    _remove_pick_watch()\n    _dispose_main()\n    if _PICK is not None:\n        try:\n            _PICK.dispose()\n        except Exception:\n            _PICK = None\n\n    range_name = "GN_Parameters" if kind == "x" else "GN_Residuals"\n    existing = _named_block(doc, range_name)\n    current = existing["content"] if existing is not None else ""\n    opening_selection = _selection_ref(doc)\n    initial = current or opening_selection\n\n    title = "select x cells (numbers)" if kind == "x" else "select y cells (formulas)"\n    dlg = _new_dialog(title, 390, 64, x=300, y=80)\n    _PICK = dlg\n    model = dlg.getModel().createInstance("com.sun.star.awt.UnoControlEditModel")\n    model.Name = "reference"\n    dlg.getModel().insertByName("reference", model)\n    edit = dlg.getControl("reference")\n    edit.setPosSize(5, 6, 380, 22, 15)\n    edit.Text = initial\n    try:\n        model.setPropertyValue("Text", initial)\n    except Exception:\n        pass\n    state = {\n        "initial": initial,\n        "current": current,\n        "opening_selection": opening_selection,\n    }\n\n    def accept():\n        typed = edit.Text.strip()\n        selected = _selection_ref(doc)\n        if selected and selected != state["opening_selection"]:\n            # The normal workflow: highlight a new Calc block, then click OK.\n            reference = selected\n        elif typed != state["initial"]:\n            # Retain the ability to type or edit a reference directly.\n            reference = typed\n        else:\n            # Merely inspecting the current range must not replace it with an\n            # unrelated cell that happened to be selected when the form opened.\n            reference = state["current"] or selected or typed\n        try:\n            block = _parse_ref(doc, reference)\n            _mark_block(doc, block, kind)\n        except Exception as exc:\n            _message(str(exc))\n            return\n        _close_pick(doc)\n\n    _button(dlg, "ok", "OK", 5, 35, 70, 22, accept, default=True)\n    _button(dlg, "cancel", "Cancel", 81, 35, 70, 22,\n            lambda: _close_pick(doc))\n    watcher = _WindowWatch(lambda: _close_pick(doc))\n    dlg.addTopWindowListener(watcher)\n    _LISTENERS.append(watcher)\n\n    def selection_changed():\n        selected = _selection_ref(doc)\n        if selected:\n            edit.Text = selected\n\n    _PICK_CONTROLLER = doc.CurrentController\n    _PICK_WATCH = _SelectionWatch(selection_changed)\n    _LISTENERS.append(_PICK_WATCH)\n    _PICK_CONTROLLER.addSelectionChangeListener(_PICK_WATCH)\n\n    dlg.setVisible(True)\n    if initial:\n        edit.Text = initial\n    dlg.getPeer().toFront()\n\n\ndef _append_gnout(doc, log_path):\n    sheets = doc.Sheets\n    is_new = not sheets.hasByName("GNout")\n    if is_new:\n        sheets.insertNewByName("GNout", sheets.getCount())\n    sheet = sheets.getByName("GNout")\n\n    if is_new:\n        row = 0\n    else:\n        cursor = sheet.createCursor()\n        cursor.gotoEndOfUsedArea(False)\n        end = cursor.RangeAddress\n        if end.EndColumn == 0 and end.EndRow == 0 and not sheet.getCellByPosition(0, 0).String:\n            row = 0\n        else:\n            row = end.EndRow + 1\n\n    with open(log_path, "r", encoding="utf-8", errors="replace", newline="") as stream:\n        text = stream.read()\n    text = text.replace("\\r\\n", "\\n").replace("\\r", "\\n")\n    lines = text.split("\\n")\n    if lines and lines[-1] == "":\n        lines.pop()\n\n    for line in lines:\n        # A single space makes a blank Fortran line occupy a real used row;\n        # setString("") would be overwritten by the next append operation.\n        sheet.getCellByPosition(0, row).setString(line if line else " ")\n        row += 1\n    # Do not activate GNout or change the current selection. The user stays\n    # on the working worksheet and can inspect GNout explicitly when desired.\n\n\ndef _evaluate(doc, xblock, yblock, values):\n    for index, value in enumerate(values):\n        _cell(doc, xblock, index).setValue(value)\n    doc.calculateAll()\n\n    residuals = []\n    for index in range(yblock["count"]):\n        cell = _cell(doc, yblock, index)\n        value = cell.getValue()\n        if cell.getError() != 0 or not math.isfinite(value):\n            value = 1.0e150\n        residuals.append(value)\n    return residuals\n\n\n# This placeholder is replaced at build time from GN_MOD in GNtest.for.\nGN_DEFAULTS = @GN_DEFAULTS@\n\n\ndef _fill_gnin(sheet):\n    sheet.getCellByPosition(0, 0).setString("GN parameter")\n    sheet.getCellByPosition(1, 0).setString("Value")\n    for row, (name, value) in enumerate(GN_DEFAULTS, start=1):\n        sheet.getCellByPosition(0, row).setString(name)\n        sheet.getCellByPosition(1, row).setString(value)\n\n\ndef _gnin_values(doc):\n    sheets = doc.Sheets\n    if not sheets.hasByName("GNin"):\n        sheets.insertNewByName("GNin", sheets.getCount())\n    sheet = sheets.getByName("GNin")\n    # Removing and reinstalling the extension does not remove sheets from an\n    # open document. If the user cleared GNin, restore its complete defaults.\n    if not sheet.getCellByPosition(0, 1).String.strip():\n        _fill_gnin(sheet)\n\n    # Canonical GNin names have no trailing underscore. Also accept the\n    # original spellings so existing GNin sheets continue to work.\n    known = {}\n    for name, default in GN_DEFAULTS:\n        known[name.lower()] = name\n        known[(name + "_").lower()] = name\n    values = []\n    row = 1\n    while True:\n        entered_name = sheet.getCellByPosition(0, row).String.strip()\n        if not entered_name:\n            break\n        # iscale is a module switch, not one of GN\'s 14 optional arguments.\n        # Ignore rows left by older extensions; new GNin sheets omit it.\n        if entered_name.lower().rstrip("_") == "iscale":\n            row += 1\n            continue\n        canonical = known.get(entered_name.lower())\n        if canonical is None:\n            raise ValueError("Unknown GNin parameter: " + entered_name)\n        cell = sheet.getCellByPosition(1, row)\n        if cell.getType().value == "VALUE":\n            value = "%.17g" % cell.getValue()\n        else:\n            value = cell.String.strip()\n        if value:\n            if canonical == "NewtStep1st":\n                logical = value.lower()\n                if logical in ("true", "yes", "1"):\n                    value = ".true."\n                elif logical in ("false", "no", "0"):\n                    value = ".false."\n            values.append((canonical, value))\n        row += 1\n    return values\n\n\ndef _solve(doc):\n    process = None\n    tempdir = None\n    try:\n        xblock = _named_block(doc, "GN_Parameters")\n        yblock = _named_block(doc, "GN_Residuals")\n        if xblock is None or yblock is None:\n            raise ValueError("Use the x cells and y cells buttons before Solve.")\n        _validate_block(doc, xblock, "x")\n        _validate_block(doc, yblock, "y")\n\n        tempdir = tempfile.mkdtemp(prefix="gn-solver-")\n        driver = os.path.join(tempdir, DRIVER_NAME)\n        shutil.copyfile(_package_file(DRIVER_NAME), driver)\n        if os.name != "nt":\n            os.chmod(driver, 0o755)\n        input_path = os.path.join(tempdir, "input.txt")\n        output_path = os.path.join(tempdir, "output.txt")\n        log_path = os.path.join(tempdir, "gnunit.txt")\n\n        initial = [_cell(doc, xblock, i).getValue() for i in range(xblock["count"])]\n        parameters = _gnin_values(doc)\n        with open(input_path, "w", encoding="ascii") as stream:\n            stream.write("%d %d\\n" % (yblock["count"], xblock["count"]))\n            for value in initial:\n                stream.write("%.17g\\n" % value)\n            stream.write("GNPARAMS\\n%d\\n" % len(parameters))\n            for name, value in parameters:\n                stream.write("%s %s\\n" % (name, value))\n\n        env = os.environ.copy()\n        env["GFORTRAN_UNBUFFERED_ALL"] = "1"\n        process = subprocess.Popen(\n            [driver, input_path, output_path, log_path],\n            stdin=subprocess.PIPE, stdout=subprocess.DEVNULL,\n            stderr=subprocess.PIPE, text=True, bufsize=1,\n            cwd=tempdir, env=env,\n            creationflags=(getattr(subprocess, "CREATE_NO_WINDOW", 0)\n                           if os.name == "nt" else 0))\n        diagnostics = []\n\n        while True:\n            line = process.stderr.readline()\n            if line == "":\n                break\n            if line.strip() != "GN_EVAL":\n                diagnostics.append(line.rstrip("\\n"))\n                continue\n\n            values = []\n            for unused in range(xblock["count"]):\n                xline = process.stderr.readline()\n                if xline == "":\n                    raise RuntimeError("The GN driver stopped during an evaluation.")\n                values.append(float(xline.strip()))\n            residuals = _evaluate(doc, xblock, yblock, values)\n            process.stdin.write(" ".join("%.17g" % value for value in residuals) + "\\n")\n            process.stdin.flush()\n\n        process.stdin.close()\n        returncode = process.wait()\n        if os.path.isfile(log_path):\n            _append_gnout(doc, log_path)\n\n        if returncode != 0 or not os.path.isfile(output_path):\n            detail = "\\n".join(item for item in diagnostics if item.strip())\n            raise RuntimeError("GN driver failed." + ("\\n" + detail if detail else ""))\n\n        with open(output_path, "r", encoding="ascii") as stream:\n            result = stream.read().split()\n        if len(result) < 4 + xblock["count"]:\n            raise RuntimeError("GN driver returned an incomplete result.")\n        final_x = [float(value) for value in result[4:4 + xblock["count"]]]\n        for index, value in enumerate(final_x):\n            _cell(doc, xblock, index).setValue(value)\n        doc.calculateAll()\n        if _MAIN is not None:\n            _MAIN.getPeer().toFront()\n\n    except Exception as exc:\n        _message(str(exc))\n    finally:\n        if process is not None and process.poll() is None:\n            process.kill()\n            process.wait()\n        if tempdir is not None:\n            shutil.rmtree(tempdir, ignore_errors=True)'
ADDONS_TEMPLATE = '<?xml version="1.0" encoding="UTF-8"?>\n<oor:items xmlns:oor="http://openoffice.org/2001/registry"\n xmlns:xs="http://www.w3.org/2001/XMLSchema"\n xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">\n <item oor:path="/org.openoffice.Office.Addons/AddonUI/OfficeMenuBarMerging">\n  <node oor:name="org.guthriemiller.GN" oor:op="replace">\n   <node oor:name="GN_Menu" oor:op="replace">\n    <prop oor:name="MergePoint" oor:type="xs:string">\n     <value>.uno:ToolsMenu\\.uno:SolverDialog</value>\n    </prop>\n    <prop oor:name="MergeCommand" oor:type="xs:string"><value>AddAfter</value></prop>\n    <prop oor:name="MergeFallback" oor:type="xs:string"><value>AddPath</value></prop>\n    <prop oor:name="MergeContext" oor:type="xs:string">\n     <value>com.sun.star.sheet.SpreadsheetDocument</value>\n    </prop>\n    <node oor:name="MenuItems">\n     <node oor:name="gn_1_dialog" oor:op="replace">\n      <prop oor:name="URL" oor:type="xs:string">\n       <value>vnd.sun.star.script:GNwindows.oxt|python|gn_macro.py$GN_Dialog?language=Python&amp;location=user:uno_packages</value>\n      </prop>\n      <prop oor:name="Title" oor:type="xs:string"><value>GN Solver</value></prop>\n      <prop oor:name="Target" oor:type="xs:string"><value>_self</value></prop>\n      <prop oor:name="Context" oor:type="xs:string">\n       <value>com.sun.star.sheet.SpreadsheetDocument</value>\n      </prop>\n     </node>\n    </node>\n   </node>\n  </node>\n </item>\n</oor:items>'
MANIFEST_TEMPLATE = '<?xml version="1.0" encoding="UTF-8"?>\n<manifest:manifest xmlns:manifest="http://openoffice.org/2001/manifest">\n <manifest:file-entry manifest:full-path="/" manifest:media-type="application/vnd.sun.star.package-bundle"/>\n <manifest:file-entry manifest:full-path="Addons.xcu" manifest:media-type="application/vnd.sun.star.configuration-data"/>\n <manifest:file-entry manifest:full-path="python/" manifest:media-type="application/vnd.sun.star.framework-script"/>\n <manifest:file-entry manifest:full-path="gn_driver.exe" manifest:media-type="application/octet-stream"/>\n <manifest:file-entry manifest:full-path="writeup.pdf" manifest:media-type="application/pdf"/>\n <manifest:file-entry manifest:full-path="about.txt" manifest:media-type="text/plain"/>\n <manifest:file-entry manifest:full-path="GNtest.for" manifest:media-type="text/plain"/>\n</manifest:manifest>'
DESCRIPTION_TEMPLATE = '<?xml version="1.0" encoding="UTF-8"?>\n<description xmlns="http://openoffice.org/extensions/description/2006"\n xmlns:xlink="http://www.w3.org/1999/xlink">\n <identifier value="org.guthriemiller.GN"/>\n <version value="3.6.0"/>\n <display-name><name lang="en">GN</name></display-name>\n <publisher><name>Kenneth Klare, Guthrie Miller</name></publisher>\n <extension-description><src lang="en" xlink:href="about.txt"/></extension-description>\n</description>'

PARAMETERS = (
    ("absTol", ("absTol", "absTol_")),
    ("derivStp", ("derivStp", "derivStp_")),
    ("relTol", ("relTol", "relTol_")),
    ("stpTol", ("stpTol", "stpTol_")),
    ("iprint", ("iprint", "iprint_")),
    ("limit", ("limit", "limit_")),
    ("NewtStep1st", ("NewtStep1st", "NewtStep1st_")),
    ("MXbad", ("MXbad", "MXbad_")),
    ("Zconsec", ("Zconsec", "Zconsec_")),
    ("Zhigh", ("Zhigh", "Zhigh_")),
    ("Zlow", ("Zlow", "Zlow_")),
    ("ZCP", ("ZCP_", "ZCP")),
    ("ZCPmax", ("ZCPmax", "ZCPmax_")),
    ("ZCPmin", ("ZCPmin", "ZCPmin_")),
)


def extract_module(source):
    lines = []
    copying = False
    for line in source.splitlines():
        if re.match(r"(?i)^[ \t]*module[ \t]+GN_MOD([ \t]|$)", line):
            copying = True
        if copying:
            lines.append(line)
        if copying and re.match(r"(?i)^[ \t]*end[ \t]*module([ \t]|$)", line):
            break
    result = "\n".join(lines) + ("\n" if lines else "")
    if not re.search(r"(?i)^[ \t]*module[ \t]+GN_MOD", result, re.MULTILINE):
        raise RuntimeError("could not extract module GN_MOD from GNtest.for")
    return result


def source_defaults(module_source):
    declarations = re.split(
        r"(?im)^[ \t]*contains\b", module_source, maxsplit=1)[0]
    declarations = "\n".join(
        line.split("!", 1)[0] for line in declarations.splitlines())
    defaults = []
    apply_lines = []
    missing = []
    for external, candidates in PARAMETERS:
        internal = None
        value = None
        for candidate in candidates:
            match = re.search(
                r"(?i)(?<![A-Za-z0-9_])" + re.escape(candidate) +
                r"\s*=\s*([^,\s!]+)", declarations)
            if match:
                internal = candidate
                value = match.group(1)
                break
        if internal is None:
            missing.append("/".join(candidates))
        else:
            defaults.append((external, value))
            apply_lines.append(
                "    case('%s');       read(parameter_value, *, iostat=status) %s" %
                (external.upper(), internal))
    if missing:
        raise RuntimeError("missing GN_MOD defaults: " + ", ".join(missing))
    default_text = "(\n" + "".join(
        "    (%r, %r),\n" % item for item in defaults) + ")"
    return default_text, "\n".join(apply_lines)


import tempfile


TARGETS = (
    "linux-x86_64",
    "windows-x86_64",
    "macos-x86_64",
    "macos-arm64",
)


def macro_portable(template):
    template = template.replace(
        "import os\nimport re", "import os\nimport platform\nimport re", 1)
    template = template.replace(
        'DRIVER_NAME = "gn_driver.exe" if os.name == "nt" else "gn_driver"\n',
        "", 1)
    template = template.replace(
        "            else:\n                subprocess.Popen([\"xdg-open\", path])",
        "            elif platform.system() == \"Darwin\":\n"
        "                subprocess.Popen([\"open\", path])\n"
        "            else:\n"
        "                subprocess.Popen([\"xdg-open\", path])", 1)
    marker = "def _open_resource(name):\n"
    helper = '''def _driver_resource():
    system = platform.system().lower()
    machine = platform.machine().lower()
    if machine in ("amd64", "x86_64", "x64"):
        arch = "x86_64"
    elif machine in ("arm64", "aarch64"):
        arch = "arm64"
    else:
        arch = machine or "unknown"
    if system == "windows":
        target = "windows-" + arch
    elif system == "linux":
        target = "linux-" + arch
    elif system == "darwin":
        target = "macos-" + arch
    else:
        raise RuntimeError("GN does not support this operating system: " + system)
    filename = "gn_driver.exe" if system == "windows" else "gn_driver"
    resource = "drivers/" + target + "/" + filename
    if not os.path.isfile(_package_file(resource)):
        raise RuntimeError(
            "This GN package has no driver for " + target + ".\\n"
            "Install a GN.oxt built with that platform's driver included.")
    return resource


'''
    if marker not in template:
        raise RuntimeError("could not insert platform driver selection")
    template = template.replace(marker, helper + marker, 1)
    old = '''        driver = os.path.join(tempdir, DRIVER_NAME)
        shutil.copyfile(_package_file(DRIVER_NAME), driver)
'''
    new = '''        driver_resource = _driver_resource()
        driver = os.path.join(tempdir, os.path.basename(driver_resource))
        shutil.copyfile(_package_file(driver_resource), driver)
'''
    if old not in template:
        raise RuntimeError("could not update driver copy logic")
    return template.replace(old, new, 1)


def find_compiler(target):
    if target.startswith("linux"):
        explicit = os.environ.get("FC_LINUX") or os.environ.get("FC")
        candidates = ("gfortran", "gfortran-12")
    elif target.startswith("windows"):
        explicit = os.environ.get("FC_WINDOWS") or os.environ.get("FC")
        candidates = (
            "x86_64-w64-mingw32-gfortran",
            "x86_64-w64-mingw32-gfortran-win32",
            "x86_64-w64-mingw32-gfortran-posix",
        )
    else:
        explicit = os.environ.get("FC_MACOS") or os.environ.get("FC")
        candidates = ("gfortran", "gfortran-15", "gfortran-14", "gfortran-13")
    if explicit:
        if shutil.which(explicit) is None:
            raise RuntimeError("Compiler for %s was not found: %s" % (target, explicit))
        return explicit
    for candidate in candidates:
        if shutil.which(candidate) is not None:
            return candidate
    return None


def requested_targets():
    explicit = os.environ.get("GN_TARGETS", "").strip()
    if explicit:
        result = tuple(item.strip() for item in explicit.split(",") if item.strip())
        unknown = sorted(set(result) - set(TARGETS))
        if unknown:
            raise RuntimeError("Unknown GN_TARGETS entries: " + ", ".join(unknown))
        return result
    if sys.platform.startswith("linux"):
        return ("linux-x86_64", "windows-x86_64")
    if sys.platform == "darwin":
        machine = os.uname().machine.lower()
        return ("macos-arm64" if machine == "arm64" else "macos-x86_64",)
    return ()


def compile_target(target, root, build, oxt, module_source, driver_source):
    compiler = find_compiler(target)
    if compiler is None:
        raise RuntimeError(
            "No compiler found for %s. Install the appropriate GNU Fortran "
            "compiler or set FC_LINUX / FC_WINDOWS / FC_MACOS." % target)
    print("=== Compiling %s with %s ===" % (target, compiler))
    filename = "gn_driver.exe" if target.startswith("windows") else "gn_driver"
    destination = build / "drivers" / target / filename
    destination.parent.mkdir(parents=True, exist_ok=True)
    flags = ["-O2", "-std=legacy"]
    if target.startswith("macos"):
        flags += ["-static-libgfortran", "-static-libgcc"]
    else:
        flags += ["-static"]
    # Compile in native temporary storage. This avoids filesystem quirks with
    # some cross-linkers writing directly to network or shared mount points.
    with tempfile.TemporaryDirectory(prefix="gn-" + target + "-") as temporary:
        work = Path(temporary)
        (work / "GN.for").write_text(module_source, encoding="utf-8")
        (work / "gn_driver.f90").write_text(driver_source, encoding="utf-8")
        output = work / filename
        command = [compiler] + flags + [
            "-J.", "GN.for", "gn_driver.f90", "-o", filename,
        ]
        subprocess.run(command, cwd=str(work), check=True)
        shutil.copyfile(output, destination)
    print("    -> %s" % destination.relative_to(build))


def include_prebuilt(root, build):
    source = root / "drivers"
    if not source.is_dir():
        return []
    included = []
    for target in TARGETS:
        filename = "gn_driver.exe" if target.startswith("windows") else "gn_driver"
        driver = source / target / filename
        if driver.is_file():
            destination = build / "drivers" / target / filename
            destination.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(driver, destination)
            included.append(target)
            print("=== Including prebuilt driver: %s ===" % target)
    return included


def main():
    root = Path.cwd()
    print("=== Building cross-platform GN.oxt in %s ===" % root)
    for required in ("GNtest.for", "writeup.pdf", "about.txt"):
        if not (root / required).is_file():
            raise RuntimeError("%s must be beside rebuild.sh." % required)

    build = root / "build"
    if build.exists():
        shutil.rmtree(build)
    build.mkdir(parents=True)
    staging_root = Path(tempfile.mkdtemp(prefix="gn-oxt-tree-"))
    oxt = staging_root / "oxt"
    package = root / "GN.oxt"
    if package.exists():
        package.unlink()
    (oxt / "META-INF").mkdir(parents=True)
    (oxt / "python").mkdir()

    module_source = extract_module(
        (root / "GNtest.for").read_text(encoding="utf-8"))
    default_text, apply_lines = source_defaults(module_source)
    if DRIVER_TEMPLATE.count("@GN_APPLY@") != 1:
        raise RuntimeError("could not place generated GNin assignments")
    if MACRO_TEMPLATE.count("GN_DEFAULTS = @GN_DEFAULTS@") != 1:
        raise RuntimeError("could not place generated GNin defaults")
    driver_source = DRIVER_TEMPLATE.replace("@GN_APPLY@", apply_lines)
    macro_source = macro_portable(MACRO_TEMPLATE).replace(
        "GN_DEFAULTS = @GN_DEFAULTS@", "GN_DEFAULTS = " + default_text)
    (build / "gn_driver.f90").write_text(driver_source + "\n", encoding="utf-8")
    (oxt / "python" / "gn_macro.py").write_text(macro_source + "\n", encoding="utf-8")

    skip_compile = os.environ.get("GN_SKIP_COMPILE", "").strip().lower() in (
        "1", "true", "yes")
    if not skip_compile:
        for target in requested_targets():
            compile_target(target, root, build, oxt, module_source, driver_source)
    include_prebuilt(root, build)

    drivers = sorted((build / "drivers").glob("*/*"))
    drivers = [path for path in drivers if path.is_file()]
    if not drivers:
        raise RuntimeError("No platform drivers were compiled or supplied.")
    present_targets = sorted(path.parent.name for path in drivers)
    print("=== Package targets: %s ===" % ", ".join(present_targets))

    addons = ADDONS_TEMPLATE.replace("GNwindows.oxt", "GN.oxt")
    description = DESCRIPTION_TEMPLATE.replace(
        '<version value="3.6.0"/>', '<version value="3.7.3"/>')
    (oxt / "Addons.xcu").write_text(addons, encoding="utf-8")
    (oxt / "description.xml").write_text(description, encoding="utf-8")

    driver_entries = "".join(
        ' <manifest:file-entry manifest:full-path="%s" '
        'manifest:media-type="application/octet-stream"/>\n' %
        path.relative_to(build).as_posix() for path in drivers)
    manifest = re.sub(
        r' <manifest:file-entry manifest:full-path="gn_driver\.exe"[^\n]*\n',
        driver_entries, MANIFEST_TEMPLATE, count=1)
    (oxt / "META-INF" / "manifest.xml").write_text(manifest, encoding="utf-8")

    for resource in ("writeup.pdf", "about.txt", "GNtest.for"):
        shutil.copyfile(root / resource, oxt / resource)

    # Zip from native temporary storage. Some network/shared filesystems do
    # not handle a linker's or ZIP reader's rapid create-read sequences well.
    with tempfile.TemporaryDirectory(prefix="gn-package-") as temporary:
        staging = Path(temporary) / "oxt"
        temporary_package = Path(temporary) / "GN.oxt"
        shutil.copytree(oxt, staging)
        shutil.copytree(build / "drivers", staging / "drivers", dirs_exist_ok=True)
        with zipfile.ZipFile(
                temporary_package, "w", compression=zipfile.ZIP_DEFLATED) as archive:
            for path in sorted(staging.rglob("*")):
                if path.is_file():
                    info = zipfile.ZipInfo(path.relative_to(staging).as_posix())
                    info.date_time = (2026, 1, 1, 0, 0, 0)
                    info.compress_type = zipfile.ZIP_DEFLATED
                    info.external_attr = (0o755 if path.parent.name.startswith(
                        ("linux", "macos")) and path.name == "gn_driver" else 0o644) << 16
                    archive.writestr(info, path.read_bytes())
        shutil.copyfile(temporary_package, package)
    shutil.rmtree(staging_root, ignore_errors=True)

    print()
    print("BUILD COMPLETE: %s" % package)
    print("Included drivers: %s" % ", ".join(present_targets))
    print("No LibreOffice profile files were changed.")
    print("Install GN.oxt, restart LibreOffice, then choose Tools > GN Solver.")


try:
    main()
except subprocess.CalledProcessError as exc:
    print("ERROR: Fortran compilation failed with status %s." % exc.returncode,
          file=sys.stderr)
    sys.exit(exc.returncode or 1)
except Exception as exc:
    import traceback
    traceback.print_exc()
    print("ERROR: %s" % exc, file=sys.stderr)
    sys.exit(1)

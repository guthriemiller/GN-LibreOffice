#!/usr/bin/env bash
set -uo pipefail
cd -- "$(dirname -- "$0")"

# Required beside this script: GNtest.for, writeup.pdf, about.txt
# Native Linux and Windows cross-builds are attempted by default on Linux.
# Override with GN_TARGETS, FC_LINUX, FC_WINDOWS, or FC_MACOS as needed.
# GN_SKIP_COMPILE=1 packages drivers already supplied under drivers/.
python3 -c '
from pathlib import Path
import sys
p = Path(sys.argv[1]).read_text(encoding="utf-8")
exec(p[p.rindex("# PYTHON CODE"):])
' "$0"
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



DRIVER_TEMPLATE = r"""program gn_driver
  use iso_fortran_env, only: input_unit, error_unit
  use GN_MOD
  implicit none
  integer :: m, n, info, ios, i, j, parameter_count
  real*8 :: f0
  real*8, allocatable :: x0(:)
  character(len=4096) :: input_file, output_file, log_file
  character(len=256) :: tag, line, name, value
  external fcn

  if (command_argument_count() /= 3) then
     write(error_unit,'(A)') 'GN_DRIVER_ERROR usage: gn_driver input output log'
     stop 2
  endif
  call get_command_argument(1, input_file)
  call get_command_argument(2, output_file)
  call get_command_argument(3, log_file)

  open(20, file=trim(input_file), status='old', action='read', iostat=ios)
  if (ios /= 0) then
     write(error_unit,'(A)') 'GN_DRIVER_ERROR cannot open input file'
     stop 2
  endif
  read(20, *, iostat=ios) m, n
  if (ios /= 0 .or. m < 1 .or. n < 1) then
     write(error_unit,'(A)') 'GN_DRIVER_ERROR invalid m or n'
     stop 2
  endif
  allocate(x0(n))
  do i = 1, n
     read(20, *, iostat=ios) x0(i)
     if (ios /= 0) then
        write(error_unit,'(A)') 'GN_DRIVER_ERROR invalid initial x'
        stop 2
     endif
  enddo

  ! Optional GNin values follow x0. They change runtime module variables;
  ! no GN source edit or recompilation is needed.
  read(20, '(A)', iostat=ios) tag
  if (ios == 0) then
     if (trim(tag) /= 'GNPARAMS') then
        write(error_unit,'(A)') 'GN_DRIVER_ERROR invalid GNin block'
        stop 2
     endif
     read(20, *, iostat=ios) parameter_count
     if (ios /= 0 .or. parameter_count < 0) then
        write(error_unit,'(A)') 'GN_DRIVER_ERROR invalid GNin count'
        stop 2
     endif
     do j = 1, parameter_count
        read(20, '(A)', iostat=ios) line
        if (ios /= 0) then
           write(error_unit,'(A)') 'GN_DRIVER_ERROR incomplete GNin block'
           stop 2
        endif
        read(line, *, iostat=ios) name, value
        if (ios == 0) call apply_gnin(trim(name), trim(value), ios)
        if (ios /= 0) then
           write(error_unit,'(A)') &
              'GN_DRIVER_ERROR invalid GNin parameter: '//trim(name)
           stop 2
        endif
     enddo
  endif
  close(20)

  ! GNunit is normally 6. Reconnect exactly that unit to a private file.
  ! Protocol records use error_unit, so they can never contaminate GNout.
  open(GNunit, file=trim(log_file), status='replace', action='write', &
       iostat=ios)
  if (ios /= 0) then
     write(error_unit,'(A)') 'GN_DRIVER_ERROR cannot open GNunit log'
     stop 2
  endif

  call GN(fcn, m, n, info, x0, f0)
  close(GNunit)

  open(21, file=trim(output_file), status='replace', action='write', iostat=ios)
  if (ios /= 0) then
     write(error_unit,'(A)') 'GN_DRIVER_ERROR cannot open output file'
     stop 2
  endif
  write(21, '(3I12)') info, iter, nfcn
  write(21, '(ES25.16E3)') f0
  do i = 1, n
     write(21, '(ES25.16E3)') x0(i)
  enddo
  close(21)

contains

  subroutine apply_gnin(parameter_name, parameter_value, status)
    character(len=*), intent(in) :: parameter_name, parameter_value
    integer, intent(out) :: status
    character(len=256) :: key
    integer :: last
    key = upper(trim(parameter_name))
    ! External GNin names omit the Fortran trailing underscore. Accept the
    ! older underscore spelling too so existing GNin sheets keep working.
    last = len_trim(key)
    if (last > 0) then
       if (key(last:last) == '_') key(last:last) = ' '
    endif
    status = 0
    select case(trim(key))
@GN_APPLY@
    case default
       status = -1
    end select
  end subroutine apply_gnin

  function upper(text) result(converted)
    character(len=*), intent(in) :: text
    character(len=len(text)) :: converted
    integer :: k, code
    do k = 1, len(text)
       code = iachar(text(k:k))
       if (code >= iachar('a') .and. code <= iachar('z')) then
          converted(k:k) = achar(code - 32)
       else
          converted(k:k) = text(k:k)
       endif
    enddo
  end function upper

end program gn_driver

subroutine fcn(m, n, x, r)
  use iso_fortran_env, only: input_unit, error_unit
  implicit none
  integer, intent(in) :: m, n
  real*8, intent(in) :: x(n)
  real*8, intent(out) :: r(m)
  integer :: i, ios

  write(error_unit, '(A)') 'GN_EVAL'
  do i = 1, n
     write(error_unit, '(ES25.16E3)') x(i)
  enddo
  flush(error_unit)

  read(input_unit, *, iostat=ios) r
  if (ios /= 0) then
     write(error_unit, '(A)') 'GN_DRIVER_ERROR could not read residuals'
     stop 3
  endif
end subroutine fcn"""


MACRO_TEMPLATE = r"""import math
import os
import re
import shutil
import subprocess
import tempfile

import uno
import unohelper
from com.sun.star.awt import XActionListener, XTopWindowListener
from com.sun.star.view import XSelectionChangeListener

EXT_ID = "org.guthriemiller.GN"
DRIVER_NAME = "gn_driver.exe" if os.name == "nt" else "gn_driver"
_MAIN = None
_MAIN_POSITION = None
_PICK = None
_PICK_WATCH = None
_PICK_CONTROLLER = None
_LISTENERS = []


def _ctx():
    return XSCRIPTCONTEXT.getComponentContext()


def _doc():
    doc = XSCRIPTCONTEXT.getDocument()
    if doc is None or not hasattr(doc, "Sheets"):
        desktop = _ctx().ServiceManager.createInstanceWithContext(
            "com.sun.star.frame.Desktop", _ctx()
        )
        doc = desktop.CurrentComponent
    if doc is None or not hasattr(doc, "Sheets"):
        raise RuntimeError("Open a LibreOffice Calc document first.")
    return doc


def _message(text, error=True):
    try:
        doc = _doc()
        parent = doc.CurrentController.Frame.ContainerWindow
    except Exception:
        parent = None
    kind = "ERRORBOX" if error else "INFOBOX"
    toolkit = _ctx().ServiceManager.createInstanceWithContext(
        "com.sun.star.awt.Toolkit", _ctx()
    )
    box = toolkit.createMessageBox(
        parent,
        uno.Enum("com.sun.star.awt.MessageBoxType", kind),
        1,
        "GN",
        str(text),
    )
    box.execute()


def _package_file(name):
    provider = _ctx().getValueByName(
        "/singletons/com.sun.star.deployment.PackageInformationProvider"
    )
    location = provider.getPackageLocation(EXT_ID)
    return os.path.join(uno.fileUrlToSystemPath(location), name)


def _open_resource(name):
    path = _package_file(name)
    if not os.path.isfile(path):
        _message("Cannot find bundled resource: " + name)
        return
    try:
        shell = _ctx().ServiceManager.createInstanceWithContext(
            "com.sun.star.system.SystemShellExecute", _ctx()
        )
        shell.execute(uno.systemPathToFileUrl(path), "", 0)
    except Exception:
        try:
            if os.name == "nt":
                os.startfile(path)
            else:
                subprocess.Popen(["xdg-open", path])
        except Exception as exc:
            _message("Cannot open " + name + ": " + str(exc))


class _Action(unohelper.Base, XActionListener):
    def __init__(self, callback):
        self.callback = callback

    def actionPerformed(self, event):
        self.callback()

    def disposing(self, event):
        pass


class _SelectionWatch(unohelper.Base, XSelectionChangeListener):
    def __init__(self, callback):
        self.callback = callback

    def selectionChanged(self, event):
        self.callback()

    def disposing(self, event):
        pass


class _WindowWatch(unohelper.Base, XTopWindowListener):
    def __init__(self, closing):
        self.closing = closing

    def windowClosing(self, event):
        self.closing()

    def windowOpened(self, event):
        pass

    def windowActivated(self, event):
        pass

    def windowDeactivated(self, event):
        pass

    def windowIconified(self, event):
        pass

    def windowDeiconified(self, event):
        pass

    def windowClosed(self, event):
        pass

    def disposing(self, event):
        pass


def _new_dialog(title, width, height, x=120, y=120):
    smgr = _ctx().ServiceManager
    dlg = smgr.createInstanceWithContext(
        "com.sun.star.awt.UnoControlDialog", _ctx()
    )
    model = smgr.createInstanceWithContext(
        "com.sun.star.awt.UnoControlDialogModel", _ctx()
    )
    # Fixed-size dialogs cannot be shrunk until their action buttons disappear.
    try:
        model.setPropertyValue("Sizeable", False)
        model.setPropertyValue("Closeable", True)
        model.setPropertyValue("Width", width)
        model.setPropertyValue("Height", height)
    except Exception:
        pass
    dlg.setModel(model)
    dlg.Title = title
    toolkit = smgr.createInstanceWithContext(
        "com.sun.star.awt.Toolkit", _ctx()
    )
    dlg.createPeer(toolkit, None)
    dlg.setPosSize(x, y, width, height, 15)
    return dlg


def _button(dlg, name, label, x, y, w, h, callback, default=False):
    model = dlg.getModel().createInstance(
        "com.sun.star.awt.UnoControlButtonModel"
    )
    model.Name = name
    model.Label = label
    model.setPropertyValue("DefaultButton", bool(default))
    dlg.getModel().insertByName(name, model)
    control = dlg.getControl(name)
    control.setPosSize(x, y, w, h, 15)
    listener = _Action(callback)
    control.addActionListener(listener)
    _LISTENERS.append(listener)
    return control


def _show_resources(control):
    popup = _ctx().ServiceManager.createInstanceWithContext(
        "com.sun.star.awt.PopupMenu", _ctx()
    )
    popup.insertItem(1, "GN about", 0, 0)
    popup.insertItem(2, "GN writeup", 0, 1)
    popup.insertItem(3, "GNtest.for (Fortran source)", 0, 2)
    where = uno.createUnoStruct("com.sun.star.awt.Rectangle")
    where.Y = control.getPosSize().Height
    selected = popup.execute(control.getPeer(), where, 0)
    if selected == 1:
        _open_resource("about.txt")
    elif selected == 2:
        _open_resource("writeup.pdf")
    elif selected == 3:
        _open_resource("GNtest.for")


def _label(dlg, name, text, x, y, w, h, bold=False):
    model = dlg.getModel().createInstance(
        "com.sun.star.awt.UnoControlFixedTextModel"
    )
    model.Name = name
    model.Label = text
    if bold:
        font = model.FontDescriptor
        font.Weight = 150.0
        model.FontDescriptor = font
    dlg.getModel().insertByName(name, model)
    dlg.getControl(name).setPosSize(x, y, w, h, 15)


def _dispose_main():
    global _MAIN, _MAIN_POSITION
    if _MAIN is not None:
        try:
            position = _MAIN.getPosSize()
            _MAIN_POSITION = (position.X, position.Y)
        except Exception:
            pass
        try:
            _MAIN.dispose()
        except Exception:
            pass
        _MAIN = None


def _fit_main_position(x, y, width=144, height=77):
    # A remembered position may belong to a disconnected monitor or may be
    # stale after a window-manager close. Keep valid positions unchanged, but
    # move an off-screen form back onto the available screen.
    try:
        toolkit = _ctx().ServiceManager.createInstanceWithContext(
            "com.sun.star.awt.Toolkit", _ctx()
        )
        workarea = toolkit.getWorkArea()
        x = max(
            int(workarea.X),
            min(int(x), int(workarea.X + workarea.Width) - int(width)),
        )
        y = max(
            int(workarea.Y),
            min(int(y), int(workarea.Y + workarea.Height) - int(height)),
        )
    except Exception:
        pass
    return x, y


def _show_dialog(doc):
    global _MAIN
    if _MAIN is not None:
        try:
            position = _MAIN.getPosSize()
            x, y = _fit_main_position(
                position.X, position.Y, position.Width, position.Height
            )
            if (x, y) != (position.X, position.Y):
                _MAIN.setPosSize(
                    x, y, position.Width, position.Height, 3
                )
            # toFront() alone does not undo a window-manager hide/close.
            _MAIN.setVisible(True)
            _MAIN.getPeer().toFront()
            return
        except Exception:
            _dispose_main()

    if _MAIN_POSITION is None:
        x, y = 120, 120
    else:
        x, y = _MAIN_POSITION
    x, y = _fit_main_position(x, y)
    dlg = _new_dialog("GN Solver", 144, 77, x=x, y=y)
    _MAIN = dlg
    _button(
        dlg, "xcells", "x cells", 5, 5, 134, 18, lambda: _show_pick(doc, "x")
    )
    _button(
        dlg, "ycells", "y cells", 5, 28, 134, 18, lambda: _show_pick(doc, "y")
    )
    _button(
        dlg,
        "resources",
        "☰",
        5,
        51,
        20,
        21,
        lambda: _show_resources(dlg.getControl("resources")),
    )
    _button(
        dlg,
        "solve",
        "Solve y(x)=0",
        28,
        51,
        111,
        21,
        lambda: _solve(doc),
        default=True,
    )
    watcher = _WindowWatch(_dispose_main)
    dlg.addTopWindowListener(watcher)
    _LISTENERS.append(watcher)
    dlg.setVisible(True)
    dlg.getPeer().toFront()


def GN_Dialog():
    try:
        _show_dialog(_doc())
    except Exception as exc:
        _message(str(exc))


def GN_About():
    _open_resource("about.txt")


def GN_Writeup():
    _open_resource("writeup.pdf")


_CELL_RE = re.compile(
    r"^\$?([A-Za-z]{1,3})\$?([0-9]+)(?::\$?([A-Za-z]{1,3})\$?([0-9]+))?$"
)


def _column(text):
    value = 0
    for char in text.upper():
        value = value * 26 + ord(char) - ord("A") + 1
    return value - 1


def _active_sheet_index(doc):
    sheet = doc.CurrentController.ActiveSheet
    return sheet.getCellByPosition(0, 0).CellAddress.Sheet


def _parse_ref(doc, text):
    text = text.strip()
    sheet_name = None
    cells = text

    # AbsoluteName uses $'quoted sheet'.$A$1, including doubled apostrophes.
    quoted = re.match(r"^\$?'((?:[^']|'')+)'\.\s*(.+)$", text)
    plain = re.match(r"^\$?([^\.$]+)\.\s*(.+)$", text)
    if quoted:
        sheet_name = quoted.group(1).replace("''", "'")
        cells = quoted.group(2).strip()
    elif plain:
        sheet_name = plain.group(1)
        cells = plain.group(2).strip()

    if sheet_name is None:
        sheet_idx = _active_sheet_index(doc)
    else:
        sheets = doc.Sheets
        if not sheets.hasByName(sheet_name):
            raise ValueError("Cannot find sheet: " + sheet_name)
        sheet = sheets.getByName(sheet_name)
        sheet_idx = sheet.getCellByPosition(0, 0).CellAddress.Sheet

    match = _CELL_RE.match(cells)
    if not match:
        raise ValueError("Cannot understand the reference: " + text)
    c1 = _column(match.group(1))
    r1 = int(match.group(2)) - 1
    c2 = _column(match.group(3)) if match.group(3) else c1
    r2 = int(match.group(4)) - 1 if match.group(4) else r1
    if c2 < c1:
        c1, c2 = c2, c1
    if r2 < r1:
        r1, r2 = r2, r1
    if c1 != c2 and r1 != r2:
        raise ValueError("An x or y block must be one row or one column.")

    sheet = doc.Sheets.getByIndex(sheet_idx)
    horizontal = r1 == r2 and c2 > c1
    count = c2 - c1 + 1 if horizontal else r2 - r1 + 1
    block = sheet.getCellRangeByPosition(c1, r1, c2, r2)
    return {
        "sheet_idx": sheet_idx,
        "col": c1,
        "row": r1,
        "count": count,
        "horizontal": horizontal,
        "content": block.AbsoluteName,
    }


def _cell(doc, block, index):
    sheet = doc.Sheets.getByIndex(block["sheet_idx"])
    if block["horizontal"]:
        return sheet.getCellByPosition(block["col"] + index, block["row"])
    return sheet.getCellByPosition(block["col"], block["row"] + index)


def _validate_block(doc, block, kind):
    for index in range(block["count"]):
        cell = _cell(doc, block, index)
        if kind == "x":
            if cell.getType().value != "VALUE":
                raise ValueError(
                    "x cell %s is not numeric." % cell.AbsoluteName
                )
        else:
            if not cell.getFormula().startswith("="):
                raise ValueError(
                    "y cell %s is not a formula." % cell.AbsoluteName
                )


def _mark_block(doc, block, kind):
    _validate_block(doc, block, kind)
    name = "GN_Parameters" if kind == "x" else "GN_Residuals"
    named = doc.NamedRanges
    if named.hasByName(name):
        named.removeByName(name)
    sheet = doc.Sheets.getByIndex(block["sheet_idx"])
    origin = sheet.getCellByPosition(block["col"], block["row"]).CellAddress
    named.addNewByName(name, block["content"], origin, 0)


def _named_block(doc, name):
    named = doc.NamedRanges
    if not named.hasByName(name):
        return None
    content = named.getByName(name).Content
    try:
        return _parse_ref(doc, content)
    except ValueError:
        # Deleted cells or sheets can leave a GN range as #REF!.
        # Treat that broken name as absent so the picker can replace it.
        return None


def _selection_ref(doc):
    try:
        selection = doc.CurrentController.getSelection()
    except Exception:
        try:
            selection = doc.CurrentSelection
        except Exception:
            return ""
    if selection is None:
        return ""

    try:
        reference = selection.AbsoluteName
        if reference:
            return reference
    except Exception:
        pass

    # Some Calc selections expose only addresses when a non-modal
    # dialog has focus.
    addresses = None
    try:
        addresses = [selection.getRangeAddress()]
    except Exception:
        try:
            addresses = [selection.RangeAddress]
        except Exception:
            try:
                addresses = list(selection.getRangeAddresses())
            except Exception:
                try:
                    cell = selection.getCellAddress()
                    sheet = doc.Sheets.getByIndex(cell.Sheet)
                    return sheet.getCellByPosition(
                        cell.Column, cell.Row
                    ).AbsoluteName
                except Exception:
                    return ""

    if len(addresses) != 1:
        return ""
    try:
        address = addresses[0]
        sheet = doc.Sheets.getByIndex(address.Sheet)
        block = sheet.getCellRangeByPosition(
            address.StartColumn,
            address.StartRow,
            address.EndColumn,
            address.EndRow,
        )
        return block.AbsoluteName
    except Exception:
        return ""


def _remove_pick_watch():
    global _PICK_WATCH, _PICK_CONTROLLER
    if _PICK_WATCH is not None:
        try:
            _PICK_CONTROLLER.removeSelectionChangeListener(_PICK_WATCH)
        except Exception:
            pass
    _PICK_WATCH = None
    _PICK_CONTROLLER = None


def _close_pick(doc):
    global _PICK
    _remove_pick_watch()
    if _PICK is not None:
        try:
            _PICK.dispose()
        except Exception:
            pass
        _PICK = None
    _show_dialog(doc)


def _show_pick(doc, kind):
    global _PICK, _PICK_WATCH, _PICK_CONTROLLER
    _remove_pick_watch()
    _dispose_main()
    if _PICK is not None:
        try:
            _PICK.dispose()
        except Exception:
            _PICK = None

    range_name = "GN_Parameters" if kind == "x" else "GN_Residuals"
    existing = _named_block(doc, range_name)
    current = existing["content"] if existing is not None else ""
    opening_selection = _selection_ref(doc)
    initial = current or opening_selection

    title = (
        "select x cells (numbers)"
        if kind == "x"
        else "select y cells (formulas)"
    )
    dlg = _new_dialog(title, 310, 36, x=300, y=80)
    _PICK = dlg
    model = dlg.getModel().createInstance(
        "com.sun.star.awt.UnoControlEditModel"
    )
    model.Name = "reference"
    dlg.getModel().insertByName("reference", model)
    edit = dlg.getControl("reference")
    edit.setPosSize(5, 6, 250, 22, 15)
    edit.Text = initial
    try:
        model.setPropertyValue("Text", initial)
    except Exception:
        pass
    state = {
        "initial": initial,
        "current": current,
        "opening_selection": opening_selection,
    }

    def accept():
        typed = edit.Text.strip()
        selected = _selection_ref(doc)
        if selected and selected != state["opening_selection"]:
            # The normal workflow: highlight a new Calc block, then click OK.
            reference = selected
        elif typed != state["initial"]:
            # Retain the ability to type or edit a reference directly.
            reference = typed
        else:
            # Merely inspecting the current range must not replace it with an
            # unrelated cell that happened to be selected when the form opened.
            reference = state["current"] or selected or typed
        try:
            block = _parse_ref(doc, reference)
            _mark_block(doc, block, kind)
        except Exception as exc:
            _message(str(exc))
            return
        _close_pick(doc)

    accept_button = _button(
        dlg, "ok", "->", 261, 6, 44, 22, accept, default=True
    )
    accept_button.getModel().setPropertyValue(
        "HelpText", "Use this cell range"
    )
    watcher = _WindowWatch(lambda: _close_pick(doc))
    dlg.addTopWindowListener(watcher)
    _LISTENERS.append(watcher)

    def selection_changed():
        selected = _selection_ref(doc)
        if selected:
            edit.Text = selected

    _PICK_CONTROLLER = doc.CurrentController
    _PICK_WATCH = _SelectionWatch(selection_changed)
    _LISTENERS.append(_PICK_WATCH)
    _PICK_CONTROLLER.addSelectionChangeListener(_PICK_WATCH)

    dlg.setVisible(True)
    if initial:
        edit.Text = initial
    dlg.getPeer().toFront()


def _append_gnout(doc, log_path):
    sheets = doc.Sheets
    is_new = not sheets.hasByName("GNout")
    if is_new:
        sheets.insertNewByName("GNout", sheets.getCount())
    sheet = sheets.getByName("GNout")

    if is_new:
        row = 0
    else:
        cursor = sheet.createCursor()
        cursor.gotoEndOfUsedArea(False)
        end = cursor.RangeAddress
        if (
            end.EndColumn == 0
            and end.EndRow == 0
            and not sheet.getCellByPosition(0, 0).String
        ):
            row = 0
        else:
            row = end.EndRow + 1

    with open(
        log_path, "r", encoding="utf-8", errors="replace", newline=""
    ) as stream:
        text = stream.read()
    text = text.replace("\r\n", "\n").replace("\r", "\n")
    lines = text.split("\n")
    if lines and lines[-1] == "":
        lines.pop()

    for line in lines:
        # A single space makes a blank Fortran line occupy a real used row;
        # setString("") would be overwritten by the next append operation.
        sheet.getCellByPosition(0, row).setString(line if line else " ")
        row += 1
    # Do not activate GNout or change the current selection. The user stays
    # on the working worksheet and can inspect GNout explicitly when desired.


def _append_gnhist(doc, history_path):
    with open(
        history_path, "r", encoding="utf-8", errors="replace", newline=""
    ) as stream:
        text = stream.read()
    text = text.replace("\r\n", "\n").replace("\r", "\n")
    records = []
    for line in text.split("\n"):
        if line.strip().replace(" ", "").lower() == "iter,f,x":
            continue
        fields = line.strip().split()
        if fields:
            records.append(fields)

    sheets = doc.Sheets
    is_new = not sheets.hasByName("GNhist")
    if is_new:
        sheets.insertNewByName("GNhist", sheets.getCount())
    sheet = sheets.getByName("GNhist")

    start_row = 1
    if not is_new:
        cursor = sheet.createCursor()
        cursor.gotoEndOfUsedArea(False)
        if sheet.getCellByPosition(0, 0).String.strip():
            start_row = cursor.RangeAddress.EndRow + 1

    column_count = max([2] + [len(record) for record in records])
    headings = ["iter", "f"]
    headings += ["x%d" % index for index in range(1, column_count - 1)]
    for column, heading in enumerate(headings):
        cell = sheet.getCellByPosition(column, 0)
        if not cell.String.strip():
            cell.setString(heading)

    for row, record in enumerate(records, start=start_row):
        for column, token in enumerate(record):
            cell = sheet.getCellByPosition(column, row)
            try:
                value = float(token.replace("D", "E").replace("d", "e"))
            except ValueError:
                cell.setString(token)
            else:
                if math.isfinite(value):
                    cell.setValue(value)
                else:
                    cell.setString(token)
    # As with GNout, leave the working worksheet and selection unchanged.


def _evaluate(doc, xblock, yblock, values):
    for index, value in enumerate(values):
        _cell(doc, xblock, index).setValue(value)
    doc.calculateAll()

    residuals = []
    for index in range(yblock["count"]):
        cell = _cell(doc, yblock, index)
        value = cell.getValue()
        if cell.getError() != 0 or not math.isfinite(value):
            value = 1.0e150
        residuals.append(value)
    return residuals


# This placeholder is replaced at build time from GN_MOD in GNtest.for.
GN_DEFAULTS = @GN_DEFAULTS@


def _fill_gnin(sheet):
    sheet.getCellByPosition(0, 0).setString("GN parameter")
    sheet.getCellByPosition(1, 0).setString("Value")
    for row, (name, value) in enumerate(GN_DEFAULTS, start=1):
        sheet.getCellByPosition(0, row).setString(name)
        sheet.getCellByPosition(1, row).setString(value)


def _ensure_ihist(sheet):
    # Add the new switch without disturbing an existing workbook's settings.
    row = 1
    while True:
        name = sheet.getCellByPosition(0, row).String.strip()
        if not name:
            sheet.getCellByPosition(0, row).setString("ihist")
            sheet.getCellByPosition(1, row).setString("0")
            return
        if name.lower().rstrip("_") == "ihist":
            return
        row += 1


def _gnin_values(doc):
    sheets = doc.Sheets
    if not sheets.hasByName("GNin"):
        sheets.insertNewByName("GNin", sheets.getCount())
    sheet = sheets.getByName("GNin")
    # Removing and reinstalling the extension does not remove sheets from an
    # open document. If the user cleared GNin, restore its complete defaults.
    if not sheet.getCellByPosition(0, 1).String.strip():
        _fill_gnin(sheet)
    _ensure_ihist(sheet)

    # Canonical GNin names have no trailing underscore. Also accept the
    # original spellings so existing GNin sheets continue to work.
    known = {}
    for name, default in GN_DEFAULTS:
        known[name.lower()] = name
        known[(name + "_").lower()] = name
    values = []
    row = 1
    while True:
        entered_name = sheet.getCellByPosition(0, row).String.strip()
        if not entered_name:
            break
        # iscale is a module switch, not one of GN's optional arguments.
        # Ignore rows left by older extensions; new GNin sheets omit it.
        if entered_name.lower().rstrip("_") == "iscale":
            row += 1
            continue
        canonical = known.get(entered_name.lower())
        if canonical is None:
            raise ValueError("Unknown GNin parameter: " + entered_name)
        cell = sheet.getCellByPosition(1, row)
        if cell.getType().value == "VALUE":
            value = "%.17g" % cell.getValue()
        else:
            value = cell.String.strip()
        if value:
            if canonical == "ihist":
                try:
                    switch = float(value)
                except ValueError:
                    switch = -1
                if switch not in (0.0, 1.0):
                    raise ValueError("GNin ihist must be 0 or 1.")
                value = str(int(switch))
            if canonical == "NewtStep1st":
                logical = value.lower()
                if logical in ("true", "yes", "1"):
                    value = ".true."
                elif logical in ("false", "no", "0"):
                    value = ".false."
            values.append((canonical, value))
        row += 1
    return values


def _solve(doc):
    process = None
    tempdir = None
    try:
        xblock = _named_block(doc, "GN_Parameters")
        yblock = _named_block(doc, "GN_Residuals")
        if xblock is None or yblock is None:
            raise ValueError(
                "Use the x cells and y cells buttons before Solve."
            )
        _validate_block(doc, xblock, "x")
        _validate_block(doc, yblock, "y")

        tempdir = tempfile.mkdtemp(prefix="gn-solver-")
        driver = os.path.join(tempdir, DRIVER_NAME)
        shutil.copyfile(_package_file(DRIVER_NAME), driver)
        if os.name != "nt":
            os.chmod(driver, 0o755)
        input_path = os.path.join(tempdir, "input.txt")
        output_path = os.path.join(tempdir, "output.txt")
        log_path = os.path.join(tempdir, "gnunit.txt")
        history_path = os.path.join(tempdir, "GNHIST.TXT")

        initial = [
            _cell(doc, xblock, i).getValue() for i in range(xblock["count"])
        ]
        parameters = _gnin_values(doc)
        history_enabled = any(
            name == "ihist" and value == "1" for name, value in parameters
        )
        with open(input_path, "w", encoding="ascii") as stream:
            stream.write("%d %d\n" % (yblock["count"], xblock["count"]))
            for value in initial:
                stream.write("%.17g\n" % value)
            stream.write("GNPARAMS\n%d\n" % len(parameters))
            for name, value in parameters:
                stream.write("%s %s\n" % (name, value))

        env = os.environ.copy()
        env["GFORTRAN_UNBUFFERED_ALL"] = "1"
        process = subprocess.Popen(
            [driver, input_path, output_path, log_path],
            stdin=subprocess.PIPE,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.PIPE,
            text=True,
            bufsize=1,
            cwd=tempdir,
            env=env,
            creationflags=(
                getattr(subprocess, "CREATE_NO_WINDOW", 0)
                if os.name == "nt"
                else 0
            ),
        )
        diagnostics = []

        while True:
            line = process.stderr.readline()
            if line == "":
                break
            if line.strip() != "GN_EVAL":
                diagnostics.append(line.rstrip("\n"))
                continue

            values = []
            for unused in range(xblock["count"]):
                xline = process.stderr.readline()
                if xline == "":
                    raise RuntimeError(
                        "The GN driver stopped during an evaluation."
                    )
                values.append(float(xline.strip()))
            residuals = _evaluate(doc, xblock, yblock, values)
            process.stdin.write(
                " ".join("%.17g" % value for value in residuals) + "\n"
            )
            process.stdin.flush()

        process.stdin.close()
        returncode = process.wait()
        if os.path.isfile(log_path):
            _append_gnout(doc, log_path)
        if os.path.isfile(history_path):
            _append_gnhist(doc, history_path)
        elif returncode == 0 and history_enabled:
            raise RuntimeError("GN driver did not produce GNHIST.TXT.")

        if returncode != 0 or not os.path.isfile(output_path):
            detail = "\n".join(item for item in diagnostics if item.strip())
            raise RuntimeError(
                "GN driver failed." + ("\n" + detail if detail else "")
            )

        with open(output_path, "r", encoding="ascii") as stream:
            result = stream.read().split()
        if len(result) < 4 + xblock["count"]:
            raise RuntimeError("GN driver returned an incomplete result.")
        final_x = [float(value) for value in result[4 : 4 + xblock["count"]]]
        for index, value in enumerate(final_x):
            _cell(doc, xblock, index).setValue(value)
        doc.calculateAll()
        if _MAIN is not None:
            _MAIN.getPeer().toFront()

    except Exception as exc:
        _message(str(exc))
    finally:
        if process is not None and process.poll() is None:
            process.kill()
            process.wait()
        if tempdir is not None:
            shutil.rmtree(tempdir, ignore_errors=True)"""


ADDONS_TEMPLATE = r"""<?xml version="1.0" encoding="UTF-8"?>
<oor:items xmlns:oor="http://openoffice.org/2001/registry"
 xmlns:xs="http://www.w3.org/2001/XMLSchema"
 xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">
 <item oor:path="/org.openoffice.Office.Addons/AddonUI/OfficeMenuBarMerging">
  <node oor:name="org.guthriemiller.GN" oor:op="replace">
   <node oor:name="GN_Menu" oor:op="replace">
    <prop oor:name="MergePoint" oor:type="xs:string">
     <value>.uno:ToolsMenu\.uno:SolverDialog</value>
    </prop>
    <prop oor:name="MergeCommand" oor:type="xs:string">
      <value>AddAfter</value>
    </prop>
    <prop oor:name="MergeFallback" oor:type="xs:string">
      <value>AddPath</value>
    </prop>
    <prop oor:name="MergeContext" oor:type="xs:string">
     <value>com.sun.star.sheet.SpreadsheetDocument</value>
    </prop>
    <node oor:name="MenuItems">
     <node oor:name="gn_1_dialog" oor:op="replace">
      <prop oor:name="URL" oor:type="xs:string">
       <value>@GN_DIALOG_URL@</value>
      </prop>
      <prop oor:name="Title" oor:type="xs:string">
        <value>GN Solver</value>
      </prop>
      <prop oor:name="Target" oor:type="xs:string"><value>_self</value></prop>
      <prop oor:name="Context" oor:type="xs:string">
       <value>com.sun.star.sheet.SpreadsheetDocument</value>
      </prop>
     </node>
    </node>
   </node>
  </node>
 </item>
</oor:items>"""

GN_DIALOG_URL = (
    "vnd.sun.star.script:GN.oxt|python|gn_macro.py$"
    "GN_Dialog?language=Python&amp;location=user:uno_packages"
)



MANIFEST_TEMPLATE = r"""<?xml version="1.0" encoding="UTF-8"?>
<manifest:manifest xmlns:manifest="http://openoffice.org/2001/manifest">
 <manifest:file-entry
   manifest:full-path="/"
   manifest:media-type="application/vnd.sun.star.package-bundle"/>
 <manifest:file-entry
   manifest:full-path="Addons.xcu"
   manifest:media-type="application/vnd.sun.star.configuration-data"/>
 <manifest:file-entry
   manifest:full-path="python/"
   manifest:media-type="application/vnd.sun.star.framework-script"/>
 <manifest:file-entry
   manifest:full-path="gn_driver.exe"
   manifest:media-type="application/octet-stream"/>
 <manifest:file-entry
   manifest:full-path="writeup.pdf"
   manifest:media-type="application/pdf"/>
 <manifest:file-entry
   manifest:full-path="about.txt"
   manifest:media-type="text/plain"/>
 <manifest:file-entry
   manifest:full-path="GNtest.for"
   manifest:media-type="text/plain"/>
</manifest:manifest>
"""


DESCRIPTION_TEMPLATE = r"""<?xml version="1.0" encoding="UTF-8"?>
<description xmlns="http://openoffice.org/extensions/description/2006"
 xmlns:xlink="http://www.w3.org/1999/xlink">
 <identifier value="org.guthriemiller.GN"/>
 <version value="3.6.0"/>
 <display-name><name lang="en">GN</name></display-name>
 <publisher><name>Kenneth Klare, Guthrie Miller</name></publisher>
 <extension-description>
  <src lang="en"
   xlink:href="about.txt"/>
 </extension-description>
</description>"""


PARAMETERS = (
    ("absTol", ("absTol", "absTol_")),
    ("derivStp", ("derivStp", "derivStp_")),
    ("relTol", ("relTol", "relTol_")),
    ("stpTol", ("stpTol", "stpTol_")),
    ("iprint", ("iprint", "iprint_")),
    ("ihist", ("ihist", "ihist_")),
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
        r"(?im)^[ \t]*contains\b", module_source, maxsplit=1
    )[0]
    declarations = "\n".join(
        line.split("!", 1)[0] for line in declarations.splitlines()
    )
    defaults = []
    apply_lines = []
    missing = []
    for external, candidates in PARAMETERS:
        internal = None
        value = None
        for candidate in candidates:
            match = re.search(
                r"(?i)(?<![A-Za-z0-9_])"
                + re.escape(candidate)
                + r"\s*=\s*([^,\s!]+)",
                declarations,
            )
            if match:
                internal = candidate
                value = match.group(1)
                break
        if internal is None:
            missing.append("/".join(candidates))
        else:
            defaults.append((external, value))
            apply_lines.append(
                "    case('%s');       read(parameter_value, *, "
                "iostat=status) %s"
                % (external.upper(), internal)
            )
    if missing:
        raise RuntimeError("missing GN_MOD defaults: " + ", ".join(missing))
    default_text = (
        "(\n" + "".join("    (%r, %r),\n" % item for item in defaults) + ")"
    )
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
        "import os\nimport re", "import os\nimport platform\nimport re", 1
    )
    template = template.replace(
        'DRIVER_NAME = "gn_driver.exe" if os.name == "nt" else "gn_driver"\n',
        "",
        1,
    )
    template = template.replace(
        "            else:\n"
        "                subprocess.Popen([\"xdg-open\", path])",
        "            elif platform.system() == \"Darwin\":\n"
        "                subprocess.Popen([\"open\", path])\n"
        "            else:\n"
        "                subprocess.Popen([\"xdg-open\", path])",
        1,
    )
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
        raise RuntimeError(
            "GN does not support this operating system: " + system)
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
            raise RuntimeError(
                "Compiler for %s was not found: %s" % (target, explicit)
            )
        return explicit
    for candidate in candidates:
        if shutil.which(candidate) is not None:
            return candidate
    return None


def requested_targets():
    explicit = os.environ.get("GN_TARGETS", "").strip()
    if explicit:
        result = tuple(
            item.strip() for item in explicit.split(",") if item.strip()
        )
        unknown = sorted(set(result) - set(TARGETS))
        if unknown:
            raise RuntimeError(
                "Unknown GN_TARGETS entries: " + ", ".join(unknown)
            )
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
            "compiler or set FC_LINUX / FC_WINDOWS / FC_MACOS." % target
        )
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
        command = (
            [compiler]
            + flags
            + [
                "-J.",
                "GN.for",
                "gn_driver.f90",
                "-o",
                filename,
            ]
        )
        subprocess.run(command, cwd=str(work), check=True)
        shutil.copyfile(output, destination)
    print("    -> %s" % destination.relative_to(build))


def include_prebuilt(root, build):
    source = root / "drivers"
    if not source.is_dir():
        return []
    included = []
    for target in TARGETS:
        filename = (
            "gn_driver.exe" if target.startswith("windows") else "gn_driver"
        )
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
        (root / "GNtest.for").read_text(encoding="utf-8")
    )
    default_text, apply_lines = source_defaults(module_source)
    if DRIVER_TEMPLATE.count("@GN_APPLY@") != 1:
        raise RuntimeError("could not place generated GNin assignments")
    if MACRO_TEMPLATE.count("GN_DEFAULTS = @GN_DEFAULTS@") != 1:
        raise RuntimeError("could not place generated GNin defaults")
    driver_source = DRIVER_TEMPLATE.replace("@GN_APPLY@", apply_lines)
    macro_source = macro_portable(MACRO_TEMPLATE).replace(
        "GN_DEFAULTS = @GN_DEFAULTS@", "GN_DEFAULTS = " + default_text
    )
    (build / "gn_driver.f90").write_text(
        driver_source + "\n", encoding="utf-8"
    )
    (oxt / "python" / "gn_macro.py").write_text(
        macro_source + "\n", encoding="utf-8"
    )

    skip_compile = os.environ.get("GN_SKIP_COMPILE", "").strip().lower() in (
        "1",
        "true",
        "yes",
    )
    if not skip_compile:
        for target in requested_targets():
            compile_target(
                target, root, build, oxt, module_source, driver_source
            )
    include_prebuilt(root, build)

    drivers = sorted((build / "drivers").glob("*/*"))
    drivers = [path for path in drivers if path.is_file()]
    if not drivers:
        raise RuntimeError("No platform drivers were compiled or supplied.")
    present_targets = sorted(path.parent.name for path in drivers)
    print("=== Package targets: %s ===" % ", ".join(present_targets))

    addons = ADDONS_TEMPLATE.replace("@GN_DIALOG_URL@", GN_DIALOG_URL)
    description = DESCRIPTION_TEMPLATE.replace(
        '<version value="3.6.0"/>', '<version value="3.8.2"/>'
    )
    (oxt / "Addons.xcu").write_text(addons, encoding="utf-8")
    (oxt / "description.xml").write_text(description, encoding="utf-8")

    driver_entries = "".join(
        ' <manifest:file-entry manifest:full-path="%s" '
        'manifest:media-type="application/octet-stream"/>\n'
        % path.relative_to(build).as_posix()
        for path in drivers
    )
    manifest = re.sub(
        r' <manifest:file-entry manifest:full-path="gn_driver\.exe"[^\n]*\n',
        driver_entries,
        MANIFEST_TEMPLATE,
        count=1,
    )
    (oxt / "META-INF" / "manifest.xml").write_text(manifest, encoding="utf-8")

    for resource in ("writeup.pdf", "about.txt", "GNtest.for"):
        shutil.copyfile(root / resource, oxt / resource)

    # Zip from native temporary storage. Some network/shared filesystems do
    # not handle a linker's or ZIP reader's rapid create-read sequences well.
    with tempfile.TemporaryDirectory(prefix="gn-package-") as temporary:
        staging = Path(temporary) / "oxt"
        temporary_package = Path(temporary) / "GN.oxt"
        shutil.copytree(oxt, staging)
        shutil.copytree(
            build / "drivers", staging / "drivers", dirs_exist_ok=True
        )
        with zipfile.ZipFile(
            temporary_package, "w", compression=zipfile.ZIP_DEFLATED
        ) as archive:
            for path in sorted(staging.rglob("*")):
                if path.is_file():
                    info = zipfile.ZipInfo(
                        path.relative_to(staging).as_posix()
                    )
                    info.date_time = (2026, 1, 1, 0, 0, 0)
                    info.compress_type = zipfile.ZIP_DEFLATED
                    info.external_attr = (
                        0o755
                        if path.parent.name.startswith(("linux", "macos"))
                        and path.name == "gn_driver"
                        else 0o644
                    ) << 16
                    archive.writestr(info, path.read_bytes())
        shutil.copyfile(temporary_package, package)
    shutil.rmtree(staging_root, ignore_errors=True)

    print()
    print("BUILD COMPLETE: %s" % package)
    print("Included drivers: %s" % ", ".join(present_targets))
    print("No LibreOffice profile files were changed.")
    print(
        "Install GN.oxt, restart LibreOffice, then choose Tools > GN Solver."
    )


try:
    main()
except subprocess.CalledProcessError as exc:
    print(
        "ERROR: Fortran compilation failed with status %s." % exc.returncode,
        file=sys.stderr,
    )
    sys.exit(exc.returncode or 1)
except Exception as exc:
    import traceback

    traceback.print_exc()
    print("ERROR: %s" % exc, file=sys.stderr)
    sys.exit(1)

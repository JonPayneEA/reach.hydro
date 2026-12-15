# Diagram for chapter 04c. Needs diagram() from diagrams.R, which the chunk sources first.
# Nothing here reads data: every box states what the chapter states.

# The life of one calibration record (04-record.qmd, The record from start to sign-off).
fig_record_lifecycle <- function(file) {
  B <- function(id, x, y, w, h, label, kind) data.frame(id, x, y, w, h, label, kind)
  xs <- c(1.7, 5.3, 8.9, 12.5)
  boxes <- rbind(
    B("start", xs[1], 6.2, 3.0, 1.5, "project_start\nstart_calibration_project()", "file"),
    B("data", xs[2], 6.2, 3.0, 1.5, "data_registered\nregister_data()\nMD5 of every file", "file"),
    B("struct", xs[3], 6.2, 3.0, 1.5, "structure_selected\nselect_structure()\nfirst scored run", "file"),
    B("runs", xs[4], 6.2, 3.0, 1.5, "trial, auto_calibration\nlog_trial(), log_note()\nand the automatic searches", "fun"),
    B("verify", xs[1], 3.7, 3.0, 1.5, "verify_project()\nnumbering, chain,\ndata, series", "gate"),
    B("test", xs[2], 3.7, 3.0, 1.5, "test\ntest_candidate()\nonly if registered", "file"),
    B("val", xs[3], 3.7, 3.0, 1.5, "validation\nvalidate_candidate()\nscored once", "file"),
    B("cand", xs[4], 3.7, 3.0, 1.5, "candidate\npropose_candidate()\nreproduces its MD5", "fun"),
    B("sign", xs[1], 1.2, 3.0, 1.5, "sign_off\nsign_off_project()\nSteward, checklist,\nstatement", "store"),
    B("reopen", xs[2], 1.2, 3.0, 1.5, "reopen\nreopen_project()\nreason required", "file"),
    B("ho", xs[4], 1.2, 3.0, 1.5, "4_calibration/handoff.yml\nproject, candidate", "out"))
  arrows <- data.frame(
    from = c("start", "data", "struct", "runs", "cand", "val", "test", "verify", "sign"),
    to = c("data", "struct", "runs", "cand", "val", "test", "verify", "sign", "reopen"),
    label = "", dashed = c(rep(FALSE, 8), TRUE))
  arrows <- rbind(arrows, data.frame(from = "cand", to = "ho", label = "names it", dashed = TRUE))
  diagram(boxes, arrows, c(0, 14.2), c(0.3, 7.2), size = 2.5, file = file, width = 6.5)
}

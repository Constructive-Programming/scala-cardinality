scalaVersion := "3.10.1"

// The report artifact lands next to the test project, where the script can mirror it.
cardinalityReportFile := baseDirectory.value / "report.txt"

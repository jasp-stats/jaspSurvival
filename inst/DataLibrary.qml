import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Leukemia")
		description:	qsTr("Survival times in patients with Acute Myelogenous Leukemia. <br><br> The example JASP file reproduces several outputs from `Chapter 4: Non-parametric methods: the Kaplan-Meier estimator` in Melinda Mill's (2011) `Introducing Survival and Event History Analysis` textbook. <br><br> <i>Data set retrieved from the R package survival.</i>")
		path:			"examples/Leukemia.jasp"
		dataFile:		"examples/Leukemia.csv"
	}
}

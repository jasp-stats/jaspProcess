import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Age and Fatigue")
		description:	qsTr("The effect of age on listening-related fatigue. <br><br> The example JASP file demonstrates the use of classical conditional process models with causal implication tests. <br><br> <i>Data from McGarrigle et al. (2022).</i>")
		path:			"examples/Age and Fatigue.jasp"
		dataFile:		"examples/Age and Fatigue.csv"
	}

	DataFile
	{
		name:			qsTr("Climate Change Disasters")
		description:	qsTr("The effects of framing a disasters as being caused by climate change. <br><br> The example JASP file demonstrates the use of moderation and moderated mediation analyses. <br><br> <i>Data from Chapman & Lickel (2016).</i>")
		path:			"examples/Climate Change Disasters.jasp"
		dataFile:		"examples/Climate Change Disasters.csv"
	}

	DataFile
	{
		name:			qsTr("Imagery and Memory")
		description:	qsTr("The effect of mental imagery on memory. <br><br> The example JASP file demonstrates the use of simple Bayesian mediation analysis. <br><br> <i>Data from MacKinnon et al. (2014).</i>")
		path:			"examples/Imagery and Memory.jasp"
		dataFile:		"examples/Imagery and Memory.csv"
	}

	DataFile
	{
		name:			qsTr("Presumed Media Influence")
		description:	qsTr("The effect of news placement on (presumed) intention formation. <br><br> The example JASP file demonstrates the use of simple mediation analysis. <br><br> <i>Data from Tal-Or et al. (2010).</i>")
		path:			"examples/Presumed Media Influence.jasp"
		dataFile:		"examples/Presumed Media Influence.csv"
	}
}

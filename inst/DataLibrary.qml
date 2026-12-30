import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Political Democracy")
		description:	qsTr("Indicators of industralization in 1960, and political democracy in 1960 and 1965. <br><br> The example JASP file demonstrates the use of structural equation modeling(SEM).<br><br> <i>Data set included in R.</i>")
		path:			"examples/Political Democracy.jasp"
		dataFile:		"examples/Political Democracy.csv"
	}

	DataFile
	{
		name:			qsTr("Grand Point Average")
		description:	qsTr("Grand Point Average of 200 college students across 6 semesters, along with information on gender, high school GPA, whether they were admitted to their university of choice, and job working hours across 6 semesters. <br><br> The JASP file demonstrates the use of latent growth curve modelling (LGCM). <br><br> <i>Data from Hox, Moerbeek, and Van de Schoot (2017).</i>")
		path:			"examples/Grand Point Average.jasp"
		dataFile:		"examples/Grand Point Average.csv"
	}
}

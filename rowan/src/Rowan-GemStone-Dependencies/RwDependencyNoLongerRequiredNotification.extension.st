Extension { #name : 'RwDependencyNoLongerRequiredNotification' }

{ #category : '*rowan-gemstone-dependencies' }
RwDependencyNoLongerRequiredNotification >> defaultAction [
	"Unhandled, report to the log and go on with the load"

	GsFile gciLogServer: self messageText.
	^ nil

]

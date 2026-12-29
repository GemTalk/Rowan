Class {
	#name : 'RwGsInstanceMigrator',
	#superclass : 'Object',
	#instVars : [
		'migrationEnabled',
		'maxThreads',
		'maxCpuPercentage',
		'clearClassHistoryAfterMigrate'
	],
	#category : 'Rowan-GemStone-Core'
}

{ #category : 'instance creation' }
RwGsInstanceMigrator class >> aggressiveMigration [

	^ self new
		maxThreads: SystemRepository _aggressiveMaxThreadCount;
		maxCpuPercentage: 95;
		yourself
]

{ #category : 'instance creation' }
RwGsInstanceMigrator class >> conservativeMigration [

	^ self new
]

{ #category : 'instance creation' }
RwGsInstanceMigrator class >> noMigration [

	^ self new
		migrationEnabled: false;
		yourself
]

{ #category : 'accessing' }
RwGsInstanceMigrator >> clearClassHistoryAfterMigrate [
	^ clearClassHistoryAfterMigrate
		ifNil: [ clearClassHistoryAfterMigrate := false ]
]

{ #category : 'accessing' }
RwGsInstanceMigrator >> clearClassHistoryAfterMigrate: object [
	clearClassHistoryAfterMigrate := object
]

{ #category : 'accessing' }
RwGsInstanceMigrator >> maxCpuPercentage [

	^ maxCpuPercentage ifNil: [ 90 ]
]

{ #category : 'accessing' }
RwGsInstanceMigrator >> maxCpuPercentage: anObject [

   maxCpuPercentage := anObject

]

{ #category : 'accessing' }
RwGsInstanceMigrator >> maxThreads [

	^ maxThreads ifNil: [ 2 ]
]

{ #category : 'accessing' }
RwGsInstanceMigrator >> maxThreads: anObject [

   maxThreads := anObject

]

{ #category : 'migration' }
RwGsInstanceMigrator >> migrateInstancesOf: aClassArray [
	| instancesArray classCount |
	self migrationEnabled
		ifFalse: [ ^ self ].
	System commit.
	instancesArray := SystemRepository
		listInstances: aClassArray
		limit: 0
		toDirectory: nil
		withMaxThreads: self maxThreads
		maxCpuUsage: self maxCpuPercentage
		memoryOnly: false.
	classCount := 1.
	1 to: instancesArray size by: 2 do: [ :index | 
		| class instances history instanceCount |
		class := aClassArray at: classCount.
		instanceCount := instancesArray at: index.
		instances := instancesArray at: index + 1.
		history := class classHistory.
		instanceCount > 0
			ifTrue: [ class migrateInstances: instances to: history last ].
		self clearClassHistoryAfterMigrate
			ifTrue: [ 
				[ 1 < history size ]
					whileTrue: [ 
						| cl |
						cl := history first.
						cl classHistory removeVersion: cl ] ].
		classCount := classCount + 1 ]
]

{ #category : 'migration' }
RwGsInstanceMigrator >> migrateInstancesOf: oldClass to: newClass [
	"Migrate every instance of oldClass to newClass, which need not be a version of it nor a class that Rowan loaded: a loader of another language migrating the instances of a class it made itself. Instance variables are carried over by name. Answer the instances that were not migrated, because this session may not read or write them or they are in an indexed collection of another format; none when migration is not enabled, which migrates nothing.

	The instances are found by a scan of the repository, within my limits on threads and CPU, and in this session's memory, so an instance not yet committed is found too. A repository scan needs a clean transaction: GemStone refuses one while this session has uncommitted changes to persistent objects (rtErrAbortWouldLoseData), and so do I, with an ImproperOperation, before anything is migrated. A loader commits what it has made (a class put in a symbol dictionary is such a change) before it migrates. Nothing is committed here: the migration is part of the caller's transaction, and the caller commits it."

	| found notMigrated |
	notMigrated := IdentitySet new.
	self migrationEnabled
		ifFalse: [ ^ notMigrated ].
	System needsCommit
		ifTrue: [
			^ ImproperOperation
				signal:
					'migrateInstancesOf:to: scans the repository for the instances of '
						, oldClass name printString
						, ', which needs a clean transaction: commit or abort first' ].
	found := SystemRepository
		listInstances: {oldClass}
		limit: 0
		toDirectory: nil
		withMaxThreads: self maxThreads
		maxCpuUsage: self maxCpuPercentage
		memoryOnly: false.
	(found at: 1) > 0
		ifTrue: [ (oldClass migrateInstances: (found at: 2) to: newClass) do: [ :each | notMigrated addAll: each ] ].
	^ notMigrated
]

{ #category : 'accessing' }
RwGsInstanceMigrator >> migrationEnabled [

	^ migrationEnabled ifNil: [ true ]
]

{ #category : 'accessing' }
RwGsInstanceMigrator >> migrationEnabled: anObject [

   migrationEnabled := anObject

]

"
RwGsInstanceMigrator asked to migrate the instances of one class to another, for classes that no Rowan load made.

The migration scans the repository, which needs a clean transaction, so a test that migrates aborts first: an earlier test in the same session may have left uncommitted changes. The classes and instances here are in no symbol dictionary and are never committed.
"
Class {
	#name : 'RwGsInstanceMigratorTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests'
}

{ #category : 'private' }
RwGsInstanceMigratorTest >> _classNamed: aString instVarNames: anArray [
	"A class in no symbol dictionary and no package, as a loader of another language makes them"

	^ Object
		subclass: aString
		instVarNames: anArray
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: nil
		options: #()
]

{ #category : 'tests' }
RwGsInstanceMigratorTest >> testAClassWithNoInstancesMigratesNothing [
	| old new |
	System abortTransaction.
	old := self _classNamed: 'RwGsInstanceMigratorTestItem' instVarNames: #('name').
	new := self _classNamed: 'RwGsInstanceMigratorTestItem' instVarNames: #('name' 'stock').

	self assert: (RwGsInstanceMigrator conservativeMigration migrateInstancesOf: old to: new) isEmpty
]

{ #category : 'tests' }
RwGsInstanceMigratorTest >> testInstancesOfAClassRowanDidNotLoadAreMigratedToAnother [
	| old new other first second bystander notMigrated |
	System abortTransaction.
	old := self _classNamed: 'RwGsInstanceMigratorTestItem' instVarNames: #('name' 'price').
	new := self _classNamed: 'RwGsInstanceMigratorTestItem' instVarNames: #('price' 'stock').
	other := self _classNamed: 'RwGsInstanceMigratorTestOther' instVarNames: #('price').
	first := old new.
	first
		instVarAt: 1 put: 'tea';
		instVarAt: 2 put: 3.
	second := old new.
	second instVarAt: 2 put: 4.
	bystander := other new.

	notMigrated := RwGsInstanceMigrator conservativeMigration migrateInstancesOf: old to: new.

	self assert: notMigrated isEmpty.
	self assert: first class == new.
	self assert: second class == new.
	self assert: (first instVarAt: 1) equals: 3.
	self assert: (first instVarAt: 2) isNil.
	self assert: (second instVarAt: 1) equals: 4.
	self assert: bystander class == other
]

{ #category : 'tests' }
RwGsInstanceMigratorTest >> testMigrationInATransactionWithUncommittedChangesIsRefused [
	| old new instance |
	old := self _classNamed: 'RwGsInstanceMigratorTestItem' instVarNames: #('name').
	new := self _classNamed: 'RwGsInstanceMigratorTestItem' instVarNames: #('name' 'stock').
	instance := old new.
	[
	UserGlobals at: #'RwGsInstanceMigratorTestUncommitted' put: true.
	self assert: System needsCommit.

	self
		should: [ RwGsInstanceMigrator conservativeMigration migrateInstancesOf: old to: new ]
		raise: ImproperOperation.
	self assert: instance class == old ]
		ensure: [ System abortTransaction ]
]

{ #category : 'tests' }
RwGsInstanceMigratorTest >> testNothingIsMigratedWhenMigrationIsNotEnabled [
	| old new instance |
	old := self _classNamed: 'RwGsInstanceMigratorTestItem' instVarNames: #('name').
	new := self _classNamed: 'RwGsInstanceMigratorTestItem' instVarNames: #('name' 'stock').
	instance := old new.

	self assert: (RwGsInstanceMigrator noMigration migrateInstancesOf: old to: new) isEmpty.
	self assert: instance class == old
]

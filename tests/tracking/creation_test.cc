// A suspended track can resume in a different volume after an optical process.
#include "remollTrackingAction.hh"
#include "remollUserTrackInformation.hh"

#include "G4Box.hh"
#include "G4DynamicParticle.hh"
#include "G4Geantino.hh"
#include "G4LogicalVolume.hh"
#include "G4Material.hh"
#include "G4PVPlacement.hh"
#include "G4ParticleTable.hh"
#include "G4SystemOfUnits.hh"
#include "G4TouchableHistory.hh"
#include "G4Track.hh"
#include "G4eIonisation.hh"

int main()
{
  auto particle = G4Geantino::Definition();
  G4ParticleTable::GetParticleTable()->SetReadiness(true);
  auto makeVolume = [](const char* name, G4Material* material) {
    auto box = new G4Box(name, 1*mm, 1*mm, 1*mm);
    auto logical = new G4LogicalVolume(box, material, name);
    return new G4PVPlacement(nullptr, {}, logical, name, nullptr, false, 0);
  };
  auto material = new G4Material("birthMaterial", 1., 1.*g/mole, 1.*g/cm3);
  auto other = new G4Material("laterMaterial", 1., 1.*g/mole, 2.*g/cm3);
  auto born = makeVolume("birthVolume", material);
  auto later = makeVolume("laterVolume", other);

  remollTrackingAction action;
  G4eIonisation process;
  for (bool secondary : {false, true}) {
    G4Track track(new G4DynamicParticle(particle, {0,0,1}, 1*MeV), 0, {});
    if (secondary) {
      track.SetParentID(1);
      track.SetCreatorProcess(&process);
    }
    auto check = [&](G4VPhysicalVolume* location) {
      G4NavigationHistory history;
      history.SetFirstEntry(location);
      track.SetTouchableHandle(G4TouchableHandle(new G4TouchableHistory(history)));
      action.PreUserTrackingAction(&track);
      auto info = dynamic_cast<remollUserTrackInformation*>(track.GetUserInformation());
      return info && info->GetCreatorPhysicalVolumeID() == born->GetInstanceID()
        && info->GetCreatorPhysicalVolumeName() == "birthVolume"
        && info->GetCreatorMaterialID() == static_cast<G4int>(material->GetIndex())
        && info->GetCreatorMaterialName() == "birthMaterial"
        && info->GetCreatorProcessID() == (secondary ? process.GetProcessSubType() : -1)
        && info->GetCreatorProcessName() == (secondary ? "eIoni" : "");
    };

    if (!check(born)) return 1;
    track.IncrementCurrentStepNumber();
    track.SetTrackStatus(fSuspend);
    if (!check(later)) return 2;
  }
  return 0;
}

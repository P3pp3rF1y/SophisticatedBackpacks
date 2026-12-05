package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeWrapperBase;

import java.util.Optional;
import java.util.function.Consumer;

public class SleepingUpgradeWrapper extends UpgradeWrapperBase<SleepingUpgradeWrapper, SleepingUpgradeItem> {
	public SleepingUpgradeWrapper(IStorageWrapper storageWrapper, ItemStack upgrade, Consumer<ItemStack> saveHandler) {
		super(storageWrapper, upgrade, saveHandler);
	}

	@Override
	public boolean isEnabled() {
		return true;
	}

	@Override
	public boolean canBeDisabled() {
		return false;
	}

	@Override
	public void setEnabled(boolean enabled) {
		// Sleeping is an always-present attachment, not a tickable effect.
	}

	public boolean isDeployed() {
		return SleepingUpgradeItem.isDeployed(upgrade);
	}

	public Optional<SleepingBagDeployment> getDeployment() {
		return SleepingUpgradeItem.getDeployment(upgrade);
	}

	public void setDeployment(Optional<SleepingBagDeployment> deployment) {
		SleepingUpgradeItem.setDeployment(upgrade, deployment);
		save();
		storageWrapper.getUpgradeHandler().setRenderUpgradeItems();
	}

	public boolean isKeyInteractionEnabled() {
		return SleepingUpgradeItem.isKeyInteractionEnabled(upgrade);
	}

	public void setKeyInteractionEnabled(boolean enabled) {
		SleepingUpgradeItem.setKeyInteractionEnabled(upgrade, enabled);
		save();
		storageWrapper.getUpgradeHandler().setRenderUpgradeItems();
	}
}

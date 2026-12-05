package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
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
		return upgrade.has(ModDataComponents.SLEEPING_BAG_DEPLOYMENT);
	}

	public Optional<SleepingBagDeployment> getDeployment() {
		return Optional.ofNullable(upgrade.get(ModDataComponents.SLEEPING_BAG_DEPLOYMENT));
	}

	public void setDeployment(Optional<SleepingBagDeployment> deployment) {
		if (deployment.isPresent()) {
			upgrade.set(ModDataComponents.SLEEPING_BAG_DEPLOYMENT, deployment.get());
		} else {
			upgrade.remove(ModDataComponents.SLEEPING_BAG_DEPLOYMENT);
		}
		save();
		storageWrapper.getUpgradeHandler().setRenderUpgradeItems();
	}

	public boolean isKeyInteractionEnabled() {
		return upgrade.getOrDefault(ModDataComponents.SLEEPING_KEY_INTERACTION, false);
	}

	public void setKeyInteractionEnabled(boolean enabled) {
		upgrade.set(ModDataComponents.SLEEPING_KEY_INTERACTION, enabled);
		save();
		storageWrapper.getUpgradeHandler().setRenderUpgradeItems();
	}
}

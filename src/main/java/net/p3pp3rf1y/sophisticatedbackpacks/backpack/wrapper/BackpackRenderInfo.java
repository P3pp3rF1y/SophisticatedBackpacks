package net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper;

import com.google.common.cache.Cache;
import com.google.common.cache.CacheBuilder;
import com.mojang.serialization.Codec;
import com.mojang.serialization.MapCodec;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.component.CustomData;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.renderdata.RenderInfo;

import java.util.List;
import java.util.Optional;
import java.util.function.Supplier;

public class BackpackRenderInfo extends RenderInfo {
	private static final String SLEEPING_BAG_TINT_TAG = "sleepingBagTint";
	private static final MapCodec<Integer> SLEEPING_BAG_TINT = Codec.INT.fieldOf(SLEEPING_BAG_TINT_TAG);
	private static final Cache<CustomData, Integer> SLEEPING_BAG_COLORS = CacheBuilder.newBuilder().weakKeys().maximumSize(256).build();
	private static final Cache<CustomData, BackpackRenderInfo> RENDER_INFOS = CacheBuilder.newBuilder().weakKeys().maximumSize(256).build();
	private final Supplier<ItemStack> backpack;
	private static final Runnable NOOP_SAVE_HANDLER = () -> {
	};

	public BackpackRenderInfo(ItemStack backpack, Supplier<Runnable> getSaveHandler) {
		this(() -> backpack, getSaveHandler);
	}

	public BackpackRenderInfo(Supplier<ItemStack> backpack, Supplier<Runnable> getSaveHandler) {
		super(getSaveHandler);
		this.backpack = backpack;
		deserialize();
	}

	public static BackpackRenderInfo fromPhysicalStack(ItemStack backpack) {
		CustomData renderInfoTag = backpack.get(ModCoreDataComponents.RENDER_INFO_TAG);
		if (renderInfoTag == null) {
			return new BackpackRenderInfo(backpack, () -> NOOP_SAVE_HANDLER);
		}
		BackpackRenderInfo cached = RENDER_INFOS.getIfPresent(renderInfoTag);
		if (cached != null) {
			return cached;
		}
		// Cached instances are only for reading; setters write to the stack they were created from.
		BackpackRenderInfo renderInfo = new BackpackRenderInfo(backpack, () -> NOOP_SAVE_HANDLER);
		RENDER_INFOS.put(renderInfoTag, renderInfo);
		return renderInfo;
	}

	public static int getSleepingBagColor(ItemStack backpack) {
		CustomData renderInfo = backpack.get(ModCoreDataComponents.RENDER_INFO_TAG);
		if (renderInfo == null) {
			return SleepingUpgradeItem.DEFAULT_COLOR;
		}
		Integer cached = SLEEPING_BAG_COLORS.getIfPresent(renderInfo);
		if (cached != null) {
			return cached;
		}
		// Older render tags can contain a stale resolved default; read the actual upgrade instead.
		int color = renderInfo.read(SLEEPING_BAG_TINT).result().orElseGet(() -> SleepingBagService.getRenderColor(fromPhysicalStack(backpack)));
		SLEEPING_BAG_COLORS.put(renderInfo, color);
		return color;
	}

	@Override
	public void setUpgradeItems(List<ItemStack> upgradeItems) {
		Optional<ItemStack> sleepingUpgrade = upgradeItems.stream().filter(stack -> stack.getItem() instanceof SleepingUpgradeItem).findFirst();
		Optional<Integer> tint = sleepingUpgrade.map(stack -> stack.get(ModDataComponents.SLEEPING_BAG_COLOR));
		CompoundTag renderInfo = getRenderInfoTag().orElseGet(CompoundTag::new);
		if (tint.isPresent()) {
			renderInfo.putInt(SLEEPING_BAG_TINT_TAG, tint.get());
			serializeRenderInfo(renderInfo);
		} else if (renderInfo.contains(SLEEPING_BAG_TINT_TAG)) {
			renderInfo.remove(SLEEPING_BAG_TINT_TAG);
			serializeRenderInfo(renderInfo);
		}
		super.setUpgradeItems(upgradeItems);
	}

	@Override
	protected void serializeRenderInfo(CompoundTag renderInfo) {
		backpack.get().set(ModCoreDataComponents.RENDER_INFO_TAG, CustomData.of(renderInfo));
	}

	@Override
	protected Optional<CompoundTag> getRenderInfoTag() {
		CustomData renderInfo = backpack.get().get(ModCoreDataComponents.RENDER_INFO_TAG);
		if (renderInfo != null) {
			return Optional.of(renderInfo.copyTag());
		}

		return LegacyBackpackDataMigration.getRenderInfo(backpack.get()).map(legacyRenderInfo -> {
			backpack.get().set(ModCoreDataComponents.RENDER_INFO_TAG, CustomData.of(legacyRenderInfo));
			return legacyRenderInfo;
		});
	}
}
